# Data a dashboard reads when a visitor opens it, from where a state publishes it, instead of from the files bundled
# with the app (Mike 2026-12-04: work towards separating the app from the data). The first case is the daily presence
# check, which writes to the state repo's `presence` branch, never main, because a push to main redeploys the app.

# Kept for the life of the app's R process, shared by every visitor: url -> list(time, value).
published_cache <- new.env(parent = emptyenv())

#' A CSV a state publishes in its GitHub repository, read when the app needs it
#'
#' Reads `file` on `branch` of the public repository `repo` from raw.githubusercontent.com and keeps it for
#' `cache_hours`, shared by every visitor of the app. A failed read (no network, a timeout, a missing file or a file
#' `parse` rejects) returns `NULL`, never an error, so the caller can fall back to the data bundled with the app; it is
#' retried after `retry_minutes`.
#' @param repo The repository, "owner/name".
#' @param file The file's path in the repository.
#' @param branch The branch.
#' @param parse A function of a local file path that returns the parsed data (default `utils::read.csv`).
#' @param cache_hours How long a read is kept.
#' @param retry_minutes How long a failed read is kept (as `NULL`) before the next try.
#' @param timeout Seconds before the request is given up.
#' @return The parsed data, or `NULL`.
#' @export
read_published_csv <- function(repo, file, branch = "main", parse = utils::read.csv, cache_hours = 3,
                               retry_minutes = 10, timeout = 5) {
  url <- sprintf("https://raw.githubusercontent.com/%s/%s/%s", repo, branch, file)
  hit <- published_cache[[url]]
  if (!is.null(hit)) {
    age <- as.numeric(difftime(Sys.time(), hit$time, units = "mins"))
    if (age < if (is.null(hit$value)) retry_minutes else cache_hours * 60) return(hit$value)
  }
  value <- tryCatch({
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    edjobs_request(url) %>% httr2::req_timeout(timeout) %>% httr2::req_perform(path = tmp)
    parse(tmp)
  }, error = function(e) NULL)
  assign(url, list(time = Sys.time(), value = value), envir = published_cache)
  value
}

#' A state's daily presence sightings, as published on its `presence` branch
#'
#' [read_published_csv()] of `presence_sightings.csv` on the `presence` branch, parsed as the presence check writes
#' it; `NULL` when it can't be read.
#' @param repo The state's repository, "owner/name".
#' @param ... Passed to [read_published_csv()].
#' @return The sightings data frame, or `NULL`.
#' @export
read_published_presence_sightings <- function(repo, ...) {
  read_published_csv(repo, "presence_sightings.csv", branch = "presence",
                     parse = function(path) read_presence_file(path, PRESENCE_SIGHTINGS_EMPTY), ...)
}

#' The last day each posting was seen on its board
#'
#' The later of the run that found the posting (`run_date`: every posting in a run's snapshot was on its board that
#' day) and the last day the daily presence check saw it (`Last_Day` of its `Link_Key`'s stretches in `sightings`).
#' A posting the daily check doesn't read (a statewide feed's row, a platform the check doesn't cover) keeps its run
#' date; so does every posting when `sightings` is `NULL`.
#' @param link_key Each posting's daily-check key: [k12_link_posting_id()] of its link.
#' @param run_date Each posting's run date (`Archive_Date`).
#' @param sightings Presence sightings ([read_published_presence_sightings()]), or `NULL`.
#' @return A Date vector, one per posting.
#' @export
posting_last_seen <- function(link_key, run_date, sightings = NULL) {
  run_date <- as.Date(run_date)
  if (is.null(sightings) || !nrow(sightings)) return(run_date)
  last <- tapply(sightings$Last_Day, sightings$Link_Key, max)
  daily <- as.Date(unname(last[match(link_key, names(last))]))
  out <- pmax(run_date, daily, na.rm = TRUE)
  as.Date(out)
}

# ---- The app's whole data set, published on the state repo's `data` branch (Mike 2026-12-06, decision 1) ----
# The weekly run copies the app folder's data files (every tracked .csv and .xlsx at its top level) to the `data`
# branch with a manifest; the app downloads them when its R process starts and reads them from there, so a data
# update needs no redeploy. All or nothing: a set with any file missing or garbled is not used, and the app reads the
# copy bundled with it instead (never a mix of two weeks).

# The data files of an app folder: the top-level .csv and .xlsx files.
app_data_files <- function(dir) sort(list.files(dir, pattern = "\\.(csv|xlsx)$", ignore.case = TRUE))

#' The run date of an app folder's data
#'
#' The latest `Archive_Date` in its `k12_district_weekly_totals.csv` (every state's run writes it); `NA` when the
#' file can't be read.
#' @param dir The folder.
#' @return A Date.
#' @export
app_data_date <- function(dir) {
  d <- tryCatch(utils::read.csv(file.path(dir, "k12_district_weekly_totals.csv"), colClasses = "character")$Archive_Date,
                error = function(e) NULL, warning = function(w) NULL)
  d <- suppressWarnings(as.Date(d))
  if (!length(d) || all(is.na(d))) return(as.Date(NA))
  max(d, na.rm = TRUE)
}

#' Write the manifest of a published data set
#'
#' Writes `published_manifest.csv` in `dir`: one row per data file (`File`, `Bytes`, `MD5`) and the set's run date
#' ([app_data_date()]) in `Data_Date`. The weekly run calls it on the copy it publishes to the `data` branch.
#' @param dir The folder holding the files to publish.
#' @return The manifest, invisibly.
#' @export
write_published_manifest <- function(dir) {
  files <- setdiff(app_data_files(dir), "published_manifest.csv")
  if (!length(files)) stop("write_published_manifest(): no .csv or .xlsx files in ", dir, call. = FALSE)
  paths <- file.path(dir, files)
  m <- data.frame(File = files, Bytes = unname(file.size(paths)), MD5 = unname(tools::md5sum(paths)),
                  Data_Date = format(app_data_date(dir)), stringsAsFactors = FALSE)
  utils::write.csv(m, file.path(dir, "published_manifest.csv"), row.names = FALSE, na = "")
  invisible(m)
}

# Download the set on `branch` into a new temporary folder and check it against its manifest and the bundled copy;
# an error says why it can't be used.
download_published_set <- function(repo, branch, bundled, timeout) {
  base <- sprintf("https://raw.githubusercontent.com/%s/%s/", repo, branch)
  dir <- tempfile("published-data-")
  dir.create(dir)
  get <- function(file) edjobs_request(paste0(base, file)) %>% httr2::req_timeout(timeout)
  httr2::req_perform(get("published_manifest.csv"), path = file.path(dir, "published_manifest.csv"))
  m <- utils::read.csv(file.path(dir, "published_manifest.csv"), colClasses = "character")
  if (!all(c("File", "Bytes", "MD5", "Data_Date") %in% names(m)) || !nrow(m)) stop("the manifest is malformed")
  if (any(grepl("[/\\\\]|^\\.", m$File))) stop("the manifest names a file outside its folder")
  lacking <- setdiff(app_data_files(bundled), m$File)
  if (length(lacking)) stop("the published set lacks ", paste(lacking, collapse = ", "))
  published_date <- as.Date(m$Data_Date[1])
  bundled_date <- app_data_date(bundled)
  if (!is.na(bundled_date) && (is.na(published_date) || published_date < bundled_date)) {
    stop("the published set (", m$Data_Date[1], ") is older than the bundled copy (", bundled_date, ")")
  }
  httr2::req_perform_parallel(lapply(m$File, get), paths = file.path(dir, m$File), on_error = "stop",
                              progress = FALSE)
  paths <- file.path(dir, m$File)
  bad <- m$File[file.size(paths) != as.numeric(m$Bytes) | unname(tools::md5sum(paths)) != m$MD5]
  if (length(bad)) stop("downloaded files don't match the manifest: ", paste(bad, collapse = ", "))
  structure(dir, data_date = published_date)
}

#' The folder an app reads its data from: the published set, else its bundled copy
#'
#' Downloads the data set the weekly run published on `branch` of `repo` (see [write_published_manifest()]) into a
#' temporary folder and returns that folder, or returns `bundled` when the set can't be used: a failed or partial
#' download, a file that doesn't match the manifest, a set lacking one of the bundled data files, or a set older than
#' the bundled copy. Call it once at the top of `app.R` and read every data file from the returned folder (pass it as
#' `app_dir` to [read_dashboard_tables()] and the other readers, and as `data$DATA_DIR` to
#' [dashboard_server_shared()]). It never errors.
#'
#' With the environment variable `EDJOBS_APP_DATA` set to "bundled" it reads the bundled copy without trying the
#' network (no footnote); that is the default under testthat, so a state's tests and the weekly run's data-quality
#' sweep, which source `app.R`, check the files in the working tree.
#' @param repo The state's repository, "owner/name".
#' @param branch The branch the weekly run publishes to.
#' @param bundled The app's own folder (its bundled copy).
#' @param timeout Seconds before each request is given up.
#' @return The folder, with attributes `source` ("published" or "bundled"), `data_date` (the run date of its data)
#'   and, for "bundled", `reason` (why the published set wasn't used).
#' @export
published_app_dir <- function(repo, branch = "data", bundled = ".", timeout = 10) {
  mode <- Sys.getenv("EDJOBS_APP_DATA", if (identical(Sys.getenv("TESTTHAT"), "true")) "bundled" else "published")
  if (identical(mode, "bundled")) return(structure(bundled, source = "bundled", data_date = app_data_date(bundled)))
  got <- tryCatch(download_published_set(repo, branch, bundled, timeout), error = function(e) e)
  if (!inherits(got, "error")) return(structure(as.character(got), source = "published", data_date = attr(got, "data_date")))
  structure(bundled, source = "bundled", data_date = app_data_date(bundled), reason = conditionMessage(got))
}

#' The footnote for an app showing its bundled copy
#'
#' A paragraph for the bottom of the page when [published_app_dir()] fell back to the bundled copy because the
#' published set couldn't be read ("Showing data from <date>; the latest update couldn't be loaded."); `NULL` when
#' the app shows the published set, or when the bundled copy is used because it is the newer one.
#' @param data_dir What [published_app_dir()] returned.
#' @return An htmltools tag, or `NULL`.
#' @export
published_data_note <- function(data_dir) {
  reason <- attr(data_dir, "reason")
  if (!identical(attr(data_dir, "source"), "bundled") || is.null(reason) || grepl("is older than the bundled", reason)) {
    return(NULL)
  }
  date <- attr(data_dir, "data_date")
  when <- if (length(date) && !is.na(date)) format(date, "%B %d, %Y") else "an earlier update"
  htmltools::tags$p(class = "published-data-note",
                    paste0("Showing data from ", when, "; the latest update couldn't be loaded."))
}
