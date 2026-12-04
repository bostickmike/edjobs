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
    httr2::request(url) %>% httr2::req_timeout(timeout) %>% httr2::req_perform(path = tmp)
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
