#' Fetch a Workday job site's postings
#'
#' A Workday careers site (`https://<tenant>.<wdN>.myworkdayjobs.com/<site>`) loads its list from
#' `POST /wday/cxs/<tenant>/<site>/jobs` (20 a page, `offset`; the first page gives `total`), the call made here, and
#' each job from `GET /wday/cxs/<tenant>/<site><externalPath>`. The sites' robots.txt allow their job sites (2026-12-09:
#' Brigham Young University's `byu-careers` 48 and `faculty-careers` 11, Ensign College's `ensigncollege` 13; BYU
#' disallows `fsy-employment`, not read).
#'
#' Workday answers HTTP 429 to more than a few requests in a short time from one address (2026-12-09: about 70 job
#' records 0.3 s apart blocked this machine's address at BYU's tenant for over an hour; about 10 a second apart did at
#' Ensign's). So every site's list is read first, then each job's own record (posted date `startDate`, closing date
#' `endDate`, location, and posted pay from the description through [extract_posted_pay()]) `detail_pause` seconds
#' apart, and the first refused record stops the records for the run: the list's rows are kept, with the posted date
#' the list gives ("Posted Today", "Posted 3 Days Ago"; "Posted 30+ Days Ago" gives none). 2026-12-12: Ensign's
#' answered 429 at the 10th record of the day's second read (about 23 in 2 hours), all 13 read the run before; so a record read in an earlier run is
#' carried forward from `records` (0.197.0) and only new postings' records are requested, 10 s apart.
#' @param board_url The site's address; several, separated by spaces, for one employer's several sites (BYU's staff and
#'   faculty sites). A language segment (`/en-US`) is dropped.
#' @param details Read each job's own record (dates, pay). `FALSE`: the list only.
#' @param pause Seconds between list pages.
#' @param detail_pause Seconds between job records.
#' @param max_pages Stop after this many list pages per site.
#' @param today The date "Posted Today" means.
#' @param records Saved records ([posting_records_path()]; `NA`: none read or saved).
#' @return Data frame: `Title`, `Location` ("City, ST", from the job's record when read), `Posted_Date`, `Close_Date`
#'   (YYYY-MM-DD or `NA`), `Posting_ID` (`"workday:<tenant>:<requisition id>"`), `Link`, `Time_Type` and
#'   [POSTED_PAY_COLUMNS].
#' @export
fetch_workday_postings <- function(board_url, details = TRUE, pause = 1, detail_pause = 10, max_pages = 50,
                                   today = Sys.Date(), records = posting_records_path()) {
  urls <- strsplit(trimws(board_url), "\\s+")[[1]]
  lists <- lapply(urls, function(u) {
    site <- workday_site(u)
    pages <- list(); total <- NA_real_
    for (page in seq_len(max_pages)) {
      if (page > 1 && pause > 0) Sys.sleep(pause)
      resp <- edjobs_request(paste0(site$host, "/wday/cxs/", site$tenant, "/", site$site, "/jobs")) |>
        httr2::req_headers(Accept = "application/json") |>
        httr2::req_body_json(list(appliedFacets = structure(list(), names = character(0)), limit = 20,
                                  offset = (page - 1) * 20, searchText = "")) |>
        perform_with_retry()
      json_text <- httr2::resp_body_string(resp)
      if (page == 1) total <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)$total %||% NA_real_
      pages[[page]] <- parse_workday_jobs(json_text, u, today = today)
      if (!nrow(pages[[page]]) || (!is.na(total) && page * 20 >= total)) break
      if (page == max_pages) warn_page_cap("Workday", u, max_pages)
    }
    rows <- dplyr::bind_rows(pages)
    if (nrow(rows)) rows$Api <- paste0(site$host, "/wday/cxs/", site$tenant, "/", site$site, rows$Path)
    rows
  })
  out <- dplyr::bind_rows(lists)
  if (!nrow(out)) return(parse_workday_jobs('{"jobPostings":[]}', "https://x.wd1.myworkdayjobs.com/x"))
  out <- out[!duplicated(out$Posting_ID), , drop = FALSE]
  if (details) {
    # A record read in an earlier run is carried forward (posting_records.csv, R/posting_records.R); only postings
    # not read before are requested.
    fill <- function(i, one) {
      if (!is.na(one$Location)) out$Location[i] <<- one$Location
      if (!is.na(one$Posted_Date)) out$Posted_Date[i] <<- one$Posted_Date
      for (col in c("Close_Date", "Time_Type", POSTED_PAY_COLUMNS)) out[[col]][i] <<- one[[col]]
    }
    saved <- read_posting_records(records)
    kept <- saved[saved$Posting_ID %in% out$Posting_ID, , drop = FALSE]
    for (k in seq_len(nrow(kept))) fill(match(kept$Posting_ID[k], out$Posting_ID), kept[k, , drop = FALSE])
    todo <- which(!out$Posting_ID %in% kept$Posting_ID)
    if (nrow(kept)) message("Workday: ", nrow(kept), " record(s) carried from earlier runs; ", length(todo), " to read")
    fresh <- list()
    for (n in seq_along(todo)) {
      i <- todo[n]
      if (detail_pause > 0) Sys.sleep(detail_pause)
      # One try: a refusal is the address's limit, and retrying makes it longer.
      r <- tryCatch(httr2::req_perform(edjobs_req_error(httr2::req_headers(edjobs_request(out$Api[i]),
                                                                           Accept = "application/json"),
                                                        is_error = function(resp) FALSE)),
                    error = function(e) e)
      status <- if (inherits(r, "error")) NA_integer_ else httr2::resp_status(r)
      if (identical(status, 429L)) {
        message("Workday: HTTP 429 at new record ", n, " of ", length(todo), "; the other ", length(todo) - n + 1,
                " keep the list's dates and no pay this run, and are read next run")
        break
      }
      if (!identical(status, 200L)) {
        message("Workday: no record for ", out$Link[i], " (", if (is.na(status)) conditionMessage(r) else
          paste("HTTP", status), ")")
        next
      }
      one <- tryCatch(parse_workday_job(httr2::resp_body_string(r)), error = function(e) NULL)
      if (is.null(one)) next
      fill(i, one)
      fresh[[length(fresh) + 1]] <- cbind(data.frame(Posting_ID = out$Posting_ID[i], Read_Date = format(as.Date(today)),
                                                     stringsAsFactors = FALSE), one)
    }
    keep <- dplyr::bind_rows(kept, dplyr::bind_rows(fresh))
    for (tenant in unique(vapply(urls, function(u) workday_site(u)$tenant, character(1))))
      save_posting_records(if (nrow(keep)) keep else saved[0, , drop = FALSE], paste0("workday:", tenant, ":"),
                           path = records)
  }
  out$Path <- NULL
  out$Api <- NULL
  rownames(out) <- NULL
  out
}

# A Workday site's address in parts: host, tenant (the host's first label) and site (the first path segment that
# isn't a language code).
workday_site <- function(url) {
  host <- sub("^(https?://[^/]+).*$", "\\1", url)
  tenant <- sub("^https?://([^.]+)\\..*$", "\\1", host)
  segs <- strsplit(sub("^https?://[^/]+/?", "", sub("[?#].*$", "", url)), "/")[[1]]
  segs <- segs[nzchar(segs) & !grepl("^[a-z]{2}-[A-Z]{2}$", segs)]
  if (!grepl("myworkdayjobs\\.com$", host) || !length(segs)) stop("Workday: not a job site address: ", url)
  list(host = host, tenant = tenant, site = segs[1])
}

#' Parse a Workday job list page
#'
#' @param json_text The `/jobs` response body.
#' @param board_url The site's address, for each job's link.
#' @param today The date "Posted Today" means.
#' @return Data frame: `Title`, `Location` (the list's `locationsText`, "Provo, UT" or "2 Locations"), `Posted_Date`
#'   (from `postedOn`: "Posted Today", "Posted Yesterday", "Posted 3 Days Ago"; `NA` for "Posted 30+ Days Ago"),
#'   `Close_Date` (`NA`), `Posting_ID` (`"workday:<tenant>:<requisition id>"`, the id from the job's path), `Link`,
#'   `Path` (the job's `externalPath`), `Time_Type` (`NA`) and [POSTED_PAY_COLUMNS] (`NA`).
#' @export
parse_workday_jobs <- function(json_text, board_url, today = Sys.Date()) {
  jobs <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)$jobPostings
  site <- workday_site(board_url)
  chr <- function(x) if (is.null(x)) NA_character_ else trimws(as.character(x))
  path <- vapply(jobs, function(j) chr(j$externalPath), character(1))
  # The requisition id ends the path ("..._JR-14542"); the bullet field carries it too.
  req <- ifelse(grepl("_[A-Za-z0-9-]+$", path), sub("^.*_([A-Za-z0-9-]+)$", "\\1", path),
                vapply(jobs, function(j) chr(j$bulletFields[[1]]), character(1)))
  data.frame(
    Title = gsub("\\s+", " ", vapply(jobs, function(j) chr(j$title), character(1))),
    Location = vapply(jobs, function(j) chr(j$locationsText), character(1)),
    Posted_Date = workday_posted_on(vapply(jobs, function(j) chr(j$postedOn), character(1)), today),
    Close_Date = rep(NA_character_, length(jobs)),
    Posting_ID = if (length(jobs)) paste0("workday:", site$tenant, ":", req) else character(0),
    Link = if (length(jobs)) paste0(site$host, "/", site$site, path) else character(0),
    Path = path,
    Time_Type = rep(NA_character_, length(jobs)),
    Pay_Min = rep(NA_real_, length(jobs)), Pay_Max = rep(NA_real_, length(jobs)),
    Pay_Unit = rep(NA_character_, length(jobs)), Pay_Text = rep(NA_character_, length(jobs)),
    stringsAsFactors = FALSE
  )
}

# "Posted Today" / "Posted Yesterday" / "Posted 3 Days Ago" as a date; "Posted 30+ Days Ago" and anything else NA.
workday_posted_on <- function(x, today = Sys.Date()) {
  x <- tolower(trimws(x))
  days <- ifelse(grepl("^posted today$", x), 0, ifelse(grepl("^posted yesterday$", x), 1,
          ifelse(grepl("^posted [0-9]+ days? ago$", x), suppressWarnings(as.numeric(sub("^posted ([0-9]+).*$", "\\1", x))),
                 NA_real_)))
  out <- format(as.Date(today) - days)
  out[is.na(days)] <- NA_character_
  out
}

#' Parse one Workday job record
#'
#' @param json_text The job's `/wday/cxs/...` response body.
#' @return One-row data frame: `Location`, `Posted_Date` (`startDate`), `Close_Date` (`endDate`, else `NA`),
#'   `Time_Type` and [POSTED_PAY_COLUMNS] from the description's text.
#' @export
parse_workday_job <- function(json_text) {
  info <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)$jobPostingInfo
  chr <- function(x) if (is.null(x) || !nzchar(trimws(as.character(x)))) NA_character_ else trimws(as.character(x))
  desc <- chr(info$jobDescription)
  text <- if (is.na(desc)) NA_character_ else rvest::html_text2(rvest::read_html(paste0("<div>", desc, "</div>")))
  pay <- extract_posted_pay(text)
  data.frame(Location = chr(info$location), Posted_Date = chr(info$startDate), Close_Date = chr(info$endDate),
             Time_Type = chr(info$timeType), Pay_Min = pay$Pay_Min, Pay_Max = pay$Pay_Max, Pay_Unit = pay$Pay_Unit,
             Pay_Text = pay$Pay_Text, stringsAsFactors = FALSE)
}
