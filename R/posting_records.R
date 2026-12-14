# Saved posting records (0.197.0, Mike 2026-12-13): a reader that requests each posting's own page reads it once.
#
# Utah's 2026-12-12 run read Ensign College's 13 Workday records twice (attempt 1 at 16:46 MT, cut off later by the
# render cap; attempt 2, a full re-scrape, at 18:28), and the second time the tenant answered HTTP 429 at the 11th
# request (the 10th record): 4 postings lost their records' dates, though all 13 were the postings read on 12-09. So
# a record read in an earlier run is kept in posting_records.csv (committed by the weekly run) and carried forward
# while the posting stays listed; only postings not read before are requested. The cost: a later change to a saved
# record (a new closing date, edited pay) isn't seen. Read_Date is kept so a slow refresh can be added if that matters.
#
# 0.198.0 (Mike 2026-12-13, guardrails step 2): PeopleAdmin and NEOGOV posting pages too, through
# carry_posting_pages(). Utah's 2026-12-12 run read 802 University of Utah posting pages and ~350 NEOGOV pages 0.3 s
# apart; 94% of the PeopleAdmin and NEOGOV pages in each state's latest update had been read the update before (MT,
# WY, UT archives; the workspace's claude-notes/2026-12-13_request-pace/README.md). Page_Places (PeopleAdmin) was added
# to the columns; a file without it reads with it blank.

POSTING_RECORD_COLUMNS <- c("Posting_ID", "Read_Date", "Location", "Posted_Date", "Close_Date", "Time_Type",
                            "Pay_Min", "Pay_Max", "Pay_Unit", "Pay_Text", "Page_Places")

#' Where saved posting records are kept
#'
#' The weekly run's scrape step sets `EDJOBS_POSTING_RECORDS` (`posting_records.csv` in the state repo); unset (tests,
#' a Mac session), nothing is read or saved and every record is requested.
#' @return The path, or `NA_character_`.
#' @export
posting_records_path <- function() {
  p <- Sys.getenv("EDJOBS_POSTING_RECORDS", "")
  if (nzchar(p)) p else NA_character_
}

#' Read saved posting records
#'
#' @param path [posting_records_path()].
#' @return Data frame with the columns `Posting_ID`, `Read_Date`, `Location`, `Posted_Date`, `Close_Date`,
#'   `Time_Type`, the four posted-pay columns and `Page_Places`; no rows when `path` is `NA` or doesn't exist. A file
#'   saved before 0.198.0 (no `Page_Places`) reads with it blank.
#' @export
read_posting_records <- function(path = posting_records_path()) {
  empty <- data.frame(Posting_ID = character(0), Read_Date = character(0), Location = character(0),
                      Posted_Date = character(0), Close_Date = character(0), Time_Type = character(0),
                      Pay_Min = numeric(0), Pay_Max = numeric(0), Pay_Unit = character(0), Pay_Text = character(0),
                      Page_Places = character(0), stringsAsFactors = FALSE)
  if (is.na(path) || !file.exists(path)) return(empty)
  d <- utils::read.csv(path, colClasses = "character", na.strings = c("", "NA"), check.names = FALSE)
  if (!"Page_Places" %in% names(d)) d$Page_Places <- rep(NA_character_, nrow(d))
  miss <- setdiff(POSTING_RECORD_COLUMNS, names(d))
  if (length(miss)) stop("read_posting_records(): ", path, " lacks ", paste(miss, collapse = ", "))
  d <- d[POSTING_RECORD_COLUMNS]
  d$Pay_Min <- suppressWarnings(as.numeric(d$Pay_Min))
  d$Pay_Max <- suppressWarnings(as.numeric(d$Pay_Max))
  d
}

#' Save posting records for one board
#'
#' Replaces this board's saved records: `records` (the ones read or carried this run) are kept, and any other record
#' whose `Posting_ID` starts with `prefix` is dropped (the posting is no longer listed). Records of other boards are
#' untouched. Does nothing when `path` is `NA`.
#' @param records Data frame with the columns of [read_posting_records()].
#' @param prefix The board's `Posting_ID` prefix (`"workday:ensigncollege:"`).
#' @param path [posting_records_path()].
#' @return `path`, invisibly.
#' @export
save_posting_records <- function(records, prefix, path = posting_records_path()) {
  if (is.na(path)) return(invisible(path))
  stopifnot(is.character(prefix), length(prefix) == 1, nzchar(prefix))
  old <- read_posting_records(path)
  old <- old[!startsWith(old$Posting_ID, prefix), , drop = FALSE]
  records <- records[startsWith(records$Posting_ID, prefix), , drop = FALSE]
  for (col in setdiff(POSTING_RECORD_COLUMNS, names(records))) records[[col]] <- rep(NA, nrow(records))
  records <- records[POSTING_RECORD_COLUMNS]
  out <- rbind(old, records)
  out <- out[!duplicated(out$Posting_ID, fromLast = TRUE), , drop = FALSE]
  out <- out[order(out$Posting_ID), , drop = FALSE]
  tmp <- paste0(path, ".tmp")
  utils::write.csv(out, tmp, row.names = FALSE, na = "")
  file.rename(tmp, path)
  invisible(path)
}

#' Read posting pages, carrying forward the ones read in an earlier run
#'
#' The shared loop of a reader that requests each posting's own page (PeopleAdmin, NEOGOV; Workday has its own, with
#' its one-try 429 rule). A page saved for this board in [posting_records_path()] is not requested again while the
#' posting stays listed; the others are read with `read_one()`, `new_delay` seconds apart, and saved. On a board's
#' first read (none of its pages saved, or `records` is `NA`) every page is read `first_delay` apart, the pace these
#' readers had before, so a first read fits the render's time limit; so does a board with more unread pages than fit
#' `max_wait` seconds at `new_delay` (the gap shrinks to fit, to no less than `first_delay`). A page that fails is not saved (it is read next
#' run); once the page's vendor is stopped ([note_response()]) the rest aren't tried.
#' @param ids The postings' `Posting_ID`s, each starting with `prefix`.
#' @param links The pages to read, one per id.
#' @param prefix The board's `Posting_ID` prefix.
#' @param read_one A function of one link returning a one-row data frame of record columns (any of
#'   the saved columns but `Posting_ID` and `Read_Date`), or `NULL` when the page could not be read.
#' @param label The reader's name, for messages.
#' @param new_delay,first_delay Seconds between pages (see above).
#' @param max_wait Seconds of waiting a board's new pages may take at `new_delay`.
#' @param records [posting_records_path()].
#' @param today `Read_Date` of the pages read now.
#' @return Data frame with one row per id, in order, and the columns of [read_posting_records()] (all but
#'   `Posting_ID` `NA` where no page was read or saved), plus `Read` (`TRUE` where a page was read or carried).
#' @keywords internal
carry_posting_pages <- function(ids, links, prefix, read_one, label, new_delay = 2, first_delay = 0.3, max_wait = 300,
                                records = posting_records_path(), today = Sys.Date()) {
  stopifnot(length(ids) == length(links), all(startsWith(ids, prefix)))
  saved <- read_posting_records(records)
  board <- saved[startsWith(saved$Posting_ID, prefix), , drop = FALSE]
  kept <- board[board$Posting_ID %in% ids, , drop = FALSE]
  todo <- which(!ids %in% kept$Posting_ID)
  # A page robots.txt disallows is not requested (0.200.0): PeopleAdmin's posting pages, while its feed is read (Mike
  # 2026-12-14, ROBOTS_FEED_EXCEPTIONS). A page saved before stays carried.
  barred <- todo[!vapply(links[todo], function(u) robots_verdict(u)$allowed, logical(1))]
  if (length(barred)) {
    message(label, ": ", length(barred), " page(s) not requested: robots.txt disallows them")
    todo <- setdiff(todo, barred)
  }
  # A first read, or a backlog that wouldn't fit max_wait at new_delay, goes faster, never faster than first_delay.
  delay <- if (nrow(board) == 0) first_delay else max(first_delay, min(new_delay, max_wait / max(1, length(todo))))
  if (nrow(kept)) message(label, ": ", nrow(kept), " page(s) carried from earlier runs; ", length(todo), " to read")
  fresh <- list()
  for (n in seq_along(todo)) {
    i <- todo[n]
    if (delay > 0) Sys.sleep(delay)
    one <- tryCatch(read_one(links[i]), error = function(e) NULL)
    if (is.null(one)) {
      v <- request_vendor(request_host(links[i]))
      if (!is.na(v) && v %in% names(stopped_vendors())) {
        message(label, ": ", v, " stopped; ", length(todo) - n, " other page(s) not tried, read next run")
        break
      }
      next
    }
    fresh[[length(fresh) + 1]] <- cbind(data.frame(Posting_ID = ids[i], Read_Date = format(as.Date(today)),
                                                   stringsAsFactors = FALSE), one[1, , drop = FALSE])
  }
  got <- dplyr::bind_rows(kept, dplyr::bind_rows(fresh))
  for (col in setdiff(POSTING_RECORD_COLUMNS, names(got))) got[[col]] <- rep(NA, nrow(got))
  got <- got[POSTING_RECORD_COLUMNS]
  save_posting_records(got, prefix, path = records)
  out <- got[match(ids, got$Posting_ID), , drop = FALSE]
  out$Posting_ID <- ids
  out$Read <- ids %in% got$Posting_ID
  rownames(out) <- NULL
  out
}
