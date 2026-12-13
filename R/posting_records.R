# Saved posting records (0.197.0, Mike 2026-12-13): a reader that requests each posting's own page reads it once.
#
# Utah's 2026-12-12 run read Ensign College's 13 Workday records twice (attempt 1 at 16:46 MT, cut off later by the
# render cap; attempt 2, a full re-scrape, at 18:28), and the second time the tenant answered HTTP 429 at the 11th
# request (the 10th record): 4 postings lost their records' dates, though all 13 were the postings read on 12-09. So
# a record read in an earlier run is kept in posting_records.csv (committed by the weekly run) and carried forward
# while the posting stays listed; only postings not read before are requested. The cost: a later change to a saved
# record (a new closing date, edited pay) isn't seen. Read_Date is kept so a slow refresh can be added if that matters.

POSTING_RECORD_COLUMNS <- c("Posting_ID", "Read_Date", "Location", "Posted_Date", "Close_Date", "Time_Type",
                            "Pay_Min", "Pay_Max", "Pay_Unit", "Pay_Text")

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
#'   `Time_Type` and the four posted-pay columns; no rows when `path` is `NA` or doesn't exist.
#' @export
read_posting_records <- function(path = posting_records_path()) {
  empty <- data.frame(Posting_ID = character(0), Read_Date = character(0), Location = character(0),
                      Posted_Date = character(0), Close_Date = character(0), Time_Type = character(0),
                      Pay_Min = numeric(0), Pay_Max = numeric(0), Pay_Unit = character(0), Pay_Text = character(0),
                      stringsAsFactors = FALSE)
  if (is.na(path) || !file.exists(path)) return(empty)
  d <- utils::read.csv(path, colClasses = "character", na.strings = c("", "NA"), check.names = FALSE)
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
  records <- records[startsWith(records$Posting_ID, prefix), POSTING_RECORD_COLUMNS, drop = FALSE]
  out <- rbind(old, records)
  out <- out[!duplicated(out$Posting_ID, fromLast = TRUE), , drop = FALSE]
  out <- out[order(out$Posting_ID), , drop = FALSE]
  tmp <- paste0(path, ".tmp")
  utils::write.csv(out, tmp, row.names = FALSE, na = "")
  file.rename(tmp, path)
  invisible(path)
}
