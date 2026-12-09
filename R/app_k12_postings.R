#' The Jobs tab's K-12 postings table, from combinedclean.csv
#'
#' The rows every state's app built the same way from its `combinedclean.csv` (2026-12-09; it was a copy in each
#' app.R): optional pay and estimate columns padded, required columns checked (`on_missing` hears of a missing one),
#' the Posted Pay and BLS-estimate columns, the job-type flag the Home tables count (`.Not_Marked`, the pipeline's
#' [classify_work_schedule()] call), the daily presence check's key and run date (`.Link_Key`, `.Run_Date`, for "Last
#' seen on its board"), the posted / first-seen date ([format_posted_or_listed_date()], [fill_first_seen()],
#' [note_board_unchanged()]), sorted by district and title, the link as HTML, and display names. What a state adds
#' after (salary lookups, its own columns) stays in its app.R.
#'
#' @param combined `combinedclean.csv` as read (District already relabelled, when a state does).
#' @param first_seen The first-seen lookup ([read_dashboard_tables()]'s `first_seen_table`).
#' @param on_missing Called with a message when a required column is missing.
#' @param link_key How the presence check keys a posting: `"url"` ([k12_link_posting_id()], MT and WY) or
#'   `"posting_id"` ([posting_presence_key()], Utah).
#' @param keep_source Keep `Archive_Date`, the board (`Source`, with " · also on <feed>" when the statewide feed also
#'   lists the posting) and `Identity method`, one row per `Posting_ID` (MT).
#' @param feed_name The statewide feed's short name for that note (MT: "OPI").
#' @param old_feed A function of (source, date_posted, run date) flagging feed postings to label, and `old_feed_label`
#'   the text put after their date (MT: OPI postings from before the school year, " · may be filled"). The flag is
#'   kept as `.old_opi`.
#' @param old_feed_label See `old_feed`.
#' @return The table: `District, Title, Position, Location, Posted Pay, Typical pay (BLS est.), Posted / listed, Link`
#'   (with `keep_source`: `Archive_Date, Source, Identity method` after `Link`), `Posting_ID`, the pay columns and the
#'   hidden `.` columns.
#' @export
k12_postings_table <- function(combined, first_seen, on_missing = function(msg) warning(msg, call. = FALSE),
                               link_key = c("url", "posting_id"), keep_source = FALSE, feed_name = NULL,
                               old_feed = NULL, old_feed_label = "") {
  link_key <- match.arg(link_key)
  # Optional columns (absent from files written before the pipeline captured them), padded here rather than in
  # validate_and_pad_schema(), which would report their absence as a schema problem on the Home tab.
  optional <- c(if (keep_source) c("Feed_District", "Also_On_Feed"),
                "Pay_Min", "Pay_Max", "Pay_Unit", "Pay_Text", "Est_Pay", "Est_Pay_Unit", "Est_Occupation", "Est_Area",
                "Est_Year", "Role_Hint", if (!keep_source && link_key == "url") "Archive_Date", "Board_Unchanged_Since")
  for (col in optional) if (!col %in% names(combined)) combined[[col]] <- NA
  required <- c("District", "title", "position", "location", "date_posted", "url",
                if (keep_source) c("Archive_Date", "Posting_Source", "Posting_Identity_Method"), "Posting_ID")
  source_cols <- if (keep_source) c("Archive_Date", "Posting_Source", "Posting_Identity_Method") else character(0)
  x <- validate_and_pad_schema(combined, required, "combinedclean.csv", on_missing = on_missing)
  x <- dplyr::mutate(x,
    `Posted Pay` = format_posted_pay(.data$Pay_Min, .data$Pay_Max, .data$Pay_Unit),
    `Typical pay (BLS est.)` = format_bls_estimate(.data$Est_Pay, .data$Est_Pay_Unit, .data$Est_Occupation, .data$Est_Area,
                                                   !is.na(.data$Pay_Min)),
    # TRUE unless classify_work_schedule() marks the posting a substitute, extra duty, part-time, student or temporary
    # job (the pipeline's k12_jobtype_weekly_totals.csv call, so the Home counts agree).
    .Not_Marked = is.na(classify_work_schedule(.data$title, k12_position = .data$position, role_hint = .data$Role_Hint)),
    .Link_Key = if (link_key == "url") k12_link_posting_id(.data$url)
                else posting_presence_key(.data$Posting_ID, .data$Posting_Identity_Method),
    .Run_Date = .data$Archive_Date)
  x <- x[c("District", "title", "position", "location", "Posted Pay", "Typical pay (BLS est.)", "date_posted", "url",
           source_cols, "Posting_ID", if (keep_source) "Also_On_Feed", "Pay_Min", "Pay_Max", "Pay_Unit", "Est_Pay",
           "Est_Pay_Unit", ".Not_Marked", ".Link_Key", ".Run_Date", "Board_Unchanged_Since")]
  if (keep_source) {
    # A board posting the statewide feed also lists (counted once, from the board).
    x$Posting_Source <- ifelse(x$Also_On_Feed %in% c(TRUE, "TRUE"),
                               paste0(x$Posting_Source, " \u00b7 also on ", feed_name), x$Posting_Source)
    x <- dplyr::distinct(x, .data$Posting_ID, .keep_all = TRUE)
  }
  x$District <- stringr::str_squish(as.character(x$District))
  # Flagged before the date is reformatted.
  if (!is.null(old_feed)) x$.old_opi <- old_feed(x$Posting_Source, x$date_posted, x$Archive_Date)
  x$date_posted <- format_posted_or_listed_date(x$date_posted)
  x$date_posted <- fill_first_seen(x$date_posted, x$District, x$title, x$url, "K-12", lookup = first_seen)
  # An undated posting on a board whose postings haven't changed in 8+ weeks.
  x$date_posted <- note_board_unchanged(x$date_posted, x$Board_Unchanged_Since)
  x$Board_Unchanged_Since <- NULL
  if (!is.null(old_feed)) x$date_posted <- ifelse(x$.old_opi, paste0(x$date_posted, old_feed_label), x$date_posted)
  x <- dplyr::arrange(x, .data$District, .data$title)
  x$url <- paste0('<a href="', x$url, '" target="_blank">', x$url, '</a>')
  x <- dplyr::rename(x, Title = "title", Position = "position", Location = "location", `Posted / listed` = "date_posted",
                     Link = "url")
  if (keep_source) x <- dplyr::rename(x, Source = "Posting_Source", `Identity method` = "Posting_Identity_Method")
  x
}
