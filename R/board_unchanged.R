# "Board unchanged since" (Mike 2026-12-05, option B of claude-notes/2026-12-05_stale-boards-triage.md): a district
# page that gives no posted dates and has listed exactly the same postings for BOARD_UNCHANGED_MIN_WEEKS+ weeks may not
# have been updated after a job was filled (Scobey, MT: six teaching jobs listed unchanged since 2026-08-25, none on
# OPI though the page sends teachers there). Its postings still count, since the page still lists them; the Jobs
# table says how long the page has been unchanged, after the date in "Posted / listed".

#' Weeks a board must stay unchanged before its postings carry the note
#'
#' Eight ISO weeks: shorter than the drift report's frozen-board flag ([FROZEN_MIN_WEEKS], 12 weeks and 5+ postings,
#' which asks a person to look) because this only labels. On MT's 2026-12-03 postings: 29 undated boards, 91 postings.
#' @export
BOARD_UNCHANGED_MIN_WEEKS <- 8

#' The note after "Posted / listed" for a posting on an unchanged board
#' @export
BOARD_UNCHANGED_LABEL <- " \u00b7 board unchanged since "

#' Boards whose posting set hasn't changed in weeks, still unchanged in the latest run
#'
#' [frozen_board_runs()] with any number of postings, kept when the stretch is still going in the latest run.
#' `Since` is the stretch's first run; `At_Least` is TRUE when that is also the first run in `rows` (the board may
#' have been unchanged before it).
#' @param rows Run_Date, District, Posting_Source, title (as for [frozen_board_runs()]).
#' @param min_weeks ISO weeks the set must stay the same.
#' @return District, Posting_Source, Since (character date), Weeks, At_Least.
#' @export
board_unchanged_since <- function(rows, min_weeks = BOARD_UNCHANGED_MIN_WEEKS) {
  empty <- data.frame(District = character(0), Posting_Source = character(0), Since = character(0),
                      Weeks = integer(0), At_Least = logical(0), stringsAsFactors = FALSE)
  if (is.null(rows) || nrow(rows) == 0) return(empty)
  fr <- frozen_board_runs(rows, min_weeks = min_weeks, min_postings = 1)
  fr <- fr[fr$Ongoing, , drop = FALSE]
  if (nrow(fr) == 0) return(empty)
  first_run <- format(min(as.Date(rows$Run_Date)))
  data.frame(District = fr$District, Posting_Source = fr$Posting_Source, Since = fr$From, Weeks = fr$Weeks,
             At_Least = fr$From == first_run, stringsAsFactors = FALSE)
}

#' Mark a run's undated board postings whose board hasn't changed in weeks
#'
#' Reads the K-12 archives (`combined_<date>.csv`) that have a `Posting_Source` column, finds the boards still
#' unchanged ([board_unchanged_since()]), and sets `Board_Unchanged_Since` on the rows of `cc` from such a board that
#' give no posted date: "<date>", or "at least <date>" when the stretch starts at the first archive read. Other rows
#' get NA. Rows with a posted date are left alone: their own date already says how old they are.
#' Rows join their board on District and Posting_Source as archived; every row of each state's combinedclean.csv
#' matched its latest archive on 2026-12-05 (a name a state corrected after archiving would get no note).
#' @param cc The run's combinedclean rows (District, Posting_Source, date_posted).
#' @param archive_dir The state's K-12 archive folder.
#' @param min_weeks ISO weeks the board must stay the same.
#' @return `cc` with `Board_Unchanged_Since`.
#' @export
add_board_unchanged_since <- function(cc, archive_dir, min_weeks = BOARD_UNCHANGED_MIN_WEEKS) {
  cc$Board_Unchanged_Since <- rep(NA_character_, nrow(cc))
  if (nrow(cc) == 0 || !all(c("District", "Posting_Source", "date_posted") %in% names(cc))) return(cc)
  files <- sort(list.files(archive_dir, pattern = "^combined_\\d{4}-\\d{2}-\\d{2}\\.csv$", full.names = TRUE))
  has_source <- vapply(files, function(f) "Posting_Source" %in% names(utils::read.csv(f, nrows = 1, check.names = FALSE)),
                       logical(1))
  files <- files[has_source]
  if (length(files) == 0) return(cc)
  rows <- dplyr::bind_rows(lapply(files, function(f) {
    x <- utils::read.csv(f, colClasses = "character")
    data.frame(Run_Date = as.Date(sub("^combined_(.*)\\.csv$", "\\1", basename(f))), District = spell_text(x$District),
               Posting_Source = dplyr::coalesce(spell_text(x$Posting_Source), ""), title = spell_text(x$title),
               stringsAsFactors = FALSE)
  }))
  rows <- rows[!is.na(rows$title) & !is_placeholder_posting(rows$title), , drop = FALSE]
  un <- board_unchanged_since(rows, min_weeks)
  if (nrow(un) == 0) return(cc)
  k <- match(paste(spell_text(cc$District), dplyr::coalesce(spell_text(cc$Posting_Source), ""), sep = "\u001f"),
             paste(un$District, un$Posting_Source, sep = "\u001f"))
  undated <- is.na(cc$date_posted) | !nzchar(trimws(as.character(cc$date_posted)))
  hit <- undated & !is.na(k)
  cc$Board_Unchanged_Since[hit] <- ifelse(un$At_Least[k[hit]], paste("at least", un$Since[k[hit]]), un$Since[k[hit]])
  cc
}

#' Add the "board unchanged since" note to "Posted / listed"
#'
#' @param posted The "Posted / listed" text (after [fill_first_seen()]).
#' @param since `Board_Unchanged_Since` ([add_board_unchanged_since()]); NA or blank leaves `posted` as it is.
#' @return Character vector: `posted`, followed by [BOARD_UNCHANGED_LABEL] and the date where `since` is set
#'   ("Board unchanged since <date>" where `posted` is blank; "since then" where `posted` already ends with that
#'   date, as "On the board since at least 2026-08-25" does for most boards first read the week they froze).
#' @export
note_board_unchanged <- function(posted, since) {
  posted <- as.character(posted)
  since <- as.character(since)
  set <- !is.na(since) & nzchar(trimws(since))
  blank <- is.na(posted) | !nzchar(trimws(posted))
  date <- sub("^at least ", "", since)
  same <- set & !blank & endsWith(dplyr::coalesce(posted, ""), dplyr::coalesce(date, "\u001f"))
  posted[same] <- paste0(posted[same], BOARD_UNCHANGED_LABEL, "then")
  posted[set & !blank & !same] <- paste0(posted[set & !blank & !same], BOARD_UNCHANGED_LABEL, since[set & !blank & !same])
  posted[set & blank] <- paste0("Board unchanged since ", since[set & blank])
  posted
}

#' The Jobs tab's sentence about postings on unchanged boards
#'
#' @param n Postings in the table carrying the note.
#' @return One sentence, or "" when `n` is 0.
#' @export
board_unchanged_note <- function(n) {
  if (is.na(n) || n == 0) return("")
  paste0(n, " posting", if (n == 1) " comes" else "s come", " from a job page that gives no posting dates and has ",
         "listed exactly the same postings for ", BOARD_UNCHANGED_MIN_WEEKS, " weeks or more; its date is followed by ",
         "\"board unchanged since\". The page still lists ", if (n == 1) "it, so it counts" else "them, so they count",
         ", but a page that never changes may not have been updated after a job was filled.")
}
