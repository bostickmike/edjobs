# Job boards the dashboard doesn't read, or reads only in part (0.201.0, Mike 2026-12-13: a per-state list of the boards
# the dashboard doesn't read, with the reason and a link, so a reader can look at those postings directly).

#' Registry platform for a board whose robots.txt asks crawlers not to read it
#'
#' A registry row with this `Platform` is not requested (no state lists it among its platform groups), keeps its map
#' dot with the [ROBOTS_COVERAGE] badge (or a state's own tier when another source carries its postings) and is listed
#' by [boards_not_read()]. Measured 2026-12-13 (edjobs 0.200.0 obeys robots.txt): Edlio school sites and UKG Ready
#' career pages disallow every crawler.
#' @export
ROBOTS_PLATFORM <- "RobotsTxt"

#' The data coverage tier of a board whose robots.txt asks crawlers not to read it
#'
#' Like [NOT_READ_COVERAGE]: the dashboard keeps the map dot, badged with this text, and shows no openings, new
#' postings or vacancy rate (a 0 would read as "no jobs"). A district whose postings also come from another source
#' (Montana's OPI board) takes a state tier instead, so those counts still show.
#' @export
ROBOTS_COVERAGE <- "Board asks automated readers not to read it (robots.txt)"

#' Why a board isn't read, by registry platform
#'
#' The reasons [boards_not_read()] gives, named by registry `Platform`. `PeopleAdmin` is read in part: its public feed
#' only (edjobs 0.200.0, `ROBOTS_FEED_EXCEPTIONS`).
#' @export
BOARD_NOT_READ_REASONS <- c(
  RobotsTxt = "Not read: the board's robots.txt asks automated readers not to read it.",
  Paused = "Not read: the board refused the dashboard's automated requests.",
  NotRead = "Not read: no reader for this board.",
  PeopleAdmin = "Read in part: its public job feed gives titles, links and posting dates; the posting pages (pay, closing dates) are not read because the board's robots.txt asks automated readers not to read them."
)

#' The job boards the dashboard doesn't read, or reads only in part
#'
#' One row per registry board whose `Platform` is named in `reasons`.
#' @param k12_registry The K-12 registry (`District`, `Platform`, `Job_Link`), or `NULL`.
#' @param he_registry The college registry (`Institution`, `Platform`, `Job_Link`), or `NULL`.
#' @param reasons Reasons by platform ([BOARD_NOT_READ_REASONS]); a state may drop or reword one.
#' @return Data frame: `Name`, `Sector` ("K-12" or "Higher education"), `Reason`, `Link` (the board, `NA` when the
#'   registry has none), sorted by sector, then name.
#' @export
boards_not_read <- function(k12_registry = NULL, he_registry = NULL, reasons = BOARD_NOT_READ_REASONS) {
  one <- function(reg, name_col, sector) {
    if (is.null(reg) || !nrow(reg)) return(NULL)
    hit <- reg[reg$Platform %in% names(reasons), , drop = FALSE]
    if (!nrow(hit)) return(NULL)
    link <- if ("Job_Link" %in% names(hit)) as.character(hit$Job_Link) else rep(NA_character_, nrow(hit))
    link[!is.na(link) & !grepl("^https?://", link)] <- NA_character_
    data.frame(Name = as.character(hit[[name_col]]), Sector = sector, Reason = unname(reasons[hit$Platform]),
               Link = link, stringsAsFactors = FALSE)
  }
  out <- dplyr::bind_rows(one(k12_registry, "District", "K-12"), one(he_registry, "Institution", "Higher education"))
  if (!nrow(out)) return(data.frame(Name = character(0), Sector = character(0), Reason = character(0),
                                    Link = character(0), stringsAsFactors = FALSE))
  out <- out[!duplicated(out[c("Name", "Sector")]), , drop = FALSE]
  out <- out[order(out$Sector != "K-12", out$Name), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Write the boards-not-read list for the dashboard
#'
#' [boards_not_read()] to `<app_dir>/boards_not_read.csv` (published with the app's other data), read by the Data tab.
#' @inheritParams boards_not_read
#' @param app_dir The dashboard folder.
#' @return The rows, invisibly.
#' @export
write_boards_not_read <- function(k12_registry = NULL, he_registry = NULL, reasons = BOARD_NOT_READ_REASONS,
                                  app_dir = current_state_config()$app_dir) {
  out <- boards_not_read(k12_registry, he_registry, reasons)
  dir.create(app_dir, showWarnings = FALSE, recursive = TRUE)
  utils::write.csv(out, file.path(app_dir, "boards_not_read.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  invisible(out)
}

#' The Data tab's card listing the boards not read
#'
#' @param boards [boards_not_read()] rows (the app's `boards_not_read.csv`), or `NULL`.
#' @return A card, or `NULL` when there are none.
#' @export
boards_not_read_card <- function(boards) {
  if (is.null(boards) || !nrow(boards)) return(NULL)
  tags <- htmltools::tags
  name_cell <- function(i) {
    l <- boards$Link[i]
    if (is.na(l) || !nzchar(l)) boards$Name[i] else tags$a(href = l, target = "_blank", rel = "noopener", boards$Name[i])
  }
  rows <- lapply(seq_len(nrow(boards)), function(i) tags$tr(tags$td(name_cell(i)), tags$td(boards$Sector[i]),
                                                            tags$td(boards$Reason[i])))
  dash_card(
    "Job boards not read, or read in part",
    htmltools::p("The dashboard does not count these boards' postings, or reads only part of each posting. Follow a name to see that board's current openings."),
    htmltools::div(class = "table-responsive",
      tags$table(class = "table table-striped table-bordered table-sm",
        tags$thead(tags$tr(tags$th("Board"), tags$th("Sector"), tags$th("Why"))),
        do.call(tags$tbody, unname(rows))))
  )
}
