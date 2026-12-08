# Extra boards (Mike 2026-12-08, option A of claude-notes/2026-12-08_second-boards/DECISION_second-boards.md): a
# district that posts on a second board, as Utah's Wasatch School District does (classified jobs on ERPLinq, teaching
# and administrator jobs on Teachers-Teachers, both linked from its employment page). The registry keeps one row per
# district; each extra board is a row of the state's `k12_extra_boards.csv`, read with the same platform readers and
# filed under its district. Each extra board has its own source name (`Board`), so the scrape log, the drift check,
# the live check and the auto-fix see it as a source of its own.

#' The extra-boards file's columns
#' @export
K12_EXTRA_BOARD_COLUMNS <- c("Board", "District", "Platform", "Platform_Key", "Job_Link")

#' Read a state's extra K-12 boards
#'
#' One row per extra board: `Board` (its source name, e.g. "Wasatch School District (Teachers-Teachers)"), `District`
#' (the registry district its postings belong to), `Platform`, `Platform_Key`, `Job_Link`, and optionally the list
#' rules (`List_Start`, `List_Stop`, `List_Skip`). Each row comes back as its district's registry row with those
#' columns in place of the district's own, plus `Board`, so every reader and every column the registry gives (City,
#' County, NCES_LEAID, Sector, ...) works unchanged.
#'
#' The board's postings carry its `Board` name as their `Posting_Source` (a public column), which is what tells them
#' from the district's own board's in the archives (the drift check's baseline, [k12_source_names_with_extra_boards()]).
#' Checked: every `District` is in the registry; `Board` names are unique and none is a registry district.
#' @param path The CSV (found like [read_k12_registry()]'s). No file: no extra boards.
#' @param registry The K-12 registry ([read_k12_registry()]).
#' @return The extra boards as registry rows with a `Board` column; with none, zero rows with the file's columns and
#'   `Posting_Source`.
#' @export
read_k12_extra_boards <- function(path = "k12_extra_boards.csv", registry = read_k12_registry()) {
  # No file: none, without reading the registry (a state with no extra boards needs no registry file here).
  found <- tryCatch(find_registry_file(path, "extra boards"), error = function(e) NULL)
  empty <- function() {
    out <- as.data.frame(stats::setNames(rep(list(character(0)), length(K12_EXTRA_BOARD_COLUMNS)), K12_EXTRA_BOARD_COLUMNS),
                         stringsAsFactors = FALSE)
    out$Posting_Source <- character(0)
    out
  }
  if (is.null(found)) return(empty())
  x <- read_registry_table(found, K12_EXTRA_BOARD_COLUMNS, "extra boards")
  if (!nrow(x)) return(empty())
  bad <- setdiff(x$District, registry$District)
  if (length(bad)) stop("read_k12_extra_boards(): not in the registry: ", paste(bad, collapse = "; "))
  if (any(!nzchar(x$Board)) || anyDuplicated(x$Board)) stop("read_k12_extra_boards(): Board names must be set and unique")
  clash <- intersect(x$Board, registry$District)
  if (length(clash)) stop("read_k12_extra_boards(): a Board name is a registry district: ", paste(clash, collapse = "; "))
  rows <- registry[match(x$District, registry$District), , drop = FALSE]
  for (col in intersect(c("Platform", "Platform_Key", "Job_Link", "List_Start", "List_Stop", "List_Skip"), names(x))) {
    if (!col %in% names(rows)) rows[[col]] <- ""
    rows[[col]] <- x[[col]]
  }
  for (col in intersect(c("List_Start", "List_Stop", "List_Skip"), setdiff(names(rows), names(x)))) rows[[col]] <- ""
  rows$Posting_Source <- x$Board
  rownames(rows) <- NULL
  cbind(Board = x$Board, rows, stringsAsFactors = FALSE)
}

#' The extra boards as a scraper source
#'
#' For a state's `state_config(scraper_sources = )`, after its K-12 registry: the live check, the auto-fix, the daily
#' presence check and [resolve_scraper_call()] then find each extra board by its `Board` name.
#' @param specs The state's platform specs (the same list its K-12 registry uses).
#' @param path The extra-boards CSV.
#' @param registry A function returning the K-12 registry.
#' @return A [scraper_registry()].
#' @export
k12_extra_boards_source <- function(specs, path = "k12_extra_boards.csv", registry = read_k12_registry) {
  force(path); force(registry)
  scraper_registry(function() read_k12_extra_boards(path, registry()), "Board", path, specs = specs)
}

#' Source names for archived K-12 rows, extra boards apart
#'
#' A row's source is its district, except a row from an extra board (its `Posting_Source` is the board's name, for the
#' board's district), whose source is the board's name: the drift check's baseline and the scrape log then name the
#' same source.
#' @param df Archived rows (`District`, `Posting_Source`).
#' @param extra [read_k12_extra_boards()].
#' @return Character vector, one per row.
#' @export
k12_source_names_with_extra_boards <- function(df, extra) {
  nm <- as.character(df$District)
  if (is.null(extra) || !nrow(extra) || !nrow(df) || !"Posting_Source" %in% names(df)) return(nm)
  key <- function(d, s) paste(d, s, sep = "\u001f")
  k <- match(key(df$District, df$Posting_Source), key(extra$District, extra$Board))
  nm[!is.na(k)] <- extra$Board[k[!is.na(k)]]
  nm
}
