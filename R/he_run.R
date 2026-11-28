# The college run as one call (Utah phase 0, gap 3 slice 1a, 0.119.0): scrape -> one table -> map places -> raw archive
# -> the rows the dashboard shows -> the history files. Mike chose 2026-11-28 that a state's differences come in as
# state_config() data plus named function hooks (option A), not as stages a state swaps
# (claude-notes/2026-11-28_gap3-plan/README.md). Posting status and the coverage calendar read the K-12 side too, so
# they run after both halves, outside this.

#' A state's college-run settings
#'
#' What [run_he()] takes from the state, as data where it can be. Everything has a default that suits a state whose
#' colleges are all registry rows on platforms the package scrapes.
#' @param platforms Registry platform groups for [scrape_registry_platforms()] (a named list), or `NULL` for one group
#'   per registry row in file order.
#' @param expected_cols Per-platform expected columns for [scrape_registry_platforms()] (a named list).
#' @param after Per-platform functions run on a group's frame (`function(df, row)`), for [scrape_registry_platforms()].
#' @param extra_sources Named list of `function(registry)` returning one more college frame each (with `Institution`),
#'   for a source that is no registry row (Montana's Interfolio faculty board); each runs under its own
#'   [safe_scrape()].
#' @param frame_order Names of the frames in the order they are bound (registry groups and `extra_sources`); `NULL`
#'   binds the groups in order, then the extra sources. The order is the archive's row order.
#' @param places The state's Census places file for [place_he_postings()].
#' @param campus_departments A campus departments CSV for [place_he_postings()], or `NULL`.
#' @param canonicalize The state's institution-name function (`identity` when it has no corrections).
#' @param after_finish A function run on the dashboard's rows after [finish_he_rows()] (Wyoming's UW salary book), or
#'   `NULL`.
#' @param archive_dir The raw archive folder (`hedata_<date>.xlsx`).
#' @return An `edjobs_he_config`.
#' @export
he_config <- function(platforms = NULL, expected_cols = list(), after = list(), extra_sources = list(), frame_order = NULL,
                      places = "places.csv", campus_departments = NULL, canonicalize = identity, after_finish = NULL,
                      archive_dir = "Archived_HE_Data") {
  stopifnot(is.null(platforms) || is.list(platforms), is.list(expected_cols), is.list(after), is.list(extra_sources),
            is.null(frame_order) || is.character(frame_order), is.character(places), length(places) == 1,
            is.null(campus_departments) || (is.character(campus_departments) && length(campus_departments) == 1),
            is.function(canonicalize), is.null(after_finish) || is.function(after_finish))
  if (length(extra_sources) && (is.null(names(extra_sources)) || !all(vapply(extra_sources, is.function, logical(1)))))
    stop("extra_sources must be a named list of functions(registry)")
  if (!is.null(platforms) && !is.null(frame_order)) {
    unknown <- setdiff(frame_order, c(names(platforms), names(extra_sources)))
    if (length(unknown)) stop("frame_order names no platform group or extra source: ", paste(unknown, collapse = ", "))
  }
  structure(list(platforms = platforms, expected_cols = expected_cols, after = after, extra_sources = extra_sources,
                 frame_order = frame_order, places = places, campus_departments = campus_departments,
                 canonicalize = canonicalize, after_finish = after_finish, archive_dir = archive_dir),
            class = "edjobs_he_config")
}

#' The weekly college run
#'
#' Scrapes every registry college ([scrape_registry_platforms()]`(shape = "raw")`) and the state's extra sources, binds
#' them ([combine_he_frames()]), puts each posting on the map ([place_he_postings()]), writes the raw archive
#' (`<archive_dir>/hedata_<run_date>.xlsx`), then the dashboard's rows ([finish_he_rows()], the state's `after_finish`)
#' to `<app_dir>/hedata.xlsx`, and appends the history files ([write_he_history()]) with canonical institution names.
#' @param config The [state_config()]; its `he` is the [he_config()].
#' @param registry The college registry ([read_he_registry()]).
#' @param run_date The run date.
#' @param session_factory A function returning a browser session, for scrapers that need one.
#' @param envir Where the scrapers are looked up (the caller's, as the Rmds' own calls did).
#' @param log_path The scrape log.
#' @param source The registry's scraper source ([scrape_registry_platforms()]).
#' @return Invisibly, `list(archived = <the raw archive's rows>, hedata = <the dashboard's rows, canonical names>)`.
#' @export
run_he <- function(config = current_state_config(), registry = read_he_registry(), run_date = Sys.Date(),
                   session_factory = NULL, envir = parent.frame(), log_path = "scrape_log.csv",
                   source = "he_institution_registry.csv") {
  if (!inherits(config, "edjobs_state_config")) stop("run_he(): set_state_config(state_config(...)) first")
  he <- if (is.null(config$he)) he_config() else config$he
  if (!requireNamespace("writexl", quietly = TRUE)) stop("run_he() writes .xlsx files: install the writexl package")
  frames <- scrape_registry_platforms(registry, he$platforms, source = source, shape = "raw",
                                      expected_cols = if (length(he$expected_cols)) he$expected_cols else
                                        c("Title", "Location", "Posted_Date", "Link"),
                                      session_factory = session_factory, envir = envir, log_path = log_path, after = he$after)
  for (nm in names(he$extra_sources)) frames[[nm]] <- he$extra_sources[[nm]](registry)
  if (!is.null(he$frame_order)) {
    missing <- setdiff(he$frame_order, names(frames))
    if (length(missing)) stop("run_he(): no frame named ", paste(missing, collapse = ", "))
    frames <- frames[he$frame_order]
  }
  hedata <- combine_he_frames(frames, run_date)
  abbrev <- datasets::state.abb[match(config$state, datasets::state.name)]
  campus <- if (is.null(he$campus_departments)) NULL else utils::read.csv(he$campus_departments, stringsAsFactors = FALSE)
  hedata <- place_he_postings(hedata, registry, read_state_places(he$places), abbrev, campus_departments = campus)
  dir.create(he$archive_dir, showWarnings = FALSE, recursive = TRUE)
  writexl::write_xlsx(hedata, path = file.path(he$archive_dir, paste0("hedata_", run_date, ".xlsx")))
  archived <- hedata
  out <- finish_he_rows(hedata, config$app_dir, he$canonicalize)
  if (!is.null(he$after_finish)) out <- he$after_finish(out)
  dir.create(config$app_dir, showWarnings = FALSE, recursive = TRUE)
  writexl::write_xlsx(out, path = file.path(config$app_dir, "hedata.xlsx"))
  out$Institution <- he$canonicalize(out$Institution)
  write_he_history(out, config$app_dir)
  invisible(list(archived = archived, hedata = out))
}
