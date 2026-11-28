# The college run as two calls (Utah phase 0, gap 3 slice 1a, 0.119.0): scrape_he(), then run_he(): one table -> map places -> raw archive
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
#' @param extra_sources Named list of `function(registry, scrape)` returning one more college frame each (with
#'   `Institution`), for a source that is no registry row (Montana's Interfolio faculty board); `scrape` is the
#'   caller's [safe_scrape()], to wrap the fetch in.
#' @param frame_order Names of the frames in the order they are bound (registry groups and `extra_sources`); `NULL`
#'   binds the groups in order, then the extra sources. The order is the archive's row order.
#' @param places The state's Census places file for [place_he_postings()].
#' @param campus_departments A campus departments CSV for [place_he_postings()], or `NULL`.
#' @param canonicalize The state's institution-name function (`identity` when it has no corrections).
#' @param after_finish A function run on the dashboard's rows after [finish_he_rows()] (Wyoming's UW salary book), or
#'   `NULL`.
#' @param archive_dir The raw archive folder (`hedata_<date>.xlsx`).
#' @param ipeds_gaps Colleges known to have no IPEDS unit ID of their own (Montana's Missoula College, reported inside
#'   the University of Montana's figures), left out of [he_salarymap_rows()]'s message.
#' @param refresh_extra A function (no arguments) [refresh_he_context()] runs after IPEDS staff pay (Wyoming's UW
#'   salary book refresh), or `NULL`.
#' @return An `edjobs_he_config`.
#' @export
he_config <- function(platforms = NULL, expected_cols = list(), after = list(), extra_sources = list(), frame_order = NULL,
                      places = "places.csv", campus_departments = NULL, canonicalize = identity, after_finish = NULL,
                      archive_dir = "Archived_HE_Data", refresh_extra = NULL,
                      ipeds_gaps = character(0)) {
  stopifnot(is.null(platforms) || is.list(platforms), is.list(expected_cols), is.list(after), is.list(extra_sources),
            is.null(frame_order) || is.character(frame_order), is.character(places), length(places) == 1,
            is.null(campus_departments) || (is.character(campus_departments) && length(campus_departments) == 1),
            is.function(canonicalize), is.null(after_finish) || is.function(after_finish),
            is.null(refresh_extra) || is.function(refresh_extra), is.character(ipeds_gaps))
  if (length(extra_sources) && (is.null(names(extra_sources)) || !all(vapply(extra_sources, is.function, logical(1)))))
    stop("extra_sources must be a named list of functions(registry, scrape)")
  if (!is.null(platforms) && !is.null(frame_order)) {
    unknown <- setdiff(frame_order, c(names(platforms), names(extra_sources)))
    if (length(unknown)) stop("frame_order names no platform group or extra source: ", paste(unknown, collapse = ", "))
  }
  structure(list(platforms = platforms, expected_cols = expected_cols, after = after, extra_sources = extra_sources,
                 frame_order = frame_order, places = places, campus_departments = campus_departments,
                 canonicalize = canonicalize, after_finish = after_finish, archive_dir = archive_dir,
                 refresh_extra = refresh_extra, ipeds_gaps = ipeds_gaps),
            class = "edjobs_he_config")
}

#' The weekly college scrape
#'
#' Every registry college through [scrape_registry_platforms()]`(shape = "raw")` with the state's platform groups,
#' expected columns and `after` hooks, then each extra source, in the state's `frame_order`. The scrape log and
#' [safe_scrape()] are the caller's (`envir`), as the Rmds' own calls had them, so a test's stub reaches every source.
#' @param config The [state_config()]; its `he` is the [he_config()].
#' @param registry The college registry ([read_he_registry()]).
#' @param session_factory A function returning a browser session, for scrapers that need one.
#' @param envir Where the scrapers and `safe_scrape()` are looked up.
#' @param log_path The scrape log.
#' @param source The registry's scraper source ([scrape_registry_platforms()]).
#' @return A named list of frames, in binding order.
#' @export
scrape_he <- function(config = current_state_config(), registry = read_he_registry(), session_factory = NULL,
                      envir = parent.frame(), log_path = "scrape_log.csv", source = "he_institution_registry.csv") {
  he <- he_settings(config)
  frames <- scrape_registry_platforms(registry, he$platforms, source = source, shape = "raw",
                                      expected_cols = if (length(he$expected_cols)) he$expected_cols else
                                        c("Title", "Location", "Posted_Date", "Link"),
                                      session_factory = session_factory, envir = envir, log_path = log_path, after = he$after)
  scrape <- get("safe_scrape", envir = envir, mode = "function")
  for (nm in names(he$extra_sources)) frames[[nm]] <- he$extra_sources[[nm]](registry, scrape)
  if (!is.null(he$frame_order)) {
    missing <- setdiff(he$frame_order, names(frames))
    if (length(missing)) stop("scrape_he(): no frame named ", paste(missing, collapse = ", "))
    frames <- frames[he$frame_order]
  }
  frames
}

he_settings <- function(config) {
  if (!inherits(config, "edjobs_state_config")) stop("set_state_config(state_config(...)) first")
  if (is.null(config$he)) he_config() else config$he
}

#' The weekly college run
#'
#' The scraped frames ([scrape_he()]) bound ([combine_he_frames()]) and put on the map ([place_he_postings()]), the raw
#' archive (`<archive_dir>/hedata_<run_date>.xlsx`), the dashboard's rows ([finish_he_rows()], then the state's
#' `after_finish`) in `<app_dir>/hedata.xlsx`, and the history files ([write_he_history()]) with canonical names.
#' @param frames The scraped frames, in binding order.
#' @param config The [state_config()].
#' @param registry The college registry.
#' @param run_date The run date.
#' @return Invisibly, `list(archived = <the raw archive's rows>, hedata = <the dashboard's rows, canonical names>)`.
#' @export
run_he <- function(frames, config = current_state_config(), registry = read_he_registry(), run_date = Sys.Date()) {
  he <- he_settings(config)
  if (!requireNamespace("writexl", quietly = TRUE)) stop("run_he() writes .xlsx files: install the writexl package")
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

#' salarymap.csv's rows and fixed columns from the college registry
#'
#' The registry is the list of colleges (Mike, 2026-11-28, Montana's way): a registry college missing from
#' `salarymap` gets a row, a row no longer in the registry goes, and each is named in a message. `County`, `Latitude`,
#' `Longitude` and the map's `Link` (the registry's `Job_Link`) are the registry's; every other column and the
#' columns' order are kept (a new row's other columns are `NA` until the refreshes fill them). A college with no
#' `unitid_map` row is named too: its IPEDS columns would stay blank without a word (the refreshes left-join on
#' `Name`), which is how a misspelled name shows up. Montana's join and Wyoming's `refresh_he_static_columns()` (which
#' stopped the run when the lists differed) before 0.120.0; measured 2026-11-28: the two lists last differed during
#' Montana's build-out (08-06/08-07).
#' @param salarymap The current `salarymap.csv` (`NULL` or zero rows: built from the registry).
#' @param registry The college registry ([read_he_registry()]).
#' @param unitid_map The state's IPEDS unit IDs (`Name`, `unitid`), or `NULL` to skip that check.
#' @param ipeds_gaps Colleges known to have no unit ID ([he_config()]), not named.
#' @return The data frame to write.
#' @export
he_salarymap_rows <- function(salarymap, registry = read_he_registry(), unitid_map = NULL, ipeds_gaps = character(0)) {
  static <- c("County", "Longitude", "Latitude")
  reg <- data.frame(Name = registry$Institution, County = registry$County, Longitude = registry$Longitude,
                    Latitude = registry$Latitude, Link = registry$Job_Link, stringsAsFactors = FALSE)
  if (is.null(salarymap) || !nrow(salarymap)) {
    out <- reg
  } else {
    added <- setdiff(reg$Name, salarymap$Name); removed <- setdiff(salarymap$Name, reg$Name)
    if (length(added)) message("salarymap.csv: added from the college registry: ", paste(added, collapse = "; "))
    if (length(removed)) message("salarymap.csv: removed (no longer in the college registry): ", paste(removed, collapse = "; "))
    out <- salarymap[salarymap$Name %in% reg$Name, , drop = FALSE]
    if (length(added)) out <- dplyr::bind_rows(out, data.frame(Name = added, stringsAsFactors = FALSE))
    i <- match(out$Name, reg$Name)
    for (col in c(static, "Link")) out[[col]] <- reg[[col]][i]
    out <- out[, union(names(salarymap), c("Name", static, "Link")), drop = FALSE]
    rownames(out) <- NULL
  }
  if (!is.null(unitid_map)) {
    none <- setdiff(out$Name, c(unitid_map$Name, ipeds_gaps))
    if (length(none)) message("salarymap.csv: no IPEDS unitid for ", paste(none, collapse = "; "),
                              " (its IPEDS columns stay blank; add it to the state's IPEDS unitid map, or check the name)")
  }
  out
}

#' The weekly college context: IPEDS, Pell and county columns in salarymap.csv
#'
#' In order: IPEDS staff pay ([refresh_ipeds_staff_pay()]), the state's `refresh_extra` step if any (Wyoming's UW
#' salary book), salarymap.csv's rows and fixed columns ([he_salarymap_rows()]), IPEDS instructional salaries
#' ([refresh_ipeds_he_salaries()]), fall enrollment and its 5-year trend, the Pell share (each [refresh_file_columns()],
#' logged under the state's abbreviation), and the Census county context ([refresh_county_context()]). Each refresh
#' keeps last run's columns when its fetch fails.
#' @param unitid_map The state's IPEDS unit IDs (`unitid`, `Name`, optional `Salary_Note`).
#' @param config The [state_config()].
#' @param registry The college registry.
#' @return Invisibly, the county context [refresh_county_context()] returns.
#' @export
refresh_he_context <- function(unitid_map, config = current_state_config(), registry = read_he_registry()) {
  he <- he_settings(config)
  abbrev <- datasets::state.abb[match(config$state, datasets::state.name)]
  refresh_ipeds_staff_pay(config = config)
  if (!is.null(he$refresh_extra)) he$refresh_extra()
  path <- file.path(config$app_dir, "salarymap.csv")
  old <- if (file.exists(path)) utils::read.csv(path, fileEncoding = "UTF-8") else NULL
  utils::write.csv(he_salarymap_rows(old, registry, unitid_map, he$ipeds_gaps), path, row.names = FALSE)
  refresh_ipeds_he_salaries(unitid_map, config = config)
  label <- function(x) paste0(x, " (", abbrev, ")")
  refresh_file_columns("salarymap.csv", label("IPEDS fall enrollment FTE"), fetch = function() fetch_ipeds_he_enrollment(unitid_map),
                       expected_cols = c("Name", "Enrollment", "Enrollment_Year"), by = "Name", retrieved_source = "Urban IPEDS",
                       config = config)
  refresh_file_columns("salarymap.csv", label("IPEDS fall enrollment 5-year trend"),
                       fetch = function() fetch_ipeds_he_enrollment_trend(unitid_map),
                       expected_cols = c("Name", "Enrollment_Change_Pct"), by = "Name", retrieved_source = "Urban IPEDS", config = config)
  refresh_file_columns("salarymap.csv", label("FSA Pell Grant recipient share"), fetch = function() fetch_ipeds_he_pell_share(unitid_map),
                       expected_cols = c("Name", "Pell_Recipient_Share", "Pell_Year"), by = "Name", retrieved_source = "Urban FSA",
                       config = config)
  invisible(refresh_county_context("salarymap.csv", label("Census ACS county context for HE institutions"), config = config))
}
