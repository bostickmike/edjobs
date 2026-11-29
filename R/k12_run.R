# The K-12 board scrape as one call (Utah phase 0, gap 3 slice 2, 0.121.0), on slice 1a's pattern: the state's
# differences as state_config(k12 = k12_config(...)) data and hooks. scrape_registry_platforms(shape = "k12") keeps
# only seven columns and pay (the district-site groups use it); the boards keep k12_raw_rows()'s full columns.

#' A state's K-12 board-scrape settings
#'
#' What [scrape_k12()] takes from the state.
#' @param platforms Named list of registry platform groups (`list(applitrack = "AppliTrack", ...)`), or `NULL` for one
#'   group per registry row in file order (named by the row), for a state whose boards are bound in registry order.
#' @param expected_cols Per-platform expected columns for [safe_scrape()] (named list); others use
#'   `c("Title", "Location", "Posted_Date", "Link")`.
#' @param after Per-platform functions run on a row's fetch before it is mapped (`function(df, row)`; SchoolSpring's
#'   [add_schoolspring_details()]).
#' @param extra Per-platform names of further fetcher columns [k12_raw_rows()] keeps (Tyler Portico's `Job_Code`).
#' @param keep Per-platform columns a group keeps, in order (`NULL`: all of [K12_RAW_ROW_COLUMNS] and its `extra`).
#' @param extra_sources Named list of `function(registry, scrape)` returning one more frame each (a board that is no
#'   registry row); `scrape` is the caller's [safe_scrape()].
#' @param frame_order Names of the frames in order; `NULL`: the groups, then the extra sources.
#' @return An `edjobs_k12_config`.
#' @export
k12_config <- function(platforms = NULL, expected_cols = list(), after = list(), extra = list(), keep = list(),
                       extra_sources = list(), frame_order = NULL) {
  stopifnot(is.null(platforms) || is.list(platforms), is.list(expected_cols), is.list(after), is.list(extra), is.list(keep),
            is.list(extra_sources), is.null(frame_order) || is.character(frame_order))
  if (length(platforms) && is.null(names(platforms))) stop("platforms must be a named list of platform groups")
  if (length(extra_sources) && (is.null(names(extra_sources)) || !all(vapply(extra_sources, is.function, logical(1)))))
    stop("extra_sources must be a named list of functions(registry, scrape)")
  if (!is.null(frame_order) && !is.null(platforms)) {
    unknown <- setdiff(frame_order, c(names(platforms), names(extra_sources)))
    if (length(unknown)) stop("frame_order names no platform group or extra source: ", paste(unknown, collapse = ", "))
  }
  structure(list(platforms = platforms, expected_cols = expected_cols, after = after, extra = extra, keep = keep,
                 extra_sources = extra_sources, frame_order = frame_order), class = "edjobs_k12_config")
}

#' The weekly K-12 board scrape
#'
#' Each registry row on one of the state's board platforms is fetched with its scraper spec (the caller's
#' [safe_scrape()], logged under the district's name), run through the platform's `after` hook, and mapped to one raw
#' row per posting ([k12_raw_rows()], with the platform's `extra` columns); then the extra sources. One frame per
#' group, in `frame_order`, each with the group's `keep` columns (zero rows when nothing came back).
#' @param config The [state_config()]; its `k12` is the [k12_config()].
#' @param registry The K-12 registry ([read_k12_registry()]).
#' @param session_factory A function returning a browser session, for scrapers that need one.
#' @param envir Where the scrapers and `safe_scrape()` are looked up.
#' @param log_path The scrape log.
#' @param source The registry's scraper source (`NULL`: the state's).
#' @return A named list of frames.
#' @export
scrape_k12 <- function(config = current_state_config(), registry = read_k12_registry(), session_factory = NULL,
                       envir = parent.frame(), log_path = "scrape_log.csv", source = NULL) {
  if (!inherits(config, "edjobs_state_config")) stop("scrape_k12(): set_state_config(state_config(...)) first")
  k12 <- if (is.null(config$k12)) k12_config() else config$k12
  src <- registry_scraper_source(source)
  pcol <- src$platform_col; id_col <- src$name_col
  scrape <- get0("safe_scrape", envir = envir, mode = "function", ifnotfound = safe_scrape)
  empty <- function(cols) as.data.frame(stats::setNames(rep(list(character(0)), length(cols)), cols), stringsAsFactors = FALSE)
  groups <- if (is.null(k12$platforms)) stats::setNames(lapply(seq_len(nrow(registry)), function(i) i), registry[[id_col]]) else
    lapply(k12$platforms, function(p) which(registry[[pcol]] %in% p))
  frames <- lapply(names(groups), function(g) {
    rows <- registry[groups[[g]], , drop = FALSE]
    parts <- lapply(seq_len(nrow(rows)), function(i) {
      row <- rows[i, , drop = FALSE]
      platform <- row[[pcol]]
      call <- scraper_call_for_row(src, row)
      if (is.null(call)) stop("scrape_k12(): no scraper spec for platform '", platform, "' (", row[[id_col]], ")")
      expected <- k12$expected_cols[[platform]]
      if (is.null(expected)) expected <- c("Title", "Location", "Posted_Date", "Link")
      df <- scrape(row[[id_col]], scrape_fn = function() run_scraper_call(call, session_factory = session_factory, envir = envir),
                   expected_cols = expected, log_path = log_path)
      if (!is.null(df) && nrow(df) > 0 && is.function(k12$after[[platform]])) df <- k12$after[[platform]](df, row)
      extra <- k12$extra[[platform]]; if (is.null(extra)) extra <- character(0)
      k12_raw_rows(df, row, extra = extra)
    })
    out <- dplyr::bind_rows(parts)
    platforms <- unique(rows[[pcol]])
    keep <- unique(unlist(lapply(platforms, function(p) k12$keep[[p]])))
    if (!length(keep)) keep <- unique(c(K12_RAW_ROW_COLUMNS, unlist(lapply(platforms, function(p) k12$extra[[p]]))))
    if (!nrow(out)) return(empty(setdiff(keep, POSTED_PAY_COLUMNS)))
    out[intersect(keep, names(out))]
  })
  names(frames) <- names(groups)
  for (nm in names(k12$extra_sources)) frames[[nm]] <- k12$extra_sources[[nm]](registry, scrape)
  if (!is.null(k12$frame_order)) frames <- frames[k12$frame_order]
  frames
}

#' salarymap2.csv's rows and fixed columns from the K-12 registry
#'
#' The state's list of map entities is the registry plus `extra_entities` (Wyoming's WSBA-listed employers with no
#' registry row): an entity missing from `salarymap2` gets a row, a row in neither goes, each named in a message;
#' `NCES_LEAID` (an integer, as salarymap2.csv stores it), `County`, `Latitude`, `Longitude` and `Job_Link` come from the
#' list, every other column and the columns' order are kept. Mike's rule for the colleges (2026-11-28,
#' [he_salarymap_rows()]); both states already worked this way for K-12 (Montana's join, Wyoming's
#' `refresh_k12_static_columns()`, moved here in 0.122.0).
#' @param salarymap2 The current `salarymap2.csv` (`NULL` or zero rows: built from the list).
#' @param registry The K-12 registry ([read_k12_registry()]).
#' @param extra_entities A data frame with `District` and the fixed columns, or `NULL`.
#' @return The data frame to write.
#' @export
k12_salarymap2_rows <- function(salarymap2, registry = read_k12_registry(), extra_entities = NULL) {
  fixed <- c("NCES_LEAID", "County", "Latitude", "Longitude", "Job_Link")
  cols <- c("District", fixed)
  list_rows <- rbind(as.data.frame(registry)[, cols], if (!is.null(extra_entities)) as.data.frame(extra_entities)[, cols])
  if (anyDuplicated(list_rows$District)) stop("k12_salarymap2_rows(): a district is listed twice: ",
                                              paste(unique(list_rows$District[duplicated(list_rows$District)]), collapse = "; "))
  list_rows$NCES_LEAID <- suppressWarnings(as.integer(list_rows$NCES_LEAID))
  if (is.null(salarymap2) || !nrow(salarymap2)) return(list_rows)
  added <- setdiff(list_rows$District, salarymap2$District); removed <- setdiff(salarymap2$District, list_rows$District)
  if (length(added)) message("salarymap2.csv: added from the registry: ", paste(added, collapse = "; "))
  if (length(removed)) message("salarymap2.csv: removed (no longer in the registry): ", paste(removed, collapse = "; "))
  out <- salarymap2[salarymap2$District %in% list_rows$District, , drop = FALSE]
  if (length(added)) out <- dplyr::bind_rows(out, data.frame(District = added, stringsAsFactors = FALSE))
  i <- match(out$District, list_rows$District)
  for (col in fixed) out[[col]] <- list_rows[[col]][i]
  out <- out[, union(names(salarymap2), cols), drop = FALSE]
  rownames(out) <- NULL
  out
}
