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
#' @param feed_step `NULL` (a state with no statewide feed: frames are bound as-is), or a function
#'   `(frames, run_date, registry)` returning the combined data frame, or `list(rows = <data.frame>, extras = ...)`
#'   (to carry state outputs such as feed page checks into `after_identity` and `build_k12()`'s return value).
#'   Board rows are flagged with [flag_stale_board_postings()] before `feed_step` runs.
#' @param text_cols Columns passed through [fix_title_encoding()] before `fill_k12_locations()` and
#'   [move_title_detail()].
#' @param fill_locations Logical: run [refresh_district_towns()] and [fill_k12_locations()]?
#' @param correct_feed_locations Logical: pass `feed_rows = TRUE` on statewide-feed rows to [fill_k12_locations()]?
#' @param identity Function assigning posting identity on the combined frame (`function(df)`; default
#'   [k12_posting_identity()]).
#' @param after_identity `NULL`, or a function `(df, run_date, registry, feed_extras)` run after `identity` and before
#'   the raw archive is written.
#' @param archive_dir Directory for the weekly raw archive (`combined_<run_date>.csv`).
#' @param refresh_endings Logical: call [refresh_schoolspring_endings()] after archiving?
#' @param endings_path Path to `schoolspring_endings.csv`.
#' @param combinedclean `NULL` (default: `dplyr::distinct(drop_stale_rows(archived))` through
#'   [build_k12_combinedclean()] using `registry` counties), or a function `(archived, oews_wages, registry, config)`
#'   returning the data frame to write as `combinedclean.csv`.
#' @param history_id_col Passed to [write_k12_history()] (`"Posting_ID"` or `NULL`).
#' @return An `edjobs_k12_config`.
#' @export
k12_config <- function(platforms = NULL, expected_cols = list(), after = list(), extra = list(), keep = list(),
                       extra_sources = list(), frame_order = NULL,
                       feed_step = NULL, text_cols = "title", fill_locations = TRUE,
                       correct_feed_locations = FALSE, identity = k12_posting_identity,
                       after_identity = NULL, archive_dir = "Archivek12_Data",
                       refresh_endings = TRUE, endings_path = "schoolspring_endings.csv",
                       combinedclean = NULL, history_id_col = NULL) {
  stopifnot(is.null(platforms) || is.list(platforms), is.list(expected_cols), is.list(after), is.list(extra), is.list(keep),
            is.list(extra_sources), is.null(frame_order) || is.character(frame_order),
            is.null(feed_step) || is.function(feed_step), is.character(text_cols),
            is.logical(fill_locations), length(fill_locations) == 1,
            is.logical(correct_feed_locations), length(correct_feed_locations) == 1,
            is.function(identity), is.null(after_identity) || is.function(after_identity),
            is.character(archive_dir), length(archive_dir) == 1, nzchar(archive_dir),
            is.logical(refresh_endings), length(refresh_endings) == 1,
            is.character(endings_path), length(endings_path) == 1, nzchar(endings_path),
            is.null(combinedclean) || is.function(combinedclean),
            is.null(history_id_col) || (is.character(history_id_col) && length(history_id_col) == 1))
  if (length(platforms) && is.null(names(platforms))) stop("platforms must be a named list of platform groups")
  if (length(extra_sources) && (is.null(names(extra_sources)) || !all(vapply(extra_sources, is.function, logical(1)))))
    stop("extra_sources must be a named list of functions(registry, scrape)")
  if (!is.null(frame_order) && !is.null(platforms)) {
    unknown <- setdiff(frame_order, c(names(platforms), names(extra_sources)))
    if (length(unknown)) stop("frame_order names no platform group or extra source: ", paste(unknown, collapse = ", "))
  }
  structure(list(platforms = platforms, expected_cols = expected_cols, after = after, extra = extra, keep = keep,
                 extra_sources = extra_sources, frame_order = frame_order,
                 feed_step = feed_step, text_cols = text_cols, fill_locations = fill_locations,
                 correct_feed_locations = correct_feed_locations, identity = identity,
                 after_identity = after_identity, archive_dir = archive_dir,
                 refresh_endings = refresh_endings, endings_path = endings_path,
                 combinedclean = combinedclean, history_id_col = history_id_col),
            class = "edjobs_k12_config")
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
#' @param extra_boards The state's extra boards ([read_k12_extra_boards()]; none without a `k12_extra_boards.csv`):
#'   each is read like a registry row on its platform, logged under its `Board` name, its postings filed under its
#'   district with the board's name as their `Posting_Source`. Only boards whose district is in `registry` are read.
#' @return A named list of frames.
#' @export
scrape_k12 <- function(config = current_state_config(), registry = read_k12_registry(), session_factory = NULL,
                       envir = parent.frame(), log_path = "scrape_log.csv", source = NULL,
                       extra_boards = read_k12_extra_boards()) {
  if (!inherits(config, "edjobs_state_config")) stop("scrape_k12(): set_state_config(state_config(...)) first")
  k12 <- if (is.null(config$k12)) k12_config() else config$k12
  src <- registry_scraper_source(source)
  pcol <- src$platform_col; id_col <- src$name_col
  scrape <- get0("safe_scrape", envir = envir, mode = "function", ifnotfound = safe_scrape)
  empty <- function(cols) as.data.frame(stats::setNames(rep(list(character(0)), length(cols)), cols), stringsAsFactors = FALSE)
  # Extra boards (0.176.0) after the registry's rows, each under its own source name.
  extra <- if (is.null(extra_boards)) NULL else extra_boards[extra_boards$District %in% registry[[id_col]], , drop = FALSE]
  extra_names <- if (is.null(extra)) character(0) else as.character(extra$Board)
  boards <- registry
  boards$.source <- as.character(registry[[id_col]])
  if (!is.null(extra) && nrow(extra)) {
    extra$.source <- as.character(extra$Board)
    boards <- dplyr::bind_rows(boards, extra[intersect(c(names(registry), ".source"), names(extra))])
  }
  groups <- if (is.null(k12$platforms)) stats::setNames(lapply(seq_len(nrow(boards)), function(i) i), boards$.source) else
    lapply(k12$platforms, function(p) which(boards[[pcol]] %in% p))
  frames <- lapply(names(groups), function(g) {
    rows <- boards[groups[[g]], , drop = FALSE]
    parts <- lapply(seq_len(nrow(rows)), function(i) {
      row <- rows[i, setdiff(names(rows), ".source"), drop = FALSE]
      name <- rows$.source[i]
      platform <- row[[pcol]]
      call <- scraper_call_for_row(src, row)
      if (is.null(call)) stop("scrape_k12(): no scraper spec for platform '", platform, "' (", name, ")")
      expected <- k12$expected_cols[[platform]]
      if (is.null(expected)) expected <- c("Title", "Location", "Posted_Date", "Link")
      df <- scrape(name, scrape_fn = function() run_scraper_call(call, session_factory = session_factory, envir = envir),
                   expected_cols = expected, log_path = log_path)
      if (!is.null(df) && nrow(df) > 0 && is.function(k12$after[[platform]])) df <- k12$after[[platform]](df, row)
      extra <- k12$extra[[platform]]; if (is.null(extra)) extra <- character(0)
      if (name %in% extra_names) k12_raw_rows(df, row, source = name, extra = extra) else k12_raw_rows(df, row, extra = extra)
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

is_k12_feed_row <- function(df, config) {
  n <- nrow(df)
  if (!n || is.null(config$feed)) return(rep(FALSE, n))
  src <- if ("Posting_Source" %in% names(df)) as.character(df$Posting_Source) else rep(NA_character_, n)
  url <- if ("url" %in% names(df)) as.character(df$url) else rep(NA_character_, n)
  (!is.na(src) & src == config$feed$label) | (!is.na(url) & url == config$feed$url)
}

#' The weekly K-12 build
#'
#' Standardizes `date_posted` per frame ([standardize_date()]), flags stale board ads ([flag_stale_board_postings()],
#' leaving statewide-feed rows unflagged), runs `k12$feed_step` (or binds `frames` when `NULL`), repairs text encoding
#' ([fix_title_encoding()] on `k12$text_cols`), sets `Archive_Date`, fills district towns ([fill_k12_locations()] when
#' `k12$fill_locations`), trims title detail ([move_title_detail()]), assigns posting identity (`k12$identity`), runs
#' `k12$after_identity`, writes the raw archive (`<archive_dir>/combined_<run_date>.csv`), refreshes SchoolSpring
#' endings ([refresh_schoolspring_endings()] when `k12$refresh_endings`), builds `combinedclean.csv`
#' (`k12$combinedclean` or [build_k12_combinedclean()]), and appends the history files ([write_k12_history()]).
#' @param frames A list of scraped K-12 frames (or a single data frame).
#' @param config The [state_config()]; its `k12` is the [k12_config()].
#' @param registry The K-12 registry ([read_k12_registry()]).
#' @param run_date The run date.
#' @param district_towns Optional `district_towns` table; `NULL` refreshes via [refresh_district_towns()].
#' @param oews_wages Optional OEWS wage table; `NULL` refreshes via [refresh_pay_benchmarks()].
#' @return Invisibly, `list(archived = <archived rows>, combinedclean = <counted dashboard rows>, feed_extras = <list>)`.
#' @export
build_k12 <- function(frames, config = current_state_config(), registry = read_k12_registry(),
                      run_date = Sys.Date(), district_towns = NULL, oews_wages = NULL) {
  if (!inherits(config, "edjobs_state_config")) stop("build_k12(): set_state_config(state_config(...)) first")
  k12 <- if (is.null(config$k12)) k12_config() else config$k12
  run_date <- as.Date(run_date)
  if (is.data.frame(frames)) frames <- list(frames)
  frames <- Filter(Negate(is.null), frames)
  frames <- lapply(frames, function(df) {
    if ("date_posted" %in% names(df)) {
      if (nrow(df) == 0) {
        df$date_posted <- as.Date(character(0))
      } else if (!inherits(df$date_posted, "Date")) {
        df$date_posted <- standardize_date(df$date_posted)
      }
    }
    flag_stale_board_postings(df, run_date, rule = config$stale_board_rule, board = !is_k12_feed_row(df, config))
  })

  feed_extras <- list()
  if (is.null(k12$feed_step)) {
    df <- dplyr::bind_rows(frames)
    message(sprintf("Stale board ads: %d of %d board posting(s) flagged (not counted).",
                    sum(is_stale_flagged(df$Stale_Reason)), nrow(df)))
  } else {
    res <- k12$feed_step(frames, run_date, registry)
    if (is.data.frame(res)) {
      df <- res
    } else {
      if (!is.list(res) || !is.data.frame(res$rows)) {
        stop("build_k12(): feed_step must return a data frame or list(rows = <data.frame>, extras = ...)")
      }
      df <- res$rows
      if (!is.null(res$extras)) feed_extras <- res$extras
    }
  }

  if ("Close_Date" %in% names(df)) df$Close_Date <- as.character(df$Close_Date)
  for (col in intersect(k12$text_cols, names(df))) df[[col]] <- fix_title_encoding(df[[col]])
  df$Archive_Date <- rep(run_date, nrow(df))

  if (isTRUE(k12$fill_locations)) {
    towns <- if (!is.null(district_towns)) district_towns else refresh_district_towns(config)
    reg_ids <- stats::setNames(as.character(registry$NCES_LEAID), registry$District)
    feed_rows <- if (isTRUE(k12$correct_feed_locations)) is_k12_feed_row(df, config) else rep(FALSE, nrow(df))
    df <- fill_k12_locations(df, towns, reg_ids, feed_rows = feed_rows)
    chg <- attr(df, "location_changes")
    if (!is.null(chg)) {
      if (isTRUE(k12$correct_feed_locations)) {
        message(sprintf("Places from district towns: %d filled, %d feed town(s) corrected.", chg[["filled"]], chg[["corrected"]]))
      } else {
        message(sprintf("Places from district towns: %d filled.", chg[["filled"]]))
      }
    }
  }

  df <- move_title_detail(df)
  df <- k12$identity(df)
  if (!is.null(k12$after_identity)) df <- k12$after_identity(df, run_date, registry, feed_extras)

  dir.create(k12$archive_dir, showWarnings = FALSE, recursive = TRUE)
  utils::write.csv(df, file = file.path(k12$archive_dir, paste0("combined_", run_date, ".csv")), row.names = FALSE)
  archived <- df

  if (isTRUE(k12$refresh_endings)) {
    tryCatch(refresh_schoolspring_endings(k12$archive_dir, k12$endings_path, today = run_date),
             error = function(e) message("SchoolSpring endings not updated: ", conditionMessage(e)))
  }

  wages <- if (!is.null(oews_wages)) oews_wages else refresh_pay_benchmarks(config = config)
  if (!is.null(k12$combinedclean)) {
    cc <- k12$combinedclean(archived, wages, registry, config)
  } else {
    abbr <- config_abbr(config)
    state_key <- if (is.na(abbr)) config$fips else abbr
    counted <- dplyr::distinct(drop_stale_rows(archived))
    cc <- build_k12_combinedclean(counted, wages, registry[c("District", "County")], state = state_key)
  }

  # Undated postings on a board unchanged for weeks carry the date it last changed (Mike 2026-12-05, option B).
  cc <- tryCatch(add_board_unchanged_since(cc, k12$archive_dir),
                 error = function(e) { message("Board unchanged since: not added: ", conditionMessage(e)); cc })

  dir.create(config$app_dir, showWarnings = FALSE, recursive = TRUE)
  utils::write.csv(cc, file = file.path(config$app_dir, "combinedclean.csv"), row.names = FALSE)
  write_k12_history(cc, config$app_dir, id_col = k12$history_id_col)
  invisible(list(archived = archived, combinedclean = cc, feed_extras = feed_extras))
}
