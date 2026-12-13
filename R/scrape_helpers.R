# Shared scraping-resilience helpers for both states' weekly pipelines (edjobs).
#
# Every per-institution/per-district scraper chunk previously called its
# scrape function bare: if a site's HTML changed, a page timed out, or a
# selector stopped matching, that uncaught error halted the ENTIRE weekly
# knit -- including the final munge chunks that write the CSVs the live app
# reads -- so a problem with one source silently prevented that week's data
# update for every other source too. There was also no persisted record of
# what each run actually scraped, so a source quietly returning 0 rows (a
# broken selector, not a genuine empty week) looked identical to a real
# empty week with nothing to distinguish them after the fact -- this is
# exactly how the Eastern Wyoming CC name typo went unnoticed for 17 months.
#
# safe_scrape() wraps a scrape function so a failure degrades to "this one
# source is missing from this week's data" instead of "nothing updated this
# week," and logs every run's outcome (ok/empty/error, row count, message)
# to scrape_log.csv so failures and selector drift are visible without
# having to notice a downstream count looks off.

#' Seconds one attempt of [perform_with_retry()] may take when the request sets no timeout
#' @keywords internal
PERFORM_TIMEOUT_SECS <- 90

#' Perform with retry
#'
#' Every fetch_*() function across this project's scraper files ends its
#' httr2 pipe with this instead of a bare req_perform() -- a single 429/503
#' against a shared multi-tenant host (Applitrack, SchoolSpring, ...) or a
#' transient blip against any other live source would otherwise drop that
#' whole source for the week with no recourse (confirmed real: Lincoln
#' County SD1 and Sublette County SD9 both logged a bare "HTTP 500 Internal
#' Server Error" on 2026-08-11 with no retry available). httr2's
#' req_retry() retries 429/503 and honors a Retry-After header by default; a
#' persistent failure (a genuinely broken/migrated tenant, a 404, a real
#' 500) still surfaces as an error after the retries, exactly as before --
#' safe_scrape() logs it the same as always. Takes and returns the same
#' shapes as req_perform() (path included, for fetch_google_drive_pdf()'s
#' streamed-to-disk download in salary_scrapers.R), so it drops into any
#' existing `request(...) \%>\% ... \%>\% req_perform()` pipe as a straight
#' substitution for the last step.
#' 
#' is_transient overrides which responses count as retryable (NULL keeps
#' httr2's 429/503 default) -- see is_transient_gateway_error() below.
#' @param req An httr2 request.
#' @param max_tries Total attempts, including the first.
#' @param path Optional file path to stream the response body to (as in `httr2::req_perform()`).
#' @param is_transient Optional function of a response returning TRUE when it should be retried; `NULL` keeps httr2's 429/503 default (see `is_transient_gateway_error()`).
#' @param timeout Seconds each attempt may take, used when `req` sets no timeout of its own (`httr2::req_timeout()`);
#'   `NULL` for none. Without one, a server that stops answering holds the update until the workflow's 40-minute
#'   cap: Utah's 2026-12-12 update lost 977 s to Morgan School District's two pages (1 s on 12-09; 31 s a page when
#'   timed that evening) and was stopped at the cap.
#' @return The httr2 response; an error if the last attempt fails.
#' @export
perform_with_retry <- function(req, max_tries = 3, path = NULL, is_transient = NULL, timeout = PERFORM_TIMEOUT_SECS) {
  if (!is.null(timeout) && is.null(req$options$timeout_ms)) req <- httr2::req_timeout(req, timeout)
  req <- httr2::req_retry(req, max_tries = max_tries, retry_on_failure = TRUE,
                          backoff = function(i) 2^i, is_transient = is_transient)
  tryCatch(
    httr2::req_perform(req, path = path),
    error = function(e) {
      msg <- paste(conditionMessage(e), tryCatch(conditionMessage(e$parent), error = function(...) ""))
      if (grepl("HTTP/2|Empty reply from server", msg, ignore.case = TRUE)) {
        return(httr2::req_perform(httr2::req_options(req, http_version = 2L), path = path))
      }
      stop(e)
    }
  )
}

#' Try one year of a federal source
#'
#' The year searches walk back from this calendar year to the newest year a
#' source has published. Only "not published" may move the search on: a 404
#' (BLS QCEW, the Census ACS for a vintage that doesn't exist yet) returns
#' `empty`; Urban Institute's empty list and SAIPE's 204 already read as no
#' rows. Any other error (a 5xx, a timeout) propagates, so the caller keeps
#' last run's file and logs the failure instead of shipping an older year as
#' if it were the newest (2026-11-17 review; responses for 2027 checked that
#' day).
#' @param expr The fetch for one year.
#' @param empty What a not-yet-published year returns (`data.frame()`, `NULL`).
#' @return `expr`'s value, or `empty` on a 404.
#' @keywords internal
try_federal_year <- function(expr, empty = data.frame()) {
  tryCatch(expr, httr2_http_404 = function(e) empty)
}

#' Is transient gateway error
#'
#' httr2's default retries only 429/503, so a 502/504 or a Cloudflare
#' 520-524 (origin unreachable/timed out) fails on the very first try. Ported
#' from Montana, where Roberts Public School lost 2026-09-22 and 09-29 to a
#' single 520/502 while its page was up. No Wyoming scraper uses it yet --
#' pass it for a source whose scrape_log errors are gateway 5xx.
#' @param resp An httr2 response.
#' @return TRUE for a 429, 502, 503, 504 or 520-524 status.
#' @export
is_transient_gateway_error <- function(resp) {
  httr2::resp_status(resp) %in% c(429, 502, 503, 504, 520:524)
}

#' Fetch json paginated
#'
#' Follows a JSON API's pagination link (defaulting to `resp[["next"]]`) until
#' exhausted, collecting records into a single consolidated data frame. Uses
#' httr2::resp_body_json(simplifyVector = TRUE) so that JSON null values across
#' mixed or optional fields (e.g. Urban Institute IPEDS/CCD directory/salary
#' endpoints) are converted into NA consistently without failing per-record
#' as.data.frame() calls.
#' @param url URL of the first page.
#' @param results_field Name of the field holding each page's records.
#' @param next_field Name of the field holding the next page's URL (empty or NULL on the last page).
#' @param max_pages Optional cap on pages fetched; `NULL` for no cap.
#' @param req_modifier Function applied to each `httr2::request()` before it's sent (headers, a user agent).
#' @return Data frame of every page's records bound together; an empty data frame when there are none.
#' @export
fetch_json_paginated <- function(url,
                                 results_field = "results",
                                 next_field = "next",
                                 max_pages = NULL,
                                 req_modifier = identity) {
  pages <- list()
  page_count <- 0L

  while (!is.null(url) && nzchar(url)) {
    if (!is.null(max_pages) && page_count >= max_pages) break

    req <- req_modifier(edjobs_request(url))
    resp <- req |> perform_with_retry() |> httr2::resp_body_json(simplifyVector = TRUE)
    res <- resp[[results_field]]

    if (is.data.frame(res) && nrow(res) > 0) {
      pages[[length(pages) + 1]] <- res
    } else if (is.list(res) && length(res) > 0) {
      pages[[length(pages) + 1]] <- as.data.frame(res)
    }

    page_count <- page_count + 1L
    url <- resp[[next_field]]
  }

  if (length(pages) == 0) return(data.frame())
  dplyr::bind_rows(pages)
}

#' Empty df
#'
#' Build a zero-row data frame with the given column names, so a failed or
#' empty scrape can still be bind_rows()'d/rbind()'d with everything else
#' without special-casing a NULL result at every call site.
#' @param cols Character vector of column names.
#' @return A zero-row data frame with those character columns.
#' @export
empty_df <- function(cols) {
  as.data.frame(
    stats::setNames(rep(list(character(0)), length(cols)), cols),
    stringsAsFactors = FALSE
  )
}

#' Log scrape result
#'
#' Append one row to the scrape run log, creating it with a header if it
#' doesn't exist yet.
#' @param source_name Name of the source, as it appears in the drift report.
#' @param status Outcome: "ok", "empty", "error", "rejected" and the like.
#' @param n_rows Rows the source returned.
#' @param error_message The error text, or NA.
#' @param log_path CSV log to append to; created with a header if missing.
#' @return The logged row (a one-row data frame), invisibly; called for appending it to `log_path`.
#' @export
log_scrape_result <- function(source_name, status, n_rows,
                               error_message = NA_character_,
                               log_path = "scrape_log.csv") {
  entry <- data.frame(
    timestamp = as.character(Sys.time()),
    source = source_name,
    status = status,
    n_rows = n_rows,
    error_message = error_message,
    stringsAsFactors = FALSE
  )
  utils::write.table(
    entry,
    file = log_path,
    sep = ",",
    row.names = FALSE,
    col.names = !file.exists(log_path),
    append = file.exists(log_path),
    # Quotes inside an error message are doubled (CSV standard). write.table's
    # default backslash-escapes them, which read.csv can't parse: every row
    # after such a message was lost (MT 2026-11-03: all HE sources).
    qmethod = "double"
  )
  invisible(entry)
}

#' Safe scrape
#'
#' Run scrape_fn() under tryCatch, log the outcome, and always return a data
#' frame with `expected_cols` -- the real scraped result on success, or an
#' empty frame with the same shape on failure/empty result, so a caller can
#' unconditionally rbind()/bind_rows() every source's result without checking
#' for NULL or a missing/misnamed column first.
#' @param source_name Name of the source, logged with the outcome.
#' @param scrape_fn Function of no arguments that returns the scraped data frame.
#' @param expected_cols Column names the result must have; an empty or failed scrape returns a zero-row frame with these.
#' @param log_path CSV log passed to `log_scrape_result()`.
#' @param retrieved_source Optional source key; with `app_dir`, a non-empty result records today as that source's
#'   retrieval date (record_source_retrieved()).
#' @param app_dir The dashboard's app folder, for `retrieved_source`.
#' @return Data frame: the scraper's result, or a zero-row frame with `expected_cols` on an error, a non-data-frame result or no rows.
#' @export
safe_scrape <- function(source_name, scrape_fn, expected_cols, log_path = "scrape_log.csv",
                        retrieved_source = NULL, app_dir = NULL) {
  # A re-run on the same day takes this source's saved result instead of requesting it again (R/scrape_cache.R).
  saved <- scrape_cache_get("sources", source_name)
  if (!is.null(saved)) {
    df <- saved$value
    n <- if (is.data.frame(df)) nrow(df) else 0L
    message("safe_scrape: ", source_name, ": today's saved result (", n, " rows), not requested again")
    log_scrape_result(source_name, status = if (n > 0) "ok" else "empty", n_rows = n, log_path = log_path)
    if (n == 0) return(empty_df(expected_cols))
    if (!is.null(retrieved_source) && !is.null(app_dir)) record_source_retrieved(retrieved_source, app_dir)
    return(df)
  }
  outcome <- tryCatch(
    list(df = scrape_fn(), error = NULL),
    error = function(e) list(df = NULL, error = conditionMessage(e))
  )

  if (!is.null(outcome$error)) {
    log_scrape_result(source_name, status = "error", n_rows = 0L,
                       error_message = outcome$error, log_path = log_path)
    message("safe_scrape: ", source_name, " failed: ", outcome$error)
    return(empty_df(expected_cols))
  }

  df <- outcome$df
  if (!is.null(df) && !is.data.frame(df)) {
    # A scraper must return a data frame; anything else is its bug, logged like any failure rather than stopping
    # the whole run outside the tryCatch (2026-11-17 review).
    msg <- paste0("scraper returned a ", class(df)[1], ", not a data frame")
    log_scrape_result(source_name, status = "error", n_rows = 0L, error_message = msg, log_path = log_path)
    message("safe_scrape: ", source_name, " failed: ", msg)
    return(empty_df(expected_cols))
  }
  if (is.null(df) || nrow(df) == 0) {
    log_scrape_result(source_name, status = "empty", n_rows = 0L, log_path = log_path)
    scrape_cache_put("sources", source_name, NULL)
    return(empty_df(expected_cols))
  }

  log_scrape_result(source_name, status = "ok", n_rows = nrow(df), log_path = log_path)
  if (!is.null(retrieved_source) && !is.null(app_dir)) record_source_retrieved(retrieved_source, app_dir)
  if ("Posted_Date" %in% names(df)) df$Posted_Date <- as.character(df$Posted_Date)
  if ("date_posted" %in% names(df)) df$date_posted <- as.character(df$date_posted)
  scrape_cache_put("sources", source_name, df)
  df
}

# ---------------------------------------------------------------------------
# Reference tables
# ---------------------------------------------------------------------------

#' `REFERENCE_TABLE_RULES`
#'
#' Files the pipeline re-downloads and keeps between runs. A failed or
#' partial download must never replace a good file, so each refresh goes
#' through write_reference_file(). `required`: columns at most 25\% blank.
#' `bounds`: the range every non-blank value must fall in -- generous, to
#' catch a units error or a misparsed column, not real change. `max_age`:
#' years the newest figure may lag the calendar year before
#' check_salary_drift.R calls the file stale.
#'
#' These are the tables every state refreshes (BLS OEWS and QCEW, IPEDS staff
#' pay). A state's own tables (MT's district crosswalk and OPI district
#' counties, WY's UW salary book) come from its `state_config()`
#' (`reference_tables`); `reference_table_rules()` gives both.
#' @export
REFERENCE_TABLE_RULES <- list(
  oews_role_wages = list(name = "BLS OEWS role wages", required = "Annual_Median",
                         bounds = list(Annual_Median = c(15000, 250000), Hourly_Median = c(7, 150)),
                         year_col = "Year", max_age = 2),
  qcew_county_school_pay = list(name = "BLS QCEW county school pay", required = "Avg_Annual_Pay",
                                bounds = list(Avg_Annual_Pay = c(15000, 150000)),
                                year_col = "Year", max_age = 2),
  ipeds_staff_salaries = list(name = "IPEDS staff salaries", required = "Avg_Salary",
                              bounds = list(Avg_Salary = c(15000, 400000)),
                              year_col = "Year", max_age = 3),
  district_towns = list(name = "CCD district towns", required = "Office_Town", year_col = "CCD_Year", max_age = 3)
)

#' Reference rules for
#'
#' The rules for the reference table at `path` (by file name, without
#' `.csv`), from `reference_table_rules()`.
#' @param path Path to a reference table CSV; its file name (without `.csv`) is the key.
#' @param rules All rules to look in.
#' @keywords internal
reference_rules_for <- function(path, rules = reference_table_rules()) {
  r <- rules[[sub("\\.csv$", "", basename(path))]]
  if (is.null(r)) stop("No reference-table rules for ", basename(path),
                       " (REFERENCE_TABLE_RULES, or the state's state_config(reference_tables = ))")
  r
}

#' Reference table problem
#'
#' Why `new` shouldn't replace `old` (NULL when it's fine): fewer than
#' `min_share` of the current rows, a required column missing or mostly
#' blank, a value out of bounds, or a newest `year_col` older than the
#' current file's. With `old = NULL`, it checks a file on
#' its own.
#' @param new The refreshed table (data frame), or NULL.
#' @param rules That table's rules (one element of `reference_table_rules()`).
#' @param old The table it would replace, or `NULL` to check `new` on its own.
#' @param min_share Smallest share of `old`'s rows `new` may have.
#' @return A one-line reason the table shouldn't be used, or `NULL` when it passes.
#' @export
reference_table_problem <- function(new, rules, old = NULL, min_share = 0.9) {
  if (is.null(new) || nrow(new) == 0) return("no rows")
  if (!is.null(old) && nrow(new) < min_share * nrow(old)) {
    return(sprintf("%d rows, down from %d", nrow(new), nrow(old)))
  }
  for (col in rules$required) {
    if (!col %in% names(new)) return(paste0("no ", col, " column"))
    blank <- mean(is.na(new[[col]]) | trimws(as.character(new[[col]])) == "")
    if (blank > 0.25) return(sprintf("%s is %.0f%% blank", col, 100 * blank))
  }
  for (col in intersect(names(rules$bounds), names(new))) {
    v <- suppressWarnings(as.numeric(new[[col]]))
    lim <- rules$bounds[[col]]
    out <- !is.na(v) & (v < lim[1] | v > lim[2])
    if (any(out)) {
      return(sprintf("%d %s value(s) outside %s-%s (e.g. %s)", sum(out), col,
                     format(lim[1], big.mark = ",", scientific = FALSE),
                     format(lim[2], big.mark = ",", scientific = FALSE), v[out][1]))
    }
  }
  # An older year never replaces a newer one: a year search that fell back past a failed newest year would
  # otherwise overwrite the file and stamp today as its retrieval date (2026-11-17 review).
  yc <- rules$year_col
  if (!is.null(old) && length(yc) == 1 && !is.na(yc) && yc %in% names(new) && yc %in% names(old)) {
    newest <- function(x) suppressWarnings(max(as.numeric(x), na.rm = TRUE))
    if (is.finite(newest(old[[yc]])) && is.finite(newest(new[[yc]])) && newest(new[[yc]]) < newest(old[[yc]])) {
      return(sprintf("%s %s is older than the current file's %s", yc, newest(new[[yc]]), newest(old[[yc]])))
    }
  }
  NULL
}

#' Write reference file
#'
#' Writes a refreshed reference table only when reference_table_problem()
#' finds nothing wrong against the file it would replace; otherwise keeps
#' that file. Logs "Reference: <name>" to scrape_log.csv either way. Returns
#' TRUE when it wrote.
#' @param new The refreshed table (data frame).
#' @param path CSV path to write; its file name picks the rules.
#' @param log_path CSV log for the outcome.
#' @param retrieved_source Optional source key: a written (accepted) table records today as its retrieval date in
#'   the same folder's source_retrieved_dates.csv.
#' @return TRUE (invisibly) when the file was written, FALSE when the existing file was kept.
#' @export
write_reference_file <- function(new, path, log_path = "scrape_log.csv", retrieved_source = NULL) {
  rules <- reference_rules_for(path)
  old <- if (file.exists(path)) utils::read.csv(path, stringsAsFactors = FALSE) else NULL
  problem <- reference_table_problem(new, rules, old)
  if (!is.null(problem)) {
    message(rules$name, ": kept the existing file, refreshed table rejected (", problem, ")")
    log_scrape_result(paste("Reference:", rules$name), "rejected", if (is.null(new)) 0L else nrow(new),
                      error_message = problem, log_path = log_path)
    return(invisible(FALSE))
  }
  utils::write.csv(new, path, row.names = FALSE)
  log_scrape_result(paste("Reference:", rules$name), "ok", nrow(new), log_path = log_path)
  if (!is.null(retrieved_source)) record_source_retrieved(retrieved_source, dirname(path))
  invisible(TRUE)
}

#' Log reference result
#'
#' For a refresh that found the file already current, or failed outright.
#' @param path CSV path of the reference table.
#' @param status Outcome to log, e.g. "current" or "error".
#' @param error_message Why the refresh didn't run, or NA.
#' @param log_path CSV log to append to.
#' @return Called for its side effect (a row in `log_path`).
#' @export
log_reference_result <- function(path, status, error_message = NA_character_, log_path = "scrape_log.csv") {
  rules <- reference_rules_for(path)
  n <- if (file.exists(path)) nrow(utils::read.csv(path)) else 0L
  if (!is.na(error_message)) message(rules$name, " refresh skipped: ", error_message)
  log_scrape_result(paste("Reference:", rules$name), status, n, error_message = error_message, log_path = log_path)
}

#' Reference table status
#'
#' One row per reference table in `app_dir` that needs a human look: its
#' refresh failed, was rejected or didn't run this run (per `scrape_log`
#' rows dated `today`), its newest figure is older than `max_age` years, or
#' the file itself fails its rules. check_salary_drift.R reports these.
#' @param app_dir The dashboard's app folder, where the reference tables live.
#' @param scrape_log This run's scrape log (data frame read from `scrape_log.csv`).
#' @param today The run's date; only log rows from that day count.
#' @param this_year The calendar year a table's newest figure is compared with.
#' @return Data frame with one row per table that needs a look: `name`, `file`, `problem`; zero rows when all are fine.
#' @export
reference_table_status <- function(app_dir, scrape_log, today = Sys.Date(),
                                   this_year = as.integer(format(today, "%Y"))) {
  todays_log <- scrape_log[as.Date(substr(scrape_log$timestamp, 1, 10)) == today, , drop = FALSE]
  if (is.null(current_state_config())) warning("reference_table_status(): no state_config() loaded, so only the shared tables are checked")
  all_rules <- reference_table_rules()
  rows <- lapply(names(all_rules), function(key) {
    rules <- all_rules[[key]]
    path <- file.path(app_dir, paste0(key, ".csv"))
    if (!file.exists(path)) return(NULL)   # tables are per state; verify_schema.R catches a lost one
    problems <- character(0)
    log <- todays_log[todays_log$source == paste("Reference:", rules$name), , drop = FALSE]
    if (nrow(log) == 0) {
      problems <- c(problems, "no refresh logged this run")
    } else {
      last <- log[nrow(log), ]
      if (last$status %in% c("error", "rejected")) {
        problems <- c(problems, paste0("refresh ", last$status, " (", last$error_message, "); the previous file was kept"))
      }
    }
    tbl <- utils::read.csv(path, stringsAsFactors = FALSE)
    problem <- reference_table_problem(tbl, rules)
    if (!is.null(problem)) problems <- c(problems, paste("file fails its rules:", problem))
    if (!is.na(rules$year_col) && rules$year_col %in% names(tbl)) {
      newest <- suppressWarnings(max(as.integer(sub("^\\D*(\\d{4}).*$", "\\1", tbl[[rules$year_col]])), na.rm = TRUE))
      if (is.finite(newest) && this_year - newest > rules$max_age) {
        problems <- c(problems, sprintf("newest figure is from %d", newest))
      }
    }
    if (length(problems) == 0) return(NULL)
    data.frame(name = rules$name, file = basename(path), problem = paste(problems, collapse = "; "),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) data.frame(name = character(0), file = character(0), problem = character(0)) else out
}

#' Standardize a posted date
#'
#' Parses the posted-date text the scrapers return into a `Date`: drops a trailing note in parentheses (a time zone
#' such as "(UTC)"), then tries "Oct 23 2025 6:00 AM", "October 23 2025 6:00 AM", year-month-day, month-day-year,
#' day-month-year and "2025-10-23 06:00:00" in that order. Unparseable text gives `NA`. Moved from both states'
#' pipeline Rmd (phase 5 close-out, 2026-11-16).
#' @param x Posted dates (character, factor or Date).
#' @return A `Date` vector; NA where the text can't be parsed.
#' @export
standardize_date <- function(x) {
  x <- as.character(x)
  x <- stringr::str_remove(x, "\\s*\\(.*\\)$")
  parsed <- lubridate::parse_date_time(
    x,
    orders = c("b d Y h:M p", "B d Y h:M p", "ymd", "mdy", "dmy", "Y-m-d H:M:S"),
    tz = "UTC", quiet = TRUE
  )
  as.Date(parsed)
}
