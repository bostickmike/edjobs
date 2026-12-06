# Shared parts of the weekly drift and data-quality checks: page-text job
# signal scoring and LLM verdicts, title lint, keyword conflicts, Other-share
# and pay-coverage checks, salary value checks, and the scraper auto-fix
# helpers (issue markers, engine choice, escalation to Claude). Moved from the
# MT and WY repos' drift_check.R in phase 2 (2026-11-11), where these
# definitions were identical. Each state's drift_check.R keeps its source
# dispatch, baselines, statewide feed and issue body code.

#' Pay coverage counts
#'
#' One row per source: postings (n) and how many state pay (with_pay).
#' @param names Each posting's source name.
#' @param has_pay Logical, one per posting: does it state pay?
#' @return Data frame with one row per source: `name`, `n`, `with_pay`.
#' @export
pay_coverage_counts <- function(names, has_pay) {
  if (length(names) == 0) {
    return(data.frame(name = character(0), n = integer(0), with_pay = integer(0),
                      stringsAsFactors = FALSE))
  }
  n <- tapply(rep(1L, length(names)), names, sum)
  with_pay <- tapply(as.integer(has_pay), names, sum)
  data.frame(name = names(n), n = as.integer(n), with_pay = as.integer(with_pay[names(n)]),
             stringsAsFactors = FALSE)
}

#' Flag pay coverage drop
#'
#' current: pay_coverage_counts() for this run. history: a list of the same,
#' one per archived week that had Pay_* (the caller reads each week's last run,
#' `last_run_each_week()`). A source is flagged when it has at
#' least min_weeks weeks with min_postings or more postings, its average
#' share with pay over those weeks is at least min_share, and this run --
#' with min_postings or more postings, so a source that lost its postings is
#' left to flag_drift() -- has a share at or below drop_threshold times that
#' average.
#' @param current `pay_coverage_counts()` for this update.
#' @param history List of the same, one per archived week with pay columns.
#' @param min_weeks Weeks of history a source needs.
#' @param min_postings Postings a source needs this update.
#' @param min_share Usual share of postings stating pay a source needs to be watched.
#' @param drop_threshold Flag when this update's share is at most this fraction of the usual share.
#' @return Data frame of flagged sources: `name`, `mean_share`, `n_weeks`, `n`, `with_pay`.
#' @export
flag_pay_coverage_drop <- function(current, history, min_weeks = 2, min_postings = 3,
                                   min_share = 0.4, drop_threshold = 0.2) {
  empty <- data.frame(name = character(0), mean_share = numeric(0), n_weeks = integer(0),
                      n = integer(0), with_pay = integer(0), stringsAsFactors = FALSE)
  weeks <- do.call(rbind, history)
  if (is.null(weeks) || nrow(weeks) == 0 || nrow(current) == 0) return(empty)
  weeks <- weeks[weeks$n >= min_postings, , drop = FALSE]
  if (nrow(weeks) == 0) return(empty)
  weeks$share <- weeks$with_pay / weeks$n
  baseline <- data.frame(
    name = sort(unique(weeks$name)),
    stringsAsFactors = FALSE
  )
  baseline$n_weeks <- as.integer(table(weeks$name)[baseline$name])
  baseline$mean_share <- as.numeric(tapply(weeks$share, weeks$name, mean)[baseline$name])

  merged <- merge(baseline, current, by = "name")
  merged <- merged[merged$n >= min_postings & merged$n_weeks >= min_weeks &
                     merged$mean_share >= min_share, , drop = FALSE]
  flagged <- merged[merged$with_pay / merged$n <= merged$mean_share * drop_threshold, , drop = FALSE]
  if (nrow(flagged) == 0) return(empty)
  flagged[order(-flagged$mean_share), c("name", "mean_share", "n_weeks", "n", "with_pay")]
}

#' Build pay coverage report markdown
#' @param flagged `flag_pay_coverage_drop()` rows plus `type`.
#' @param date Date in the section heading.
#' @return Character vector of markdown lines; empty when nothing is flagged.
#' @export
build_pay_coverage_report_markdown <- function(flagged, date = Sys.Date()) {
  if (nrow(flagged) == 0) return(character(0))
  c(
    paste0("### Posted pay went missing (", date, ")"),
    "",
    paste("These sources still return postings, but far fewer of them carry the pay the posting states",
          "than usual -- the pay field or detail request the scraper reads has likely changed.",
          "Postings and counts are unaffected; the Posted Pay column is blank for them."),
    "",
    sprintf("- **%s** (%s): usually %.0f%% of postings state pay, now %d of %d",
            flagged$name, flagged$type, 100 * flagged$mean_share, flagged$with_pay, flagged$n),
    ""
  )
}

#' Build location coverage report markdown
#'
#' A college whose postings still arrive but no longer carry the Location they used to (the weekly check reuses
#' `flag_pay_coverage_drop()` on `pay_coverage_counts(Institution, has Location)`). Location places a posting at
#' its campus: on a shared board (`assign_shared_board_institutions()`) it picks the institution, elsewhere the
#' campus town and map dot, so a lost Location usually means the board's markup changed. Colleges whose boards
#' never show one (Utah's otech, utahtech and uvu NEOGOV cards) have no usual share and are never flagged.
#' Replayed on the archives (2026-12-02): 2 flags in 122 WY weeks, both real (Western Wyoming Community College
#' lost every Location on 2025-09-19 and 09-26 and had them back on 10-03); 0 in MT's 18 weeks.
#' @param flagged `flag_pay_coverage_drop()` rows (with_pay = postings with a Location) plus `type`.
#' @param date Date in the section heading.
#' @return Character vector of markdown lines; empty when nothing is flagged.
#' @export
build_location_coverage_report_markdown <- function(flagged, date = Sys.Date()) {
  if (nrow(flagged) == 0) return(character(0))
  c(
    paste0("### Posting locations went missing (", date, ")"),
    "",
    paste("These colleges still return postings, but far fewer of them carry a Location than usual --",
          "the board's markup has likely changed. Their postings fall back to the main campus (and, on a",
          "shared board, to the board's owner)."),
    "",
    sprintf("- **%s** (%s): usually %.0f%% of postings have a Location, now %d of %d",
            flagged$name, flagged$type, 100 * flagged$mean_share, flagged$with_pay, flagged$n),
    ""
  )
}

#' Attach scrape log errors
#'
#' A source dropping to (near) zero is ambiguous on count alone: a genuinely
#' quiet week looks identical to a scraper that started erroring. But
#' safe_scrape() (scrape_helpers.R) already logs which one happened, to
#' scrape_log.csv, in the very same pipeline run that produced this week's
#' drift-flagged counts -- so check there first, before spending a live
#' chromote render on a guess. A source whose most recent logged attempt
#' this run was a real "error" (not "empty") is a much stronger and cheaper
#' signal: the registered URL itself is broken (a dead ATS tenant, a DNS
#' failure, a migrated platform, an HTTP error perform_with_retry() couldn't
#' recover from), not just "no visible postings right now". scrape_log's
#' `source` strings are the flagged `name` itself or the name behind a
#' platform prefix ("Apptegy/chromote: <District>", which MT logs), so a
#' source matches when it equals the name or ends with ": <name>". Not by
#' substring: "Fremont County School District 1" is inside "... District 14",
#' "Helena Public Schools" inside "East Helena Public Schools" (2026-11-17
#' review: a flagged source took another's error, became
#' `confirmed_broken`, and its auto-fix issue was never filed).
#' @param flagged Flagged sources (a `name` column).
#' @param scrape_log This update's scrape log.
#' @return `flagged` with a `scrape_error` column: the logged error, or NA.
#' @export
attach_scrape_log_errors <- function(flagged, scrape_log) {
  flagged$scrape_error <- rep(NA_character_, nrow(flagged))
  if (nrow(flagged) == 0 || nrow(scrape_log) == 0) return(flagged)

  # Keep only each source's single most recent logged attempt -- a source
  # that errored earlier in the run but succeeded on a later retry/re-run
  # must NOT be reported as currently broken, so status is checked on the
  # latest attempt, not on "was there ever an error this run".
  # Rows that aren't a source's own scrape: MT's LLM shadow pilot ("LLMExtract: <district>", which never feeds the
  # data) and reference-table refreshes ("Reference: ..."). A Gemini error must not read as the district's.
  scrape_log <- scrape_log[!grepl("^(LLMExtract|Reference):", scrape_log$source), , drop = FALSE]
  if (nrow(scrape_log) == 0) return(flagged)
  latest <- scrape_log[order(scrape_log$timestamp), ]
  latest <- latest[!duplicated(latest$source, fromLast = TRUE), ]
  errors <- latest[!is.na(latest$status) & latest$status == "error", ]
  if (nrow(errors) == 0) return(flagged)

  for (i in seq_len(nrow(flagged))) {
    hits <- which(errors$source == flagged$name[i] | endsWith(errors$source, paste0(": ", flagged$name[i])))
    if (length(hits) > 0) flagged$scrape_error[i] <- errors$error_message[hits[1]]
  }
  flagged
}

#' Build implausible pay report markdown
#'
#' Report section for this week's posted amounts that drop_implausible_pay()
#' blanked (rows of `bad`: source, title, Pay_Min, Pay_Max, Pay_Unit,
#' Pay_Text). A misread -- a fee, a benefit's value -- usually means the
#' extractor needs a new skip rule; a real but unusual figure means
#' PAY_PLAUSIBLE_RANGE needs widening.
#' @param bad Rows whose posted pay was blanked (source, type, title and the pay columns).
#' @param date Date in the section heading.
#' @param max_rows Most rows listed.
#' @return Character vector of markdown lines; empty when `bad` has no rows.
#' @export
build_implausible_pay_report_markdown <- function(bad, date = Sys.Date(), max_rows = 25) {
  if (nrow(bad) == 0) return(character(0))
  shown <- utils::head(bad, max_rows)
  amount <- ifelse(shown$Pay_Min == shown$Pay_Max | is.na(shown$Pay_Max),
                   sprintf("$%s", format(shown$Pay_Min, big.mark = ",")),
                   sprintf("$%s-$%s", format(shown$Pay_Min, big.mark = ","), format(shown$Pay_Max, big.mark = ",")))
  c(
    paste0("### Posted pay blanked as implausible (", date, ")"),
    "",
    paste("These amounts were read from the postings but fall outside PAY_PLAUSIBLE_RANGE",
          "(edjobs, R/k12_he_classification.R) for their unit, so the dashboard shows no posted pay for them.",
          "The raw archive keeps them. A misread needs an extractor fix; a real figure needs the range widened."),
    "",
    sprintf("- **%s** (%s) \"%s\": %s per %s -- \"%s\"",
            shown$source, shown$type, shown$title, amount, ifelse(is.na(shown$Pay_Unit), "unknown unit", shown$Pay_Unit),
            substr(gsub("[\r\n]+", " ", shown$Pay_Text), 1, 120)),
    if (nrow(bad) > max_rows) sprintf("- ...and %d more", nrow(bad) - max_rows),
    ""
  )
}

#' Check salary coverage
#'
#' Salary data (WSBA for K-12, IPEDS for Higher Ed -- see salary_scrapers.R
#' and ipeds_salary_scraper.R) has a small, essentially fixed universe (48
#' WY school districts, 9 WY public HE institutions) and changes far less
#' often than job postings (once a year, not weekly), so a trailing
#' statistical baseline like flag_drift() doesn't fit. Instead this is a
#' hard assertion against that known universe size: a parser silently
#' extracting fewer matched records than the known-fixed count is the same
#' failure signature as the Applitrack encoding bug -- the scrape "succeeds"
#' (safe_scrape logs status "ok", n_rows > 0) while quietly returning much
#' less real data than before, because the source changed its page/PDF/API
#' layout out from under the parser.
#' @param name Source name, for the report.
#' @param actual How many districts or colleges have a value now.
#' @param expected How many had one in the last update's files.
#' @param min_ok Smallest acceptable `actual`.
#' @return `NULL` when coverage is fine; otherwise a one-row data frame (`name`, `expected`, `actual`).
#' @export
check_salary_coverage <- function(name, actual, expected, min_ok = expected) {
  if (actual >= min_ok) return(NULL)
  data.frame(name = name, expected = expected, actual = actual, stringsAsFactors = FALSE)
}

#' Check salary value bounds
#'
#' actual: named numeric vector (name = district/institution, value = salary).
#' @param name Source name, for the report.
#' @param actual Named numeric vector: entity -> value.
#' @param min_ok Lowest plausible value.
#' @param max_ok Highest plausible value.
#' @return `NULL` when all values are in bounds; otherwise a data frame of the out-of-bounds entities.
#' @export
check_salary_value_bounds <- function(name, actual, min_ok, max_ok) {
  bad <- actual < min_ok | actual > max_ok
  bad[is.na(bad)] <- FALSE
  if (!any(bad)) return(NULL)
  data.frame(
    name = name, entity = names(actual)[bad], value = unname(actual[bad]),
    min_ok = min_ok, max_ok = max_ok, stringsAsFactors = FALSE
  )
}

#' Check salary yoy plausibility
#'
#' current/prior: named numeric vectors (name = district/institution),
#' compared pairwise by name. Flags an entity whose |\% change| both (a)
#' exceeds hard_ceiling outright (a settlement essentially never moves this
#' much in one real year) and (b) is a real statistical outlier against
#' every OTHER entity's change this same run (median absolute deviation,
#' robust to one or two entities genuinely having an unusual year) --
#' requiring both avoids flagging a single district with a real large
#' settlement while every other district also moved a lot (a real
#' statewide event, not a parser bug), and avoids flagging a small
#' percentage move that's just normal variation.
#' @param current Named numeric vector of this year's values.
#' @param prior Named numeric vector of last year's values.
#' @param hard_ceiling Absolute change (a proportion) a flag must exceed.
#' @param mad_multiplier How many median absolute deviations from the median change a flag must be.
#' @return `NULL` when nothing is an outlier; otherwise a data frame of flagged entities with `prior`, `current` and `pct_change`.
#' @export
check_salary_yoy_plausibility <- function(current, prior, hard_ceiling = 0.25, mad_multiplier = 5) {
  common <- intersect(names(current), names(prior))
  cur <- current[common]
  pri <- prior[common]
  valid <- !is.na(cur) & !is.na(pri) & pri != 0
  if (sum(valid) < 3) return(NULL)  # too few points for a cross-sectional outlier check to mean anything

  pct_change <- (cur[valid] - pri[valid]) / pri[valid]
  center <- stats::median(pct_change)
  spread <- stats::mad(pct_change)

  is_outlier <- if (spread > 0) {
    abs(pct_change - center) > mad_multiplier * spread & abs(pct_change) > hard_ceiling
  } else {
    # A zero spread means every peer moved by (near) the exact same amount
    # -- a MAD-based threshold would then be 0, and "greater than 0" would
    # flag ordinary tiny floating-point variation between otherwise-equal
    # changes. Fall back to the hard ceiling alone: still lets a genuine
    # uniform statewide move of, say, 15% through untouched (below the
    # ceiling), while still catching one district at 47% against five
    # peers that didn't move at all (this function's whole reason to
    # exist), which a spread-based threshold of 0 could never do since
    # nothing can exceed a threshold of Inf.
    abs(pct_change) > hard_ceiling
  }
  if (!any(is_outlier)) return(NULL)

  data.frame(
    name = names(pct_change)[is_outlier],
    prior = unname(pri[valid][is_outlier]),
    current = unname(cur[valid][is_outlier]),
    pct_change = unname(pct_change[is_outlier]),
    stringsAsFactors = FALSE
  )
}

#' Score page text for job signal
#'
#' page_text: visible rendered text of a live page (document.body.innerText
#' via chromote, same technique used for the 2026-08-03 manual spot-check).
#' Returns one of "likely_broken", "looks_genuinely_empty", or
#' "inconclusive" -- deliberately three-valued rather than a boolean, since
#' a page that's neither clearly job-signal-positive nor clearly says "no
#' openings" (e.g. a fetch error, a redirect to an unrelated page) shouldn't
#' be silently folded into either bucket.
#' @param page_text Visible text of the live page (NULL, NA, empty or not one string: "inconclusive").
#' @return "likely_broken", "looks_genuinely_empty" or "inconclusive".
#' @export
score_page_text_for_job_signal <- function(page_text) {
  # NULL comes back when a page has no body text (chromote's innerText is undefined): MT's 12-03 run crashed here.
  if (!is.character(page_text) || length(page_text) != 1 || is.na(page_text) ||
      !nzchar(trimws(page_text))) {
    return("inconclusive")
  }

  negative_signal <- grepl(
    "no (open |current )?(job|position|vacan)|no openings|not currently (hiring|accepting)|there are (currently )?no",
    page_text, ignore.case = TRUE
  )

  positive_hits <- lengths(regmatches(
    page_text,
    gregexpr("apply now|view details|job title|posted:|closing date|date posted|JobID", page_text, ignore.case = TRUE)
  ))

  if (negative_signal && positive_hits < 3) {
    "looks_genuinely_empty"
  } else if (positive_hits >= 3) {
    "likely_broken"
  } else {
    "inconclusive"
  }
}

#' `STANDING_POOL_PATTERN`
#'
#' verdict: from score_page_text_for_job_signal() ("likely_broken" /
#'   "looks_genuinely_empty" / "inconclusive"), or "confirmed_broken" /
#'   "no_url_available" set upstream in corroborate_drift.R.
#' llm_titles: from llm_titles_from_page_text() -- character(0) when the LLM
#'   read the page and found nothing; NULL when no reading happened (no key,
#'   blank page, a failed call), which leaves the verdict as it was.
#' 
#' Returns list(verdict, note):
#'   - LLM found real postings and we weren't already at confirmed_broken ->
#'     promote to "likely_broken" and say what it found (the scraper returned
#'     ~0 but these are demonstrably on the page).
#'   - LLM found nothing AND the text signal was only "inconclusive" ->
#'     downgrade to "looks_genuinely_empty" (conservative: both weak signals
#'     now agree there's nothing there).
#'   - otherwise: unchanged.
#' Standing substitute-recruiting lists ("We are always looking for
#' substitutes: bus driver substitutes, kitchen substitutes, ...") read like
#' postings to an LLM, but most boards that run them aren't posting jobs there.
#' Lone Rock (MT issue #13, 2026-11-10): its two real openings came down, the
#' scraper rightly returned 0, and the LLM's six substitute lines made it
#' "likely_broken". Whether a substitute line is a missed posting depends on
#' the source: 127 of 183 MT and 49 of 59 WY direct sources list substitute
#' postings themselves (last 8 weeks, 2026-11-10). So the lines are set aside
#' only when the source's own recent titles have none.
#' @export
STANDING_POOL_PATTERN <- "(?i)\\bsub(stitute)?s?\\b"

#' Drop standing pool titles
#'
#' llm_titles minus substitute lines when history_titles (the source's own
#' recent titles) has no substitute title; NULL history keeps everything.
#' @param llm_titles Titles an LLM read off the live page.
#' @param history_titles The source's own recent titles, or `NULL`.
#' @return `llm_titles`, less substitute-pool lines when the source never posts substitute jobs.
#' @export
drop_standing_pool_titles <- function(llm_titles, history_titles = NULL) {
  if (is.null(history_titles) || !length(llm_titles)) return(llm_titles)
  if (any(grepl(STANDING_POOL_PATTERN, history_titles, perl = TRUE))) return(llm_titles)
  llm_titles[!grepl(STANDING_POOL_PATTERN, llm_titles, perl = TRUE)]
}

#' Week of a date
#'
#' The Monday that starts each date's ISO week (Monday to Sunday), as a Date: the key every "week" in the
#' history checks uses, whatever the run cadence.
#' @param d Dates, or "YYYY-MM-DD" text.
#' @return Dates, each a Monday.
#' @keywords internal
week_start <- function(d) {
  d <- as.Date(d)
  d - (as.POSIXlt(d)$wday + 6L) %% 7L
}

#' Each week's last run
#'
#' Of the dated runs in `x` (dates, or file names carrying a `YYYY-MM-DD` date), the last one in each ISO week
#' (`week_start()`), oldest first; elements with no date are dropped. History checks whose thresholds and
#' averages were measured on weekly runs (drift baselines, pay coverage, Other share) read one run a week
#' through this, so their "weeks" stay weeks when the pipeline runs twice a week (2026-11-17). Weekly runs
#' pass through unchanged, except a re-run in the same week, which now replaces the earlier run.
#' @param x Dates, "YYYY-MM-DD" text, or paths whose base name holds one such date.
#' @return The kept elements of `x`, as given.
#' @export
last_run_each_week <- function(x) {
  if (!length(x)) return(x)
  s <- if (inherits(x, "Date")) format(x) else basename(as.character(x))
  m <- regexpr("\\d{4}-\\d{2}-\\d{2}", s)
  x <- x[m > 0]
  if (!length(x)) return(x)
  d <- as.Date(regmatches(s, m))
  o <- order(d)
  x <- x[o]
  x[!duplicated(week_start(d[o]), fromLast = TRUE)]
}

#' Archive files from the last days
#'
#' The dated archive files (`combined_YYYY-MM-DD.csv`, `hedata_YYYY-MM-DD.xlsx`) in `dir` matching `pattern`
#' whose date is less than `days` days before the newest one's, oldest first, leaving out `exclude_date` (this
#' run's own archive). History windows are counted in days, not files (2026-11-17): with two runs a week, the
#' last 8 files cover only 4 weeks.
#' @param dir The archive directory.
#' @param pattern File-name pattern.
#' @param days Window length in days (56 = the 8 weekly runs these windows were measured on).
#' @param exclude_date A "YYYY-MM-DD" date to leave out, or NULL.
#' @return Full paths, possibly empty.
#' @export
recent_archive_files <- function(dir, pattern, days = 56, exclude_date = NULL) {
  files <- sort(list.files(dir, pattern = pattern, full.names = TRUE))
  files <- files[grepl("\\d{4}-\\d{2}-\\d{2}", basename(files))]
  run_date <- regmatches(basename(files), regexpr("\\d{4}-\\d{2}-\\d{2}", basename(files)))
  if (!is.null(exclude_date)) {
    files <- files[run_date != exclude_date]
    run_date <- run_date[run_date != exclude_date]
  }
  if (!length(files)) return(character(0))
  run_date <- as.Date(run_date)
  files[run_date > max(run_date) - days]
}

#' Recent source titles
#'
#' The titles one source returned in the archived runs of the last `days` days, counted back from the
#' newest archive's date (K-12: Archivek12_Data District/title; "Higher Ed": Archived_HE_Data
#' Institution/Title), or NULL when there are no archives to read. Days, not a number of files
#' (2026-11-17): with two runs a week, the last 8 files would cover only 4 weeks.
#' @param name District or college name, as archived.
#' @param type "K-12" or "Higher Ed".
#' @param days How many days back from the newest archive to read (56 days = 8 weeks).
#' @param k12_dir Folder of the raw K-12 archives.
#' @param he_dir Folder of the raw higher-ed archives.
#' @return Character vector of the source's titles over those days, or `NULL` when there are no archives.
#' @export
recent_source_titles <- function(name, type = "K-12", days = 56, k12_dir = "Archivek12_Data", he_dir = "Archived_HE_Data") {
  he <- type %in% c("Higher Ed", "HE")   # check_drift.R labels HE sources "Higher Ed"
  files <- recent_archive_files(if (he) he_dir else k12_dir,
                                if (he) "^hedata_\\d{4}-\\d{2}-\\d{2}\\.xlsx$" else "^combined_\\d{4}-\\d{2}-\\d{2}\\.csv$", days)
  if (!length(files)) return(NULL)
  unlist(lapply(files, function(f) tryCatch({
    x <- if (he) as.data.frame(readxl::read_excel(f, col_types = "text")) else utils::read.csv(f, colClasses = "character")
    if (he) x$Title[x$Institution %in% name] else x$title[x$District %in% name]
  }, error = function(e) character(0))))
}

#' Title match key
#'
#' A title reduced for comparing an LLM's reading of a page with what a scraper
#' returned: lower case, a trailing file extension (".docx", ".pdf") dropped,
#' runs of anything but letters and digits made one space.
#' @param x Titles.
#' @keywords internal
title_match_key <- function(x) {
  x <- tolower(as.character(x))
  x[is.na(x)] <- ""
  x <- sub("\\.(docx?|pdf|html?)$", "", trimws(x))
  trimws(gsub("[^a-z0-9]+", " ", x))
}

#' Drop titles already scraped
#'
#' llm_titles minus those the scraper returned this run (current_titles): equal
#' after title_match_key(), or one containing the other when the shorter key has
#' at least 8 characters (a scraped "Coach 8/7/2026.docx" suffix, an LLM's extra
#' words). Sublette County SD 1 (WY issue 7, 2026-11-11/13): the scraper returned
#' its one item, "Substitutes", the LLM read the same "Substitutes" off the page,
#' and that alone made it "likely_broken" two weeks running. NULL or empty
#' current_titles keeps everything.
#' @param llm_titles Titles an LLM read off the live page.
#' @param current_titles Titles the scraper returned this update.
#' @keywords internal
drop_titles_already_scraped <- function(llm_titles, current_titles = NULL) {
  if (!length(llm_titles) || !length(current_titles)) return(llm_titles)
  cur <- unique(title_match_key(current_titles))
  cur <- cur[nzchar(cur)]
  if (!length(cur)) return(llm_titles)
  covered <- vapply(title_match_key(llm_titles), function(k) {
    if (!nzchar(k)) return(FALSE)
    if (k %in% cur) return(TRUE)
    long <- pmin(nchar(k), nchar(cur)) >= 8
    any(long & (grepl(k, cur, fixed = TRUE) | vapply(cur, function(c) grepl(c, k, fixed = TRUE), logical(1))))
  }, logical(1), USE.NAMES = FALSE)
  llm_titles[!covered]
}

#' Combine verdict with llm
#'
#' Folds the LLM's reading of a flagged page into the text-signal verdict (see
#' `STANDING_POOL_PATTERN` for the rules). Titles the scraper already returned
#' this run (current_titles; edjobs 0.16.0) don't count as found: only a title
#' the scraper missed promotes to "likely_broken".
#' @param verdict The text-signal verdict (`score_page_text_for_job_signal()`).
#' @param llm_titles Titles an LLM read off the page, or NULL when there was no reading.
#' @param history_titles The source's recent titles (`recent_source_titles()`).
#' @param current_titles Titles the scraper returned this update.
#' @return A list: `verdict` (possibly changed) and `note` (why, or NA).
#' @export
combine_verdict_with_llm <- function(verdict, llm_titles, history_titles = NULL, current_titles = NULL) {
  # No reading (no key, a failed or rejected call): nothing to fold in. Before 0.56.0 this was character(0), which
  # read as "the LLM found nothing" and downgraded an inconclusive page to genuinely empty, out of the report.
  if (is.null(llm_titles)) return(list(verdict = verdict, note = NA_character_))
  kept <- drop_standing_pool_titles(llm_titles, history_titles)
  pooled <- length(llm_titles) - length(kept)
  unscraped <- drop_titles_already_scraped(kept, current_titles)
  scraped <- length(kept) - length(unscraped)
  llm_titles <- unscraped
  n <- length(llm_titles)

  if (n > 0 && !identical(verdict, "confirmed_broken")) {
    shown <- paste(utils::head(llm_titles, 8L), collapse = "; ")
    return(list(
      verdict = "likely_broken",
      note = paste0("an LLM read ", n, " posting(s) off the live page",
                    if (scraped > 0) paste0(" that the scraper didn't return (", scraped, " more it did)"), ": ",
                    shown, if (n > 8L) ", ..." else "")
    ))
  }

  if (n == 0 && identical(verdict, "inconclusive")) {
    return(list(verdict = "looks_genuinely_empty",
                note = if (scraped > 0) paste0("an LLM read only what the scraper returned (", scraped,
                                               " title(s)) off the live page")
                       else if (pooled > 0) paste0("an LLM read only a standing substitute list (", pooled,
                                              " line(s)) off the live page, and this source never posts substitute jobs")
                       else "an LLM read no postings off the live page either"))
  }

  list(verdict = verdict, note = NA_character_)
}

#' `AUTOFIX_LABEL`
#' @export
AUTOFIX_LABEL <- "scraper-autofix"

#' `AUTOFIX_ELIGIBLE_VERDICTS`
#' @export
AUTOFIX_ELIGIBLE_VERDICTS <- "likely_broken"

# A parser error that says the page no longer looks like the board (a redesign or a moved page), not that the site
# failed: corroboration still renders the page and the source can get an auto-fix issue (edjobs 0.77.0).
PAGE_CHANGED_ERROR_PATTERN <- "has no jobs list"

#' `AUTOFIX_MARKER_RE`
#' @keywords internal
AUTOFIX_MARKER_RE <- "<!--\\s*autofix-source:\\s*(.+?)\\s*-->"

#' Autofix issue title
#' @param name Source name.
#' @return The auto-fix issue's title.
#' @export
autofix_issue_title <- function(name) paste0("Scraper auto-fix: ", name)

#' `AUTOFIX_ENGINES`
#'
#' Who works a new auto-fix issue, from the AUTOFIX_ENGINE repo variable:
#' "claude" (default) dispatches .github/workflows/claude-autofix.yml,
#' "copilot" assigns the issue to the Copilot coding agent via COPILOT_TOKEN,
#' "none" just files it. Both agents on one issue would race to open
#' competing PRs, so it's one or the other. A typo fails the step loudly
#' rather than quietly filing issues nobody works.
#' @keywords internal
AUTOFIX_ENGINES <- c("claude", "copilot", "none")

#' `AUTOFIX_CLAUDE_WORKFLOW`
#' @export
AUTOFIX_CLAUDE_WORKFLOW <- "claude-autofix.yml"

#' Autofix engine
#' @param value The `AUTOFIX_ENGINE` repository variable (may be empty).
#' @return One of `AUTOFIX_ENGINES`; "claude" when empty; an error for anything else.
#' @export
autofix_engine <- function(value) {
  v <- tolower(trimws(if (length(value) == 0 || is.na(value)) "" else value))
  if (!nzchar(v)) return("claude")
  if (!v %in% AUTOFIX_ENGINES) {
    stop("AUTOFIX_ENGINE must be one of ", paste(AUTOFIX_ENGINES, collapse = ", "), ", not '", value, "'")
  }
  v
}

#' `AUTOFIX_ESCALATION_MARKER`
#'
#' Claude as the fallback engine (2026-11-11). With AUTOFIX_ENGINE = "copilot",
#' an issue Copilot hasn't fixed by a later weekly run goes to the Claude
#' workflow once: still flagged, at least AUTOFIX_ESCALATION_MIN_DAYS old, not
#' already handed over (the marker in a comment), no open PR with changes
#' waiting for review, and no merged fix (merged but still flagged is a human
#' problem). A week's wait lets Copilot finish, and lets a board that was
#' briefly empty recover on its own, before a second agent is paid for.
#' `prs` is every PR whose body says "Fixes #<issue>": columns state
#' ("OPEN"/"CLOSED"/"MERGED") and changed_files. Returns the decision as a
#' word, "escalate" or the reason not to.
#' @export
AUTOFIX_ESCALATION_MARKER <- "<!-- autofix-escalated: claude -->"

#' `AUTOFIX_ESCALATION_MIN_DAYS`
#' @keywords internal
AUTOFIX_ESCALATION_MIN_DAYS <- 5

#' Autofix escalation decision
#' @param issue_created The issue's creation time.
#' @param today The update's date.
#' @param comment_bodies The issue's comment texts (to see whether it was already handed over).
#' @param prs Linked pull requests (`autofix_linked_prs()`).
#' @return One of "too_new", "already_escalated", "fix_merged", "pr_awaiting_review" or "escalate".
#' @export
autofix_escalation_decision <- function(issue_created, today, comment_bodies, prs) {
  age <- as.numeric(as.Date(today) - as.Date(substr(issue_created, 1, 10)))
  if (is.na(age) || age < AUTOFIX_ESCALATION_MIN_DAYS) return("too_new")
  if (any(grepl(AUTOFIX_ESCALATION_MARKER, comment_bodies, fixed = TRUE))) return("already_escalated")
  if (NROW(prs) > 0) {
    if (any(prs$state == "MERGED")) return("fix_merged")
    if (any(prs$state == "OPEN" & prs$changed_files > 0)) return("pr_awaiting_review")
  }
  "escalate"
}

#' Autofix linked prs
#'
#' PRs (from `gh pr list --json number,state,changedFiles,body`) that say
#' "Fixes/Closes/Resolves #<issue>", as autofix_escalation_decision() wants them.
#' @param prs Pull requests from `gh pr list --json number,state,changedFiles,body`.
#' @param issue_number The auto-fix issue's number.
#' @return Data frame of the PRs that say they fix the issue: `number`, `state`, `changed_files`.
#' @export
autofix_linked_prs <- function(prs, issue_number) {
  empty <- data.frame(number = integer(0), state = character(0), changed_files = integer(0))
  if (NROW(prs) == 0) return(empty)
  pat <- sprintf("(?i)\\b(fix(es|ed)?|close[sd]?|resolve[sd]?)\\s+#%s\\b", issue_number)
  hit <- grepl(pat, ifelse(is.na(prs$body), "", prs$body), perl = TRUE)
  if (!any(hit)) return(empty)
  data.frame(number = prs$number[hit], state = prs$state[hit], changed_files = prs$changedFiles[hit])
}

#' Parse autofix marker
#' @param body An issue body.
#' @return The source name in the issue's `autofix-source` marker, or NA.
#' @export
parse_autofix_marker <- function(body) {
  if (length(body) == 0 || is.na(body)) return(NA_character_)
  m <- regmatches(body, regexec(AUTOFIX_MARKER_RE, body, perl = TRUE))[[1]]
  if (length(m) < 2) NA_character_ else m[2]
}

#' `AUTOFIX_PAGE_TEXT_MAX_CHARS`
#' @keywords internal
AUTOFIX_PAGE_TEXT_MAX_CHARS <- 20000

#' `AUTOFIX_DIFF_MAX_LINES`
#' @keywords internal
AUTOFIX_DIFF_MAX_LINES <- 200

#' Scraper reads inner text
#'
#' Whether fetch_fn's parser consumes document.body.innerText -- the form the
#' drift check captured, so the capture can be the new fixture verbatim. A
#' function not in `scraper_lines` is read from edjobs itself when it is
#' one of the package's routines (`fetch_apptegy_postings`).
#' @param fetch_fn Name of the source's fetch function.
#' @param scraper_lines Lines of the state's scraper files.
#' @return TRUE when that function's parser reads `document.body.innerText`.
#' @export
scraper_reads_inner_text <- function(fetch_fn, scraper_lines) {
  if (is.na(fetch_fn)) return(FALSE)
  start <- grep(sprintf("^%s <- function", fetch_fn), scraper_lines)
  if (length(start) == 0) {
    # A routine edjobs hosts (fetch_apptegy_postings): read its own body.
    ns <- asNamespace("edjobs")
    if (!exists(fetch_fn, envir = ns, inherits = FALSE)) return(FALSE)
    return(any(grepl("document.body.innerText", deparse(get(fetch_fn, envir = ns)), fixed = TRUE)))
  }
  later <- grep("^[A-Za-z_.][A-Za-z0-9_.]* <- ", scraper_lines)
  end <- c(later[later > start[1]], length(scraper_lines) + 1)[1] - 1
  any(grepl("document.body.innerText", scraper_lines[start[1]:end], fixed = TRUE))
}

#' Text diff
#'
#' Unified diff of two texts after trimming lines and dropping blanks
#' (innerText and html_text2() disagree on blank lines, which is noise).
#' Uses the system `diff`; returns character(0) when identical or absent.
#' @param old_text The earlier text.
#' @param new_text The later text.
#' @param old_label Label for the earlier text in the diff header.
#' @param new_label Label for the later text.
#' @keywords internal
text_diff <- function(old_text, new_text, old_label = "old", new_label = "new") {
  norm <- function(x) { x <- trimws(unlist(strsplit(x, "\n", fixed = TRUE))); x[nzchar(x)] }
  if (!nzchar(Sys.which("diff"))) return(character(0))
  f_old <- tempfile(); f_new <- tempfile()
  on.exit(unlink(c(f_old, f_new)))
  writeLines(norm(old_text), f_old, useBytes = TRUE)
  writeLines(norm(new_text), f_new, useBytes = TRUE)
  out <- suppressWarnings(system2("diff", c("-u", "--label", shQuote(old_label), "--label", shQuote(new_label),
                                            shQuote(f_old), shQuote(f_new)), stdout = TRUE, stderr = FALSE))
  as.character(out)
}

#' Parse autofix expected titles
#'
#' The LLM-read titles build_autofix_issue_body() listed -- the live check's
#' (hint-quality) expectation for what the fixed scraper should now return.
#' @param body An auto-fix issue body.
#' @return Character vector of the LLM-read titles the issue lists; empty when it lists none.
#' @export
parse_autofix_expected_titles <- function(body) {
  lines <- strsplit(body, "\n", fixed = TRUE)[[1]]
  start <- grep("^An LLM read these postings", lines)
  # First heading after the list -- "### What CI saw" (whose diff and page
  # text can hold "- " lines) or "### Task".
  end <- grep("^### ", lines)
  end <- end[end > start[1]]
  if (length(start) == 0 || length(end) == 0) return(character(0))
  block <- lines[(start[1] + 1):(end[1] - 1)]
  sub("^- ", "", block[startsWith(block, "- ")])
}

#' `TITLE_ABBREVIATION_PATTERN`
#'
#' Abbreviations whose trailing period isn't the end of a sentence.
#' @keywords internal
TITLE_ABBREVIATION_PATTERN <- paste0(
  "(?i)\\b(Jr|Sr|Asst|Assist|Assoc|Coord|Dept|Ed|Sp|St|Supt|Admin|Tech|Spec|Mgr|Dir|Fed|Govt|",
  "Mr|Mrs|Ms|Dr|No|Vo|Ag|Phys|Res|Prof|Approx|Hrs|P\\.E|Ft)\\."
)

#' `TITLE_DOCUMENT_PATTERN`
#'
#' Titles that name a document or page, not a job (`lint_title_shape()`'s "document, not a job").
#' @keywords internal
# A page or file the scraper read as a posting: a notice, handbook, menu, minutes, a Title I parent letter, a
# heading ("Job Description", "Requirements:"), a no-openings line (test-kit plan item 2, 2026-11-21; MT's Ulm read
# a Title I parent notice for three weeks). "Policy", "I-9", "W-4", "registration" and a bare "menu" are left out:
# they name real jobs ("Rural Policy Reporter", "Human Resources & I-9 Specialist", "Registration Coordinator",
# "School Menu Coordinator"; replayed on every archived title in both states, 2026-11-22).
TITLE_DOCUMENT_PATTERN <- paste0(
  "(?i)\\b(notice|notification|handbook|(lunch|breakfast) menu|minutes|agenda|newsletter|calendar|checklist|",
  "targeted assistance|title i part|parent and family|annual parent|enrollment form|application form)\\b|",
  "^\\s*(job description\\s*$|requirements:|summary:|click here|no (open|current))")

#' Lint title shape
#' @param title Posting titles.
#' @param max_chars Longest a title may be before it is flagged as page text.
#' @return Character vector: the reasons each title doesn't look like a job title, joined by "; ", or NA for a normal title.
#' @export
lint_title_shape <- function(title, max_chars = 200) {
  t <- as.character(title)
  t[is.na(t)] <- ""
  t <- trimws(t)
  no_abbrev <- gsub(TITLE_ABBREVIATION_PATTERN, "", t, perl = TRUE)
  level_words <- "(?i)\\b(high school|middle school|junior high|jr\\.? high|elementary|hs|ms|head|assistant|asst\\.?|varsity|junior varsity|jv)\\b"
  rules <- list(
    "blank title" = !nzchar(t),
    "no job named" = grepl("^(other|none|n/?a|tbd|tba|positions?|jobs?|vacanc(y|ies)|openings?|see (job )?description|untitled)$",
                           t, ignore.case = TRUE),
    "level and rank only, no role" = nzchar(t) &
      grepl("(?i)\\b(head|assistant|asst)\\b", t, perl = TRUE) &
      !grepl("[A-Za-z0-9]", gsub(level_words, "", t, perl = TRUE)),
    "schedule or detail sentence" = grepl("\\.\\s*$", no_abbrev) &
      (grepl("[A-Za-z]\\.\\s+[A-Za-z]", no_abbrev) |
         grepl("\\b(must|required|requires|hiring|open until|hours?|hrs|per (day|hour|week)|full[- ]time|part[- ]time|year[- ]round|apply|mon|fri)\\b",
               no_abbrev, ignore.case = TRUE)),
    "field label" = grepl("^(summary|description|job description|job summary|position summary|position|job title|title|location|department|salary|pay|wage|posted|closing date|status|requirements|qualifications)\\s*:",
                          t, ignore.case = TRUE),
    "markup left in" = grepl("StartFragment|EndFragment|&[a-z]+;|&#[0-9]+;|<[a-z/][^>]*>|\u200b", t, ignore.case = TRUE, perl = TRUE),
    "file name" = grepl("[A-Za-z]{2,}_[A-Za-z]{2,}|\\s-\\sCopy$", t),
    "document, not a job" = grepl(TITLE_DOCUMENT_PATTERN, t, perl = TRUE),
    "too long" = nchar(t) > max_chars
  )
  reasons <- do.call(cbind, lapply(names(rules), function(r) ifelse(rules[[r]], r, NA_character_)))
  if (length(t) == 0) return(character(0))
  out <- apply(matrix(reasons, nrow = length(t)), 1, function(r) paste(r[!is.na(r)], collapse = "; "))
  out[!nzchar(out)] <- NA_character_
  out
}

#' Title pay unrecorded
#'
#' Titles that state pay ("Secretary - $14 per hour", "Substitute Teachers
#' $150/day") on postings whose Posted Pay is blank: no scraper reads pay from
#' the title, so the posting's own pay isn't shown. Uses extract_posted_pay()
#' (edjobs), which ignores amounts that aren't pay ("$10,000
#' Hiring Incentive").
#' @param title Posting titles.
#' @param pay_min Each posting's `Pay_Min`.
#' @return Logical vector: TRUE where the title states pay but the posting's posted pay is blank.
#' @export
title_pay_unrecorded <- function(title, pay_min) {
  t <- as.character(title)
  has_dollar <- !is.na(t) & grepl("\\$\\s*[0-9]", t)
  out <- rep(FALSE, length(t))
  if (!any(has_dollar & is.na(pay_min))) return(out)
  idx <- which(has_dollar & is.na(pay_min))
  out[idx] <- !is.na(extract_posted_pay(t[idx])$Pay_Min)
  out
}

#' Build title lint report markdown
#'
#' hits: data.frame(source, type, title, reason). At most max_per_source
#' titles are listed per source.
#' @param hits Data frame of flagged titles: `source`, `type`, `title`, `reason`.
#' @param date Date in the section heading.
#' @param max_per_source Most titles listed per source.
#' @return Character vector of markdown lines; empty when `hits` has no rows.
#' @export
build_title_lint_report_markdown <- function(hits, date = Sys.Date(), max_per_source = 5) {
  if (nrow(hits) == 0) return(character(0))
  key <- paste(hits$type, hits$source, sep = "\r")
  lines <- unlist(lapply(unique(key), function(k) {
    h <- hits[key == k, , drop = FALSE]
    n_postings <- nrow(h)
    h <- h[!duplicated(h$title), , drop = FALSE]
    shown <- utils::head(h, max_per_source)
    c(sprintf("- **%s** (%s), %d posting(s):", h$source[1], h$type[1], n_postings),
      sprintf("  - \"%s\" -- %s", substr(gsub("[\r\n]+", " ", shown$title), 1, 120), shown$reason),
      if (nrow(h) > max_per_source) sprintf("  - ...and %d more", nrow(h) - max_per_source))
  }))
  c(
    paste0("### Titles that don't look like job titles (", date, ")"),
    "",
    paste("This week's postings whose title looks like something other than a job title: page text, a document or notice, a",
          "summary, a heading, or pay the Posted Pay column doesn't carry. Usually the scraper is reading",
          "the wrong element. These titles are classified as they are, so they can land in the wrong bucket."),
    "",
    lines,
    ""
  )
}

#' Other share counts
#'
#' One row per source: postings (n) and how many the classifier puts in Other
#' (other).
#' @param names Each posting's source name.
#' @param is_other Logical, one per posting: classified as Other?
#' @return Data frame with one row per source: `name`, `n`, `other`.
#' @export
other_share_counts <- function(names, is_other) {
  out <- pay_coverage_counts(names, is_other)
  names(out)[names(out) == "with_pay"] <- "other"
  out
}

#' Flag other share jump
#'
#' current: other_share_counts() for this run. history: a list of the same,
#' one per recent archived week (the caller picks the window and reads each
#' week's last run, `last_run_each_week()`). A source is
#' flagged when it has at least min_weeks weeks with min_postings or more
#' postings, and this run has min_postings or more postings, at least
#' min_other of them in Other, and an Other share at least `jump` above its
#' average and at least `ratio` times it. Replayed over every archived week
#' (8-week window, 2026-11-05) these defaults flag 2 MT and 2 WY source-weeks,
#' all real scraper problems (Florence-Carlton schedule lines, Albany section
#' headings); stricter settings flag none of them.
#' @param current `other_share_counts()` for this update.
#' @param history List of the same, one per recent archived week.
#' @param min_weeks Weeks of history a source needs.
#' @param min_postings Postings a source needs this update.
#' @param min_other Other postings a source needs this update.
#' @param jump Smallest rise in the share of Other (a proportion) that is flagged.
#' @param ratio Smallest ratio of this update's share to the usual share that is flagged.
#' @return Data frame of flagged sources: `name`, `mean_share`, `n_weeks`, `n`, `other`.
#' @export
flag_other_share_jump <- function(current, history, min_weeks = 2, min_postings = 3, min_other = 2,
                                  jump = 0.15, ratio = 1.5) {
  empty <- data.frame(name = character(0), mean_share = numeric(0), n_weeks = integer(0),
                      n = integer(0), other = integer(0), stringsAsFactors = FALSE)
  weeks <- do.call(rbind, history)
  if (is.null(weeks) || nrow(weeks) == 0 || nrow(current) == 0) return(empty)
  weeks <- weeks[weeks$n >= min_postings, , drop = FALSE]
  if (nrow(weeks) == 0) return(empty)
  weeks$share <- weeks$other / weeks$n
  baseline <- data.frame(name = sort(unique(weeks$name)), stringsAsFactors = FALSE)
  baseline$n_weeks <- as.integer(table(weeks$name)[baseline$name])
  baseline$mean_share <- as.numeric(tapply(weeks$share, weeks$name, mean)[baseline$name])
  merged <- merge(baseline, current, by = "name")
  share <- merged$other / merged$n
  flagged <- merged[merged$n_weeks >= min_weeks & merged$n >= min_postings & merged$other >= min_other &
                      share >= merged$mean_share + jump & share >= ratio * merged$mean_share, , drop = FALSE]
  if (nrow(flagged) == 0) return(empty)
  flagged[order(-(flagged$other / flagged$n)), c("name", "mean_share", "n_weeks", "n", "other")]
}

#' Build other share report markdown
#'
#' flagged: flag_other_share_jump() rows plus type and examples (a few of the
#' source's Other titles this run).
#' @param flagged `flag_other_share_jump()` rows plus `type` and `examples`.
#' @param date Date in the section heading.
#' @return Character vector of markdown lines; empty when nothing is flagged.
#' @export
build_other_share_report_markdown <- function(flagged, date = Sys.Date()) {
  if (nrow(flagged) == 0) return(character(0))
  c(
    paste0("### More postings than usual land in Other (", date, ")"),
    "",
    paste("These sources' share of postings the classifier can't place jumped against their own recent",
          "weeks. Usually the scraper started picking up page text instead of titles; otherwise the",
          "classifier needs a rule for a new kind of title."),
    "",
    sprintf("- **%s** (%s): usually %.0f%% Other, now %d of %d -- e.g. %s",
            flagged$name, flagged$type, 100 * flagged$mean_share, flagged$other, flagged$n, flagged$examples),
    ""
  )
}

#' K12 keyword conflict rules
#'
#' Keyword conflicts (classification safeguards item 9)
#' A title carrying a word that names one bucket while the classifier put it
#' in another: the hand audit of 2026-11-01, as rules. Each rule is a signal
#' (regex, case-insensitive), the buckets that are fine for it, and an
#' optional `unless` regex for titles where the word is legitimately
#' secondary (a nutrition-services secretary, a "Secretary/Para" dual role).
#' Non-blocking: listed in the drift issue so a person decides whether the
#' classifier needs a rule. Tuned 2026-11-08 against every archived title
#' since 2025-10-01 in both states, where only real misroutes remained.
#' @export
k12_keyword_conflict_rules <- list(
  list(id = "coach aide outside Athletics",
       signal = "\\bAides?\\b.*(Football|Basketball|Volleyball|Wrestling|Soccer|\\bSwim|\\bGolf\\b|\\bTrack\\b|Cross Country|Baseball|Softball|Tennis)|(Football|Basketball|Volleyball|Wrestling|Soccer|\\bSwim|\\bGolf\\b|\\bTrack\\b|Cross Country|Baseball|Softball|Tennis).*\\bAides?\\b",
       ok = c("Athletics", "Substitute", "Activities/Extracurricular")),
  list(id = "food-service word outside Food Services",
       signal = "\\b(Kitchen|Cooks?|Nutrition|Cafeteria|Food Services?|Dishwasher)\\b",
       ok = c("Food Services", "Substitute"),
       unless = "Teacher|Instructor|Culinary|Director|Supervisor|Manager|Coordinator|Secretary|Bookkeeper|Clerk|Administrative Assistant|Driver|Warehouse|Transport|Custodian|Custodial|/"),
  list(id = "bus aide or monitor outside Transportation",
       signal = "\\bBus\\b.*\\b(Aides?|Monitors?|Para\\w*)\\b|\\b(Aides?|Monitors?)\\b.*\\bBus\\b",
       ok = c("Transportation", "Substitute"), unless = "/|\\bor\\b|&|\\band\\b"),
  list(id = "bus driver outside Transportation", signal = "\\bBus Drivers?\\b",
       ok = c("Transportation", "Substitute"), unless = "/|\\bor\\b|&|\\band\\b|Driver'?s?\\s*Ed"),
  list(id = "custodian outside Custodial/Maintenance", signal = "Custodian|Custodial|Janitor",
       ok = c("Custodial/Maintenance", "Substitute"), unless = "/|\\bor\\b|&|\\band\\b|Secretary|Supervisor|Director|Manager"),
  list(id = "teacher title in Paraprofessional", signal = "\\bTeacher\\b",
       ok = setdiff(c("Substitute", "Paraprofessional", "Activities/Extracurricular", "Transportation", "Food Services",
                      "Athletics", "Support Services", "Staff", "Custodial/Maintenance", "Administration",
                      "Part-Time Teacher", "Teacher", "Child Care", "Other"), "Paraprofessional"),
       unless = "Assistant|Aides?\\b|Associate|Para|Helper"),
  list(id = "principal or superintendent outside Administration", signal = "\\b(Principal|Superintendent)\\b",
       ok = c("Administration", "Substitute"), unless = "Secretary|Assistant to|Clerk|Administrative Assistant|Office|/"),
  list(id = "secretary or clerk outside Staff", signal = "\\b(Secretary|Clerk)\\b",
       ok = c("Staff", "Substitute"), unless = "/")
)

#' He keyword conflict rules
#' @export
he_keyword_conflict_rules <- list(
  list(id = "custodian outside Maintenance & Service", signal = "Custodian|Custodial|Janitor",
       ok = c("Maintenance & Service", "Student Positions", "Temporary Position"),
       unless = "Supervisor|Director|Manager|Dish|Cook|Kitchen"),
  list(id = "postdoc outside Research & Science", signal = "Post-?doc", ok = "Research & Science"),
  list(id = "adjunct outside Adjunct/Part-Time Faculty", signal = "\\bAdjunct\\b", ok = "Adjunct/Part-Time Faculty")
)

#' Find keyword conflicts
#'
#' The first rule each title trips, or NA.
#' @param title Posting titles.
#' @param bucket Each title's bucket.
#' @param rules List of rules, each with `id`, `signal` (regex), `ok` (buckets that are fine) and optional `unless` (regex).
#' @return Character vector: the id of the first rule each title trips, or NA.
#' @export
find_keyword_conflicts <- function(title, bucket, rules) {
  title <- as.character(title)
  out <- rep(NA_character_, length(title))
  for (r in rules) {
    hit <- grepl(r$signal, title, ignore.case = TRUE, perl = TRUE) & !(bucket %in% r$ok)
    if (!is.null(r$unless)) hit <- hit & !grepl(r$unless, title, ignore.case = TRUE, perl = TRUE)
    out[hit & is.na(out)] <- r$id
  }
  out
}

#' Build keyword conflict report markdown
#'
#' hits: data.frame(source, type, title, bucket, rule).
#' @param hits Data frame: `source`, `type`, `title`, `bucket`, `rule`.
#' @param date Date in the section heading.
#' @param max_rows Most titles listed.
#' @return Character vector of markdown lines; empty when `hits` has no rows.
#' @export
build_keyword_conflict_report_markdown <- function(hits, date = Sys.Date(), max_rows = 25) {
  if (nrow(hits) == 0) return(character(0))
  h <- hits[!duplicated(paste(hits$type, hits$title)), , drop = FALSE]
  shown <- utils::head(h, max_rows)
  c(
    paste0("### Titles whose words point to a different bucket (", date, ")"),
    "",
    paste("This week's postings whose title names one kind of job while the classifier put it in another",
          "(a custodian outside Custodial, a bus aide outside Transportation). Either the classifier needs",
          "a rule, or the title is a real exception; add it to the golden set either way."),
    "",
    sprintf("- \"%s\" (%s, %s): %s -- %s", substr(gsub("[\r\n]+", " ", shown$title), 1, 120), shown$source,
            shown$type, shown$bucket, shown$rule),
    if (nrow(h) > max_rows) sprintf("- ...and %d more", nrow(h) - max_rows),
    ""
  )
}

# ---------------------------------------------------------------------------
# Drift checks that differed between MT and WY until phase 4 (2026-11-11):
# the statewide-feed labels come from state_config(feed = ), and flag_drift()'s
# floor is an argument.
# ---------------------------------------------------------------------------

# One field of the session's statewide feed (state_config(feed = )).
state_feed <- function(field, default = NULL) {
  v <- current_state_config()$feed[[field]]
  if (is.null(v)) default else v
}

#' Weekly posting counts per source, from archive snapshots
#'
#' `archive_snapshots`: a named list (run date -> data frame), one per archived run (a plain argument,
#' not a directory scan, so it is testable on in-memory frames). Returns one row per source: `name`,
#' `mean_count`, `n_weeks`. Only each ISO week's last run counts (`last_run_each_week()`, 2026-11-17), so with
#' two runs a week `n_weeks` is still weeks and `mean_count` a weekly average.
#'
#' Zero weeks (Mike, 2026-11-13): a week a source had no rows counts as 0,
#' from the first snapshot it appears in on, so a district that posts only
#' some weeks averages over its empty weeks too and an empty week isn't judged
#' as a collapse. Two kinds of zero week are left out instead:
#' - weeks `failed` names for that source (its scrape errored or wasn't
#'   logged: `failed_source_weeks()` of the coverage calendar), which say
#'   nothing about how many postings it has;
#' - the zero weeks after its last week with rows (the stretch it is in now),
#'   so a silent outage never lowers its own baseline and keeps being flagged.
#' `n_weeks` is the weeks that count.
#' @param archive_snapshots Named list of run date -> data frame.
#' @param name_col The column naming the source.
#' @param valid_from Only snapshots from this date on count (the first run of
#'   the pipeline as it now is); defaults to the session's
#'   `state_config(drift_baseline_from = )`, else every snapshot.
#' @param failed Source-weeks to leave out: a data frame with `name` and
#'   `date` ("YYYY-MM-DD"), or NULL.
#' @return Data frame with one row per source: `name`, `mean_count`, `n_weeks`.
#' @export
build_historical_counts <- function(archive_snapshots, name_col,
                                    valid_from = current_state_config()$drift_baseline_from, failed = NULL) {
  if (is.null(valid_from)) valid_from <- as.Date("1900-01-01")
  # archive_snapshots: named list of data.frames, names are "YYYY-MM-DD"
  # dates, each data.frame has a `name_col` column of source names (one row
  # per posting, same shape as combinedclean.csv/hedata.xlsx).
  valid_dates <- names(archive_snapshots)[as.Date(names(archive_snapshots)) >= as.Date(valid_from)]
  # One run a week (its last), so n_weeks and mean_count stay per week with two runs a week.
  valid_dates <- last_run_each_week(valid_dates)

  if (length(valid_dates) == 0) {
    return(data.frame(name = character(0), n_weeks = integer(0), mean_count = numeric(0)))
  }

  counts_by_week <- lapply(valid_dates, function(d) {
    x <- as.data.frame(table(archive_snapshots[[d]][[name_col]]), stringsAsFactors = FALSE)
    if (nrow(x) > 0) x$week <- match(d, valid_dates)
    x
  })
  all_counts <- do.call(rbind, counts_by_week[vapply(counts_by_week, nrow, integer(1)) > 0])
  if (is.null(all_counts) || nrow(all_counts) == 0) {
    return(data.frame(name = character(0), n_weeks = integer(0), mean_count = numeric(0)))
  }
  names(all_counts)[1:2] <- c("name", "count")
  all_counts$count <- as.numeric(all_counts$count)
  bad <- if (is.null(failed) || nrow(failed) == 0) character(0) else
    paste(failed$name, match(as.character(failed$date), valid_dates), sep = "\u001f")
  out <- lapply(split(all_counts, all_counts$name), function(x) {
    weeks <- seq(min(x$week), max(x$week))            # first appearance .. last week with rows
    weeks <- weeks[!paste(x$name[1], weeks, sep = "\u001f") %in% bad]
    data.frame(name = x$name[1], n_weeks = length(weeks),
               mean_count = sum(x$count[x$week %in% weeks]) / max(length(weeks), 1), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out[out$n_weeks > 0, , drop = FALSE]
}

#' Source-weeks whose scrape failed, from the coverage calendar
#'
#' For `build_historical_counts(failed = )`: the weeks a source's scrape
#' errored or wasn't logged, which say nothing about how many postings it has.
#' @param calendar coverage_calendar.csv rows (Run_Date, Entity, Status), or NULL.
#' @return `name`, `date`.
#' @export
failed_source_weeks <- function(calendar) {
  if (is.null(calendar) || nrow(calendar) == 0) return(data.frame(name = character(0), date = character(0)))
  x <- calendar[calendar$Status %in% c("error", "not_logged"), , drop = FALSE]
  unique(data.frame(name = as.character(x$Entity), date = as.character(x$Run_Date), stringsAsFactors = FALSE))
}

#' Sources whose count collapsed against their own history
#'
#' `baseline`: `build_historical_counts()`. A source needs `min_weeks` weeks of history and an average
#' above 0 and at least `min_mean_count` before it can be flagged: a district averaging 1-2 postings that
#' now has 0 is ordinary churn, not the silent-parser-failure signature this check exists to catch. Flags a
#' source when this week's count is at most `drop_threshold` times its average. WY uses the default
#' (3); MT passes 0 (any average above 0) until it decides.
#' @param current_counts This run's counts: `name`, `count`.
#' @param baseline `build_historical_counts()` output.
#' @param min_weeks Weeks of history needed.
#' @param min_mean_count Smallest historical average that can be flagged.
#' @param drop_threshold Flag at or below this share of the average.
#' @return Data frame of flagged sources: `name`, `mean_count`, `n_weeks`, `count`.
#' @export
flag_drift <- function(current_counts, baseline, min_weeks = 2, min_mean_count = 3,
                       drop_threshold = 0.2) {
  merged <- merge(baseline, current_counts, by = "name", all.x = TRUE)
  merged$count[is.na(merged$count)] <- 0

  eligible <- merged[merged$n_weeks >= min_weeks & merged$mean_count > 0 & merged$mean_count >= min_mean_count, ]
  flagged <- eligible[eligible$count <= eligible$mean_count * drop_threshold, ]
  flagged[order(-flagged$mean_count), c("name", "mean_count", "n_weeks", "count")]
}

#' The statewide feed's part in this run, for the drift report
#'
#' How many vacancies the statewide feed listed, how many it supplied at districts we scrape directly
#' (openings their own board doesn't list), and the discrepancy report's unmatched rows. The feed's labels
#' and the discrepancy file default to the session's `state_config(feed = )`. Returns a list:
#' total_feed_vacancies, feed_name, fallback_districts, total_fallback_vacancies, discrepancies, markdown.
#' @param combined_df This run's combined K-12 rows.
#' @param registry The K-12 registry.
#' @param discrepancy_report The discrepancy report, or NULL to read `discrepancy_path`.
#' @param scrape_log scrape_log.csv rows.
#' @param feed_label The feed's Posting_Source label.
#' @param feed_short_name The feed's short name, e.g. "OPI".
#' @param discrepancy_path The discrepancy report file.
#' @return A list with the feed's totals, the districts it filled in for, the unmatched discrepancies and `markdown` (the report section).
#' @export
summarize_central_safety_net <- function(
  combined_df = NULL,
  registry = NULL,
  discrepancy_report = NULL,
  scrape_log = NULL,
  feed_label = state_feed("label", "statewide feed"),
  feed_short_name = state_feed("short_name", "statewide feed"),
  discrepancy_path = state_feed("discrepancy_file")
) {
  # 1. Total vacancies on the statewide feed
  feed_total <- 0L
  if (!is.null(scrape_log) && nrow(scrape_log) > 0 && "source" %in% names(scrape_log)) {
    # The feed's own log row, by its exact label: matching the short name also caught "OPI per-district General
    # Fund expenditures" and the WSBA salary tables, so the reported total was another table's row count
    # (2026-11-17 review). The latest attempt by timestamp, when the log has one.
    feed_log <- scrape_log[!is.na(scrape_log$source) & scrape_log$source == feed_label, , drop = FALSE]
    if ("timestamp" %in% names(feed_log)) feed_log <- feed_log[order(feed_log$timestamp), , drop = FALSE]
    if (nrow(feed_log) > 0 && "n_rows" %in% names(feed_log)) {
      latest_rows <- feed_log$n_rows[nrow(feed_log)]
      if (!is.na(latest_rows) && is.numeric(latest_rows)) {
        feed_total <- as.integer(latest_rows)
      }
    }
  }

  if (feed_total == 0L && !is.null(combined_df) && nrow(combined_df) > 0) {
    if ("Posting_Source" %in% names(combined_df)) {
      feed_total <- sum(!is.na(combined_df$Posting_Source) & combined_df$Posting_Source == feed_label)
    } else {
      is_feed <- (!is.na(combined_df$url) & grepl(feed_short_name, combined_df$url, ignore.case = TRUE)) |
                 (!is.na(combined_df$posting_id) & grepl(feed_short_name, combined_df$posting_id, ignore.case = TRUE))
      feed_total <- sum(is_feed)
    }
  }

  # 2. Registered districts receiving fallback postings
  registered_districts <- if (!is.null(registry) && "District" %in% names(registry)) {
    unique(registry$District[!is.na(registry$District) & nzchar(registry$District)])
  } else {
    character(0)
  }

  fallback_districts <- list()
  if (!is.null(combined_df) && nrow(combined_df) > 0 && length(registered_districts) > 0) {
    is_feed_row <- if ("Posting_Source" %in% names(combined_df)) {
      !is.na(combined_df$Posting_Source) & combined_df$Posting_Source == feed_label
    } else {
      (!is.na(combined_df$url) & grepl(feed_short_name, combined_df$url, ignore.case = TRUE)) |
      (!is.na(combined_df$posting_id) & grepl(feed_short_name, combined_df$posting_id, ignore.case = TRUE))
    }
    feed_reg_rows <- combined_df[is_feed_row & combined_df$District %in% registered_districts, , drop = FALSE]
    if (nrow(feed_reg_rows) > 0) {
      tbl <- table(feed_reg_rows$District)
      fallback_districts <- as.list(as.integer(tbl))
      names(fallback_districts) <- names(tbl)
    }
  }

  # 3. Discrepancy report
  if (is.null(discrepancy_report) && !is.null(discrepancy_path) && file.exists(discrepancy_path)) {
    discrepancy_report <- tryCatch(
      utils::read.csv(discrepancy_path, stringsAsFactors = FALSE),
      error = function(e) NULL
    )
  }

  disc_unmatched <- if (!is.null(discrepancy_report) && nrow(discrepancy_report) > 0 && "Discrepancy_Type" %in% names(discrepancy_report)) {
    discrepancy_report[!grepl("ghost", discrepancy_report$Discrepancy_Type, ignore.case = TRUE), , drop = FALSE]
  } else {
    data.frame()
  }

  # If fallback_districts is empty but discrepancy_report had matching fallback districts
  if (length(fallback_districts) == 0 && nrow(disc_unmatched) > 0 && "District" %in% names(disc_unmatched)) {
    reg_disc <- disc_unmatched[disc_unmatched$District %in% registered_districts, , drop = FALSE]
    if (nrow(reg_disc) > 0) {
      tbl <- table(reg_disc$District)
      fallback_districts <- as.list(as.integer(tbl))
      names(fallback_districts) <- names(tbl)
    }
  }

  total_fallback_vacancies <- sum(unlist(fallback_districts), 0L)

  # 4. Generate Markdown
  md <- c(
    sprintf("### %s postings at districts we scrape directly", feed_short_name),
    "",
    paste("Openings the statewide feed lists for a district we scrape directly, counted because the district's own",
          "board doesn't list them: the district posts some jobs only on the feed, or our scrape misses them.",
          "A district with many is worth a look."),
    "",
    sprintf("- **Statewide Feed (%s)**: %d active vacancies captured.", feed_short_name, feed_total)
  )

  if (length(fallback_districts) == 0) {
    md <- c(md, sprintf("- **Counted from %s at directly scraped districts**: none (every %s opening at those districts is also on the district's own board).", feed_short_name, feed_short_name))
  } else {
    md <- c(
      md,
      sprintf("- **Counted from %s at directly scraped districts**: %d posting(s) at %d district(s), not on the district's own board:",
              feed_short_name, total_fallback_vacancies, length(fallback_districts))
    )
    for (d_name in names(fallback_districts)) {
      md <- c(md, sprintf("  - **%s**: %d", d_name, fallback_districts[[d_name]]))
    }
  }

  if (nrow(disc_unmatched) == 0) {
    md <- c(md, "- **Central Feed Discrepancies**: 0 unmatched vacancies detected for active direct scrapers.")
  } else {
    md <- c(
      md,
      sprintf("- **Central Feed Discrepancies**: %d unmatched vacancy/vacancies detected on central feed for direct-scraped districts (investigate potential ATS drift):", nrow(disc_unmatched))
    )
    shown_n <- min(nrow(disc_unmatched), 5L)
    for (i in seq_len(shown_n)) {
      r <- disc_unmatched[i, ]
      dp <- if ("Date_Posted" %in% names(r) && !is.na(r$Date_Posted) && nzchar(r$Date_Posted)) sprintf(" (posted %s)", r$Date_Posted) else ""
      t_title <- if ("Title" %in% names(r)) r$Title else ""
      d_dist <- if ("District" %in% names(r)) r$District else ""
      md <- c(md, sprintf("  - **%s**: \"%s\"%s", d_dist, t_title, dp))
    }
    if (nrow(disc_unmatched) > shown_n) {
      md <- c(md, sprintf("  - ... and %d more discrepancies", nrow(disc_unmatched) - shown_n))
    }
  }
  md <- c(md, "")

  list(
    total_feed_vacancies = feed_total,
    feed_name = feed_label,
    fallback_districts = fallback_districts,
    total_fallback_vacancies = total_fallback_vacancies,
    discrepancies = disc_unmatched,
    markdown = md
  )
}

#' The drift issue's markdown
#'
#' Flagged sources grouped by verdict, each with what the statewide feed says about it, then the feed
#' summary. `intro_explanation` replaces the default explanation (a state can add its own history).
#' @param actionable Flagged sources with their verdicts.
#' @param safety_net_summary `summarize_central_safety_net()` output.
#' @param date Report date.
#' @param feed_short_name The feed's short name.
#' @param intro_explanation Text to use instead of the default explanation.
#' @param judged_empty Flagged sources whose live page looked genuinely empty (verdict `looks_genuinely_empty`),
#'   listed last so a source that drops to zero is still named in the issue (University of Providence was judged
#'   empty from 2026-11-10 and appeared in no drift comment). NULL or no rows: no section.
#' @return Character vector of markdown lines for the drift issue.
#' @export
build_drift_report_markdown <- function(
  actionable,
  safety_net_summary = NULL,
  date = Sys.Date(),
  feed_short_name = state_feed("short_name", "statewide feed"),
  intro_explanation = NULL,
  judged_empty = NULL
) {
  if (is.null(feed_short_name) || !nzchar(feed_short_name)) feed_short_name <- "statewide feed"
  n_empty <- if (is.null(judged_empty)) 0L else nrow(judged_empty)
  if (nrow(actionable) == 0 && n_empty == 0) return(character(0))

  default_intro <- if (nrow(actionable) == 0) {
    "Each flagged source's live page looked genuinely empty, so nothing needs a fix; they are listed so a source that drops to zero is still named."
  } else if (is.null(intro_explanation)) {
    "A source is flagged when it has at least 2 weeks of history averaging real postings, and this week's count dropped to 20% or less of that average. These entries are corroborated against the actual live page but still need a human look."
  } else {
    intro_explanation
  }

  lines <- c(
    paste0("Automated drift check flagged ", nrow(actionable) + n_empty, " source(s) as of ", date, ".",
           if (n_empty > 0) sprintf(" %d of them looked genuinely empty on the live page (listed last).", n_empty) else ""),
    "",
    default_intro,
    ""
  )

  for (verdict_group in c("confirmed_broken", "likely_broken", "inconclusive", "no_url_available")) {
    subset_rows <- actionable[actionable$verdict == verdict_group, ]
    if (nrow(subset_rows) == 0) next

    label <- switch(verdict_group,
      confirmed_broken = "### Confirmed broken -- the scraper itself errored this run (not just a low count)",
      likely_broken = "### Likely broken -- live page has real job-posting content, scraper reported little/none",
      inconclusive = "### Inconclusive -- drift detected, live page didn't clearly confirm either way",
      no_url_available = "### No URL on file -- couldn't corroborate automatically"
    )
    lines <- c(lines, label, "")
    for (i in seq_len(nrow(subset_rows))) {
      r <- subset_rows[i, ]
      url_part <- if (is.na(r$url)) "" else sprintf(" -- %s", r$url)
      error_part <- if (verdict_group == "confirmed_broken" && !is.na(r$error_message) && nzchar(r$error_message)) sprintf(" (%s)", r$error_message) else ""
      lines <- c(lines, sprintf("- **%s** (%s): averaged %.1f/week, now %d%s%s", r$name, r$type, r$mean_count, r$count, url_part, error_part))
      if ("llm_note" %in% names(r) && !is.na(r$llm_note) && nzchar(r$llm_note)) lines <- c(lines, sprintf("  - %s", r$llm_note))

      if (r$type == "K-12" && !is.null(safety_net_summary)) {
        sn_count <- if ("safety_net_vacancies" %in% names(r) && !is.na(r$safety_net_vacancies)) {
          as.integer(r$safety_net_vacancies)
        } else if (!is.null(safety_net_summary$fallback_districts[[r$name]])) {
          as.integer(safety_net_summary$fallback_districts[[r$name]])
        } else {
          0L
        }

        if (sn_count > 0) {
          lines <- c(lines, sprintf("  - **On %s**: %d posting%s for this district that its own board doesn't list (counted from %s)",
                                    feed_short_name, sn_count, if (sn_count == 1) "" else "s", feed_short_name))
        } else {
          lines <- c(lines, sprintf("  - **On %s**: nothing for this district beyond what its own board lists", feed_short_name))
        }
      }
    }
    lines <- c(lines, "")
  }

  if (n_empty > 0) {
    lines <- c(lines, "### Judged genuinely empty -- the live page shows no postings; no action unless you know it has some", "")
    for (i in seq_len(n_empty)) {
      r <- judged_empty[i, ]
      url_part <- if (is.na(r$url)) "" else sprintf(" -- %s", r$url)
      lines <- c(lines, sprintf("- **%s** (%s): averaged %.1f/week, now %d%s", r$name, r$type, r$mean_count, r$count, url_part))
      if ("llm_note" %in% names(r) && !is.na(r$llm_note) && nzchar(r$llm_note)) lines <- c(lines, sprintf("  - %s", r$llm_note))
    }
    lines <- c(lines, "")
  }

  if (!is.null(safety_net_summary) && !is.null(safety_net_summary$markdown)) {
    lines <- c(lines, safety_net_summary$markdown)
  }

  lines
}

#' Titles from a scraper's result
#'
#' Scrapers don't agree on case: some return `title`, most `Title`.
#' @param result A scraper's data frame.
#' @return Character vector of the result's titles (from `Title` or `title`); empty when it has neither.
#' @export
scraper_titles <- function(result) {
  col <- intersect(c("Title", "title"), names(result))
  if (length(col) == 0) character(0) else as.character(result[[col[1]]])
}

#' Live check of an auto-fix PR's scraper
#'
#' `result`: the scraper's data frame, or a condition if it errored. Fails only on the unambiguous cases
#' (an error, or zero rows: the symptom the issue was filed for). Fewer rows than the LLM read, or titles it
#' didn't match, are reported for the reviewer but don't fail: the LLM list is a hint.
#' @param source_name The source.
#' @param result The scraper's result or error.
#' @param expected_titles Titles the drift check's LLM read off the page.
#' @return list(pass, markdown).
#' @export
summarize_live_check <- function(source_name, result, expected_titles = character(0)) {
  header <- sprintf("### Live scraper check: %s", source_name)
  if (inherits(result, "condition")) {
    return(list(pass = FALSE, markdown = c(header, "", sprintf(":x: The scraper **errored** against the live site: `%s`", conditionMessage(result)))))
  }
  titles <- scraper_titles(result)
  if (length(titles) == 0) {
    return(list(pass = FALSE, markdown = c(header, "", ":x: The scraper still returns **0 postings** from the live site.")))
  }

  norm <- function(x) tolower(trimws(x))
  matched <- vapply(expected_titles, function(t) any(grepl(norm(t), norm(titles), fixed = TRUE) |
                                                     vapply(norm(titles), grepl, logical(1), x = norm(t), fixed = TRUE)),
                    logical(1))
  out <- c(header, "",
           sprintf(":white_check_mark: The scraper returned **%d posting(s)** from the live site:", length(titles)),
           "", paste0("- ", utils::head(titles, 25)),
           if (length(titles) > 25) sprintf("- ... and %d more", length(titles) - 25), "")
  if (length(expected_titles) > 0) {
    out <- c(out, sprintf("Matched %d of %d title(s) the drift check's LLM read off the page.", sum(matched), length(expected_titles)))
    if (any(!matched)) out <- c(out, "", "Not matched (check by hand -- the LLM list is a hint, not ground truth):", "",
                                paste0("- ", expected_titles[!matched]))
  }
  list(pass = TRUE, markdown = out)
}

#' Sources that produced no rows in their last weekly runs
#'
#' A source whose scraper reads the wrong page, or a board that is gone, can return zero rows every week without
#' anything failing: the drift check judges a source only against its own average, and a source that never had rows
#' has none (test-kit plan item 1, 2026-11-21: MT had 14 K-12 boards and one college with no row in any archive).
#' Counts each source's rows in each run (one per week, the week's last run) and lists those with none in any of
#' the last `n_runs`. Fewer runs than `n_runs` on hand: nothing is listed.
#' @param counts A list of named integer vectors, one per run (names: sources; values: that run's rows), oldest first.
#' @param sources The sources expected to produce rows (a registry's names).
#' @param n_runs How many of the latest runs a source must be silent in.
#' @param acknowledged Sources already known to be silent (listed apart, not as new findings).
#' @return A data frame: `source`, `acknowledged` (TRUE/FALSE), `last_with_rows` (the latest run with rows among
#'   `counts`' names, NA if none), one row per silent source.
#' @export
find_silent_sources <- function(counts, sources, n_runs = 4, acknowledged = character(0)) {
  empty <- data.frame(source = character(0), acknowledged = logical(0), last_with_rows = character(0),
                      stringsAsFactors = FALSE)
  if (length(counts) < n_runs || !length(sources)) return(empty)
  rows_in <- function(run, s) { v <- run[s]; v[is.na(v)] <- 0L; as.integer(v) }
  latest <- utils::tail(counts, n_runs)
  silent <- Reduce(`&`, lapply(latest, function(run) rows_in(run, sources) == 0L))
  src <- sources[silent]
  if (!length(src)) return(empty)
  run_names <- names(counts)
  last <- vapply(src, function(s) {
    has <- vapply(counts, function(run) rows_in(run, s) > 0L, logical(1))
    if (!any(has) || is.null(run_names)) NA_character_ else run_names[max(which(has))]
  }, character(1))
  data.frame(source = src, acknowledged = src %in% acknowledged, last_with_rows = unname(last),
             stringsAsFactors = FALSE)
}

#' Rows a silent source's own board read in the runs it was silent in
#'
#' A source can read postings every run and still keep no rows of its own: Wyoming keeps the WSBA copy of a
#' district-page posting WSBA also lists, so a district whose postings are all on WSBA has none (Sheridan County SD 3,
#' 2026-11-13 on; workspace `claude-notes/2026-12-05_silent-vs-coverage/`). Read from `coverage_calendar.csv`:
#' only a row whose Entity is its own Source counts (a source on a shared board, such as Missoula College on UM's
#' boards, logs the whole board's rows, which say nothing about its own).
#' @param silent `find_silent_sources()`'s result with a `type` column ("K-12" / "Higher Ed").
#' @param coverage The coverage calendar (`Run_Date`, `Segment` "K-12"/"HE", `Entity`, `Source`, `Status`, `N_Rows`).
#' @param run_dates A list with `K-12` and `Higher Ed` elements: the weekly runs each segment was judged on.
#' @return Per silent source, the fewest rows its board read in those runs when it read `ok` with rows in every
#'   one of them; otherwise NA.
#' @export
silent_sources_read_rows <- function(silent, coverage, run_dates) {
  out <- rep(NA_integer_, nrow(silent))
  if (!nrow(silent) || is.null(coverage) || !nrow(coverage)) return(out)
  seg <- c("K-12" = "K-12", "Higher Ed" = "HE")
  own <- coverage[!is.na(coverage$Entity) & coverage$Entity == coverage$Source, , drop = FALSE]
  for (i in seq_len(nrow(silent))) {
    runs <- as.character(run_dates[[silent$type[i]]])
    if (!length(runs)) next
    c1 <- own[own$Segment == seg[[silent$type[i]]] & own$Entity == silent$source[i] &
                as.character(own$Run_Date) %in% runs, , drop = FALSE]
    n <- suppressWarnings(as.integer(c1$N_Rows))
    ok <- !is.na(c1$Status) & c1$Status == "ok" & !is.na(n) & n > 0L
    if (all(runs %in% as.character(c1$Run_Date[ok]))) out[i] <- min(n[ok])
  }
  out
}

#' A page's visible text, as the empty-text check reads it
#'
#' Scripts, styles and inline graphics removed, zero-width characters dropped, every run of spaces (thin and
#' non-breaking included) one plain space.
#' @param html The page's HTML.
#' @return One string ("" for a page that doesn't parse).
#' @export
page_visible_text <- function(html) {
  d <- tryCatch(rvest::read_html(html), error = function(e) NULL)
  if (is.null(d)) return("")
  xml2::xml_remove(rvest::html_elements(d, "script, style, noscript, svg, template"))
  # Zero-width characters dropped, every kind of space (thin, non-breaking) one plain space (review 2026-11-22).
  x <- gsub("[\u200B-\u200D\u2060\uFEFF]", "", rvest::html_text2(d), perl = TRUE)
  trimws(gsub("[\\s\\h]+", " ", x, perl = TRUE))
}

#' Acknowledged silent sources whose board no longer reads as empty
#'
#' An acknowledgement in `silent_sources_acknowledged.csv` says a board is really empty. Its optional
#' `Empty_Text` column holds a pattern (Perl regex, case-insensitive) that the board's visible text
#' (`page_visible_text()`) matches while it is empty: its "no openings" sentence, or for a page with nothing on
#' it, the heading running straight into the footer. Each run fetches the board (`Job_Link` in the state's
#' registry) and checks it, so a first posting, or a redesign the scraper can't read, brings the source back
#' as "needs a look" instead of staying hidden (MT step 8 finding 1, 2026-11-22).
#' @param ack The acknowledgement rows (`Type`, `Source`, `Empty_Text`).
#' @param links Named character vector, the board link by "<Type>|<Source>".
#' @param fetch A function of a URL returning the page's HTML (an error counts as a miss).
#' @return Character vector named "<Type>|<Source>", one per acknowledgement with an `Empty_Text`: NA when the
#'   page still matches, else what's wrong.
#' @export
check_ack_empty_text <- function(ack, links, fetch = fetch_board_html) {
  if (!"Empty_Text" %in% names(ack)) return(stats::setNames(character(0), character(0)))
  ack <- ack[!is.na(ack$Empty_Text) & nzchar(trimws(ack$Empty_Text)), , drop = FALSE]
  keys <- paste(ack$Type, ack$Source, sep = "|")
  out <- vapply(seq_len(nrow(ack)), function(i) {
    url <- unname(links[keys[i]])
    if (is.null(url) || is.na(url) || !nzchar(url)) return("no board link in the registry to check its Empty_Text")
    html <- tryCatch(fetch(url), error = function(e) structure(conditionMessage(e), class = "fetch_error"))
    if (inherits(html, "fetch_error")) return(paste("board page didn't load to check its Empty_Text:", unclass(html)))
    ok <- tryCatch(suppressWarnings(grepl(ack$Empty_Text[i], page_visible_text(html), perl = TRUE, ignore.case = TRUE)),
                   error = function(e) NA)
    if (is.na(ok)) return("Empty_Text isn't a valid pattern")
    if (ok) NA_character_ else "board page no longer shows its empty text (a posting, or a page change the scraper may not read)"
  }, character(1))
  stats::setNames(out, keys)
}

#' A board page's HTML, for the empty-text check
#' @param url The board link.
#' @return The page's HTML as one string.
#' @keywords internal
fetch_board_html <- function(url) {
  # Gateway errors retried like the scrapers' (perform_with_retry()); a server-asked wait is capped at 60 s.
  httr2::request(url) %>% httr2::req_user_agent(POSTING_STATUS_UA) %>% httr2::req_timeout(30) %>%
    httr2::req_retry(max_tries = 2, max_seconds = 60, backoff = function(i) 2^i, is_transient = is_transient_gateway_error) %>%
    httr2::req_perform() %>% httr2::resp_body_string()
}

#' The drift-report section for silent sources
#'
#' @param silent `find_silent_sources()`'s result with a `type` column ("K-12" / "Higher Ed"), and optionally
#'   `scrape_error` (this run's error for the source; an errored source is listed even when acknowledged) and
#'   `read_rows` (`silent_sources_read_rows()`: a source whose board read postings in every run is listed apart).
#' @param n_runs The runs the sources were silent in.
#' @param date The run date for the heading.
#' @param ack_file The acknowledgement file named in the text.
#' @return Markdown lines; none when every silent source is acknowledged and none errored or read postings.
#' @export
build_silent_sources_report_markdown <- function(silent, n_runs, date = Sys.Date(),
                                                 ack_file = "silent_sources_acknowledged.csv") {
  if (!"scrape_error" %in% names(silent)) silent$scrape_error <- rep(NA_character_, nrow(silent))
  if (!"empty_check" %in% names(silent)) silent$empty_check <- rep(NA_character_, nrow(silent))
  if (!"read_rows" %in% names(silent)) silent$read_rows <- rep(NA_integer_, nrow(silent))
  errored <- (!is.na(silent$scrape_error) & nzchar(silent$scrape_error)) | (!is.na(silent$empty_check) & nzchar(silent$empty_check))
  # Read postings every run, all kept from the feed (or as another source's rows): working, listed apart.
  is_read <- !silent$acknowledged & !errored & !is.na(silent$read_rows)
  read <- silent[is_read, , drop = FALSE]
  read_lines <- if (nrow(read)) c("", paste0("Read postings in each of these runs but kept none as their own (for example, each one is ",
    "also on the statewide feed, whose copy is kept): ",
    paste(sprintf("%s (%s, at least %d a run)", read$source, read$type, read$read_rows), collapse = "; "), "."))
  new <- silent[(!silent$acknowledged | errored) & !is_read, , drop = FALSE]
  if (nrow(new) == 0 && nrow(read) == 0) return(character(0))
  if (nrow(new) == 0) return(c(paste0("### Sources with no rows of their own in their last ", n_runs, " weekly runs (", date, ")"),
                               read_lines[-1], ""))
  new <- new[order(new$type != "K-12", new$source), , drop = FALSE]
  since <- ifelse(is.na(new$last_with_rows), "no rows in any archived weekly run",
                  paste("last rows", new$last_with_rows))
  err <- !is.na(new$scrape_error) & nzchar(new$scrape_error)
  since[err] <- paste0(since[err], ifelse(new$acknowledged[err], " (acknowledged as empty)", ""),
                       "; this run's scrape errored: ", new$scrape_error[err])
  chk <- !err & !is.na(new$empty_check) & nzchar(new$empty_check)
  since[chk] <- paste0(since[chk], " (acknowledged as empty); needs a look: ", new$empty_check[chk])
  n_ack <- sum(silent$acknowledged & !errored)
  c(
    paste0("### Sources with no rows in their last ", n_runs, " weekly runs (", date, ")"),
    "",
    paste("Registry sources that returned nothing in each of the last", n_runs, "weekly runs. A board with no",
          "openings is possible, but so is a scraper reading the wrong page or a board that moved. Check the page;",
          "fix the scraper or registry row, or add the source with a reason to", paste0("`", ack_file, "`"),
          "if it is really empty."),
    "",
    sprintf("- **%s** (%s): %s", new$source, new$type, since),
    read_lines,
    if (n_ack > 0) c("", sprintf("%d acknowledged silent source(s) not listed (`%s`).", n_ack, ack_file)),
    ""
  )
}
