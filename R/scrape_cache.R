# ---------------------------------------------------------------------------
# Saved results: a re-run fetches only what failed
# ---------------------------------------------------------------------------
#
# Each source's result (safe_scrape()), each posting page's status (check_posting_pages()) and the SchoolSpring
# endings table (refresh_schoolspring_endings()) are saved as they finish when EDJOBS_SCRAPE_CACHE names a folder. The
# weekly workflow uploads that folder as a run artifact, failed runs included, and restores the same Mountain day's
# folder before a re-run with EDJOBS_SCRAPE_REUSE=true. A re-run then requests only the sources that errored or never
# ran. Mike 2026-12-12: "reruns only rerun on the sites where the scrape failed" (Utah's 12-12 re-run had sent 2,045
# requests to 64 hosts a second time).
#
# A failure is never saved, so it is fetched again. An entry from another day is ignored (the workflow sets
# TZ=America/Denver, so Sys.Date() is the run's Mountain date). Writes go to a temporary file renamed into place, so a
# run killed mid-write leaves no partial entry.

#' The saved-results folder, or NA when results aren't saved
#' @return `EDJOBS_SCRAPE_CACHE` when set and non-empty, else `NA`.
#' @keywords internal
scrape_cache_dir <- function() {
  d <- Sys.getenv("EDJOBS_SCRAPE_CACHE", "")
  if (nzchar(d)) d else NA_character_
}

#' Whether a run reuses today's saved results
#' @return TRUE when `EDJOBS_SCRAPE_REUSE` is "true" (any case) and a saved-results folder is set.
#' @keywords internal
scrape_cache_reuse <- function() {
  !is.na(scrape_cache_dir()) && tolower(Sys.getenv("EDJOBS_SCRAPE_REUSE", "")) == "true"
}

#' Path of one saved result
#' @param kind Subfolder: "sources", "posting_status" or "steps".
#' @param key The source name, check URL or step name.
#' @keywords internal
scrape_cache_path <- function(kind, key) {
  file.path(scrape_cache_dir(), kind, paste0(digest_key(key), ".rds"))
}

# A stable file name for any key (source names hold spaces, '#', '/', quotes; URLs are long).
digest_key <- function(key) unname(tools::md5sum(bytes = charToRaw(enc2utf8(as.character(key)))))

#' Save one result
#'
#' Does nothing unless a saved-results folder is set. The entry records the key and today's date.
#' @param kind,key As [scrape_cache_path()].
#' @param value What to save.
#' @param today The run's date.
#' @return Invisibly, TRUE when saved.
#' @keywords internal
scrape_cache_put <- function(kind, key, value, today = Sys.Date()) {
  if (is.na(scrape_cache_dir())) return(invisible(FALSE))
  path <- scrape_cache_path(kind, key)
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  tmp <- paste0(path, ".tmp", Sys.getpid())
  ok <- tryCatch({
    saveRDS(list(key = as.character(key), date = format(as.Date(today)), value = value), tmp)
    file.rename(tmp, path)
  }, error = function(e) { message("Saved results: could not save ", key, ": ", conditionMessage(e)); FALSE })
  if (file.exists(tmp)) unlink(tmp)
  invisible(isTRUE(ok))
}

#' Today's saved result, if this run reuses saved results
#' @param kind,key As [scrape_cache_path()].
#' @param today The run's date.
#' @return `list(value = ...)` for a saved entry with this key from `today`; NULL otherwise (no reuse, none saved,
#'   another day, another key under the same file name, or an unreadable file).
#' @keywords internal
scrape_cache_get <- function(kind, key, today = Sys.Date()) {
  if (!scrape_cache_reuse()) return(NULL)
  path <- scrape_cache_path(kind, key)
  if (!file.exists(path)) return(NULL)
  e <- tryCatch(readRDS(path), error = function(err) NULL)
  # A zero-request rehearsal replays an earlier run's results: EDJOBS_SCRAPE_REPLAY_DATE is that run's date.
  want <- Sys.getenv("EDJOBS_SCRAPE_REPLAY_DATE", "")
  if (!nzchar(want)) want <- format(as.Date(today))
  if (!is.list(e) || !identical(e$key, as.character(key)) || !identical(e$date, want)) return(NULL)
  list(value = e$value)
}
