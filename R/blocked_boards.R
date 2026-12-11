# Job boards that blocked an update's request (2026-12-03).
#
# Montana's twelve Finalsite district sites and Whitewater began answering every automated request with HTTP 403
# and a Cloudflare challenge on 2026-12-03 (the workspace's claude-notes/2026-12-03_mt-run-finalsite-cloudflare.md).
# Such a board isn't worked around: a browser's headers, proxies or other routes past a block circumvent the site's
# protection. Instead the dashboard says which boards refused its requests, so their missing postings don't read as no
# openings. A board that answers an update's request with HTTP 403 gets the tier for that update; since 2026-12-11 a
# state may also pause such a board (Montana's registry Platform "Paused": not requested again) and give it the same
# tier, so the wording says only that the board refused, not when. The posting spells already treat the failed source
# as censored (coverage calendar).

#' The data coverage tier of a job board that refused automated requests
#'
#' [refresh_data_coverage()] gives this `Data_Coverage` to a district or college whose board answered the update's
#' request with HTTP 403 ([blocked_board_sources()]), and a state gives it to a board it no longer requests because
#' the board refused (Montana's `Paused` platform); the map popup and the Districts table show it as a badge, and
#' [blocked_boards_note()] names those districts.
#' @export
BLOCKED_COVERAGE <- "Board refused automated requests"

# Earlier values of BLOCKED_COVERAGE (edjobs 0.160.0-0.191.0), still in a profile file published before the update
# that rewrites it; blocked_boards_note() reads them as BLOCKED_COVERAGE.
BLOCKED_COVERAGE_EARLIER <- "Board blocked automated requests in the latest update"

#' Job boards that blocked this update's request
#'
#' The sources whose latest attempt on `run_date` in the scrape log failed with HTTP 403 (Forbidden): the site refused
#' the request, usually a bot check. Other failures (a 404, a timeout, a parser error) are a page that moved or a
#' scraper to fix, not a block, and keep their tier.
#' @param log_path The update's `scrape_log.csv`; a missing file gives none.
#' @param run_date The update's date.
#' @return The sources' names (the "Apptegy/chromote: " prefix dropped, as in the coverage calendar), sorted.
#' @export
blocked_board_sources <- function(log_path = "scrape_log.csv", run_date = Sys.Date()) {
  if (!file.exists(log_path)) return(character(0))
  l <- latest_log_entries(read_scrape_log(log_path), run_date)
  hit <- l$status %in% "error" & grepl("^HTTP 403\\b", l$error_message)
  sort(unique(coverage_entity_name(l$source[hit])))
}

#' A sentence naming the job boards that refused automated requests
#'
#' For a state's Home or Map notes: which districts' boards refused automated requests ([BLOCKED_COVERAGE] in the
#' profile file, or its earlier value), and what the dashboard counts for them instead.
#' @param profile The districts' (or colleges') profile frame, with `key` and `Data_Coverage` (`salarymap2.csv`).
#' @param counted What is counted for them, a `sprintf()` format whose `%s` becomes "this district" or "these
#'   districts" (`noun`): Montana's "only postings on OPI's statewide board are counted for %s".
#' @param key The column naming the entity.
#' @param noun Singular and plural of what the rows are.
#' @return One sentence, or "" when no board is marked.
#' @export
blocked_boards_note <- function(profile, counted, key = "District", noun = c("district", "districts")) {
  stopifnot(is.character(counted), length(counted) == 1, length(noun) == 2)
  if (!all(c(key, "Data_Coverage") %in% names(profile))) return("")
  b <- sort(unique(as.character(profile[[key]][profile$Data_Coverage %in% c(BLOCKED_COVERAGE, BLOCKED_COVERAGE_EARLIER)])))
  if (length(b) == 0) return("")
  one <- length(b) == 1
  paste0("The job ", if (one) "board" else "boards", " of ",
         if (one) b else paste(paste(b[-length(b)], collapse = ", "), "and", b[length(b)]),
         " refused automated requests (marked \u201c", BLOCKED_COVERAGE, "\u201d), so ",
         sprintf(counted, if (one) paste("this", noun[1]) else paste("these", noun[2])), "; ",
         if (one) "its own page" else "their own pages", " may list more openings.")
}
