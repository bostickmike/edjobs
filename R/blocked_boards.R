# Job boards that blocked an update's request (2026-12-03).
#
# Montana's twelve Finalsite district sites and Whitewater began answering every automated request with HTTP 403
# and a Cloudflare challenge on 2026-12-03 (the workspace's claude-notes/2026-12-03_mt-run-finalsite-cloudflare.md).
# Such a board isn't worked around: a browser's headers, proxies or other routes past a block circumvent the site's
# protection. Instead the dashboard says which boards blocked the latest update, so their missing postings don't read
# as no openings. The boards stay in the registry and are tried every update, so the tier and the note go away on
# their own when a board answers again. The posting spells already treat the failed source as censored (coverage
# calendar).

#' The data coverage tier of a job board that blocked the latest update
#'
#' [refresh_data_coverage()] gives this `Data_Coverage` to a district or college whose board answered the update's
#' request with HTTP 403 ([blocked_board_sources()]); the map popup and the Districts table show it as a badge, and
#' [blocked_boards_note()] names those districts.
#' @export
BLOCKED_COVERAGE <- "Board blocked automated requests in the latest update"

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

#' A sentence naming the job boards that blocked the latest update
#'
#' For a state's Home or Map notes: which districts' boards refused the latest update's request
#' ([BLOCKED_COVERAGE] in the profile file), and what the dashboard counts for them instead.
#' @param profile The districts' (or colleges') profile frame, with `key` and `Data_Coverage` (`salarymap2.csv`).
#' @param counted What is counted for them, a `sprintf()` format whose `%s` becomes "this district" or "these
#'   districts" (`noun`): Montana's "only postings on OPI's statewide board are counted for %s".
#' @param key The column naming the entity.
#' @param noun Singular and plural of what the rows are.
#' @return One sentence, or "" when no board blocked the latest update.
#' @export
blocked_boards_note <- function(profile, counted, key = "District", noun = c("district", "districts")) {
  stopifnot(is.character(counted), length(counted) == 1, length(noun) == 2)
  if (!all(c(key, "Data_Coverage") %in% names(profile))) return("")
  b <- sort(unique(as.character(profile[[key]][profile$Data_Coverage %in% BLOCKED_COVERAGE])))
  if (length(b) == 0) return("")
  one <- length(b) == 1
  paste0("In the latest update, the job ", if (one) "board" else "boards", " of ",
         if (one) b else paste(paste(b[-length(b)], collapse = ", "), "and", b[length(b)]),
         " blocked automated requests (marked \u201c", BLOCKED_COVERAGE, "\u201d), so ",
         sprintf(counted, if (one) paste("this", noun[1]) else paste("these", noun[2])), "; ",
         if (one) "its own page" else "their own pages", " may list more openings.")
}
