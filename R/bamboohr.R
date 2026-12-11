# BambooHR careers reader.
#
# A BambooHR careers board (`https://<org>.bamboohr.com/careers`) exposes every
# open requisition cleanly at `/careers/list` as JSON without authentication or
# browser rendering, with per-posting links at `<board_url>/<id>`.

#' Fetch open postings from a BambooHR careers board
#'
#' @param url The BambooHR careers board URL (`https://<org>.bamboohr.com/careers`).
#' @param default_location Fallback location when a posting omits city/state.
#' @return Data frame, as from [parse_bamboohr_postings()].
#' @export
fetch_bamboohr_postings <- function(url, default_location = NA_character_) {
  base_url <- sub("/list/?$", "", sub("/+$", "", trimws(url)))
  resp <- edjobs_request(paste0(base_url, "/list")) %>%
    httr2::req_headers(Accept = "application/json") %>%
    perform_with_retry(is_transient = is_transient_gateway_error)
  parse_bamboohr_postings(httr2::resp_body_string(resp), base_url, default_location)
}

#' Parse a BambooHR `/careers/list` JSON response
#'
#' @param json_text Response body from `<board_url>/list`.
#' @param board_url Base careers URL (`https://<org>.bamboohr.com/careers`).
#' @param default_location Fallback location when a posting omits city/state.
#' @return Data frame with `Title`, `Location`, `Posted_Date`, `Posting_ID`, and `Link`.
#' @export
parse_bamboohr_postings <- function(json_text, board_url, default_location = NA_character_) {
  empty <- data.frame(
    Title = character(0), Location = character(0), Posted_Date = character(0),
    Posting_ID = character(0), Link = character(0),
    stringsAsFactors = FALSE
  )
  parsed <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)
  jobs <- parsed$result
  if (is.null(jobs) || !length(jobs)) return(empty)

  base_url <- sub("/list/?$", "", sub("/+$", "", trimws(board_url)))
  chr <- function(x) if (is.null(x)) NA_character_ else trimws(as.character(x))
  ids <- vapply(jobs, function(j) chr(j$id), character(1))
  titles <- vapply(jobs, function(j) chr(j$jobOpeningName), character(1))
  locs <- vapply(jobs, function(j) {
    city <- chr(j$location$city)
    if (is.na(city) || !nzchar(city)) city <- chr(j$atsLocation$city)
    state <- chr(j$location$state)
    if (is.na(state) || !nzchar(state)) state <- chr(j$atsLocation$state)
    parts <- c(city, state)
    parts <- parts[!is.na(parts) & nzchar(parts)]
    if (length(parts)) paste(parts, collapse = ", ") else as.character(default_location)
  }, character(1))

  data.frame(
    Title = gsub("\\s+", " ", titles),
    Location = locs,
    Posted_Date = NA_character_,
    Posting_ID = paste0("bamboohr:", ids),
    Link = paste0(base_url, "/", ids),
    stringsAsFactors = FALSE
  )
}
