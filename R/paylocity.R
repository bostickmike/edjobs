#' Fetch a Paylocity recruiting board
#'
#' The board (`https://recruiting.paylocity.com/Recruiting/Jobs/All/<company guid>/<name>`) is one server-rendered
#' page with every job in a `window.pageData` JSON object, read here; there is no robots.txt (404, 2026-12-09).
#' Paylocity boards are per employer, not per campus: WyoTech's (Laramie, WY) also lists field recruiters in other
#' states and Joyce University's (Draper, UT) clinical instructors across the country, so a registry row reading one
#' usually sets `Location_Pattern` ("WY$"), which keeps the in-state postings ([keep_location_postings()]).
#' @param board_url The board's address.
#' @return Data frame, as from [parse_paylocity_jobs()].
#' @export
fetch_paylocity_postings <- function(board_url) {
  resp <- edjobs_request(board_url) |> perform_with_retry()
  parse_paylocity_jobs(httr2::resp_body_string(resp))
}

#' Parse a Paylocity board page
#'
#' @param html_text The board page.
#' @return Data frame: `Title`, `Location` ("City, ST" from the job's location; the location's name when it has no
#'   city, "Remote Worker - N/A"), `Posted_Date` (`PublishedDate`, YYYY-MM-DD), `Close_Date` (`NA`), `Posting_ID`
#'   (`"paylocity:<job id>"`), `Link` (the job's page), `Remote` (logical).
#' @export
parse_paylocity_jobs <- function(html_text) {
  empty <- data.frame(Title = character(0), Location = character(0), Posted_Date = character(0),
                      Close_Date = character(0), Posting_ID = character(0), Link = character(0), Remote = logical(0),
                      stringsAsFactors = FALSE)
  m <- regmatches(html_text, regexpr("window\\.pageData\\s*=\\s*\\{.*?\\};\\s*\n", html_text, perl = TRUE))
  if (!length(m)) return(empty)
  json <- sub("^window\\.pageData\\s*=\\s*", "", sub(";\\s*\n$", "", m))
  jobs <- jsonlite::fromJSON(json, simplifyVector = FALSE)$Jobs
  if (!length(jobs)) return(empty)
  chr <- function(x) if (is.null(x) || !nzchar(trimws(as.character(x)))) NA_character_ else trimws(as.character(x))
  rows <- lapply(jobs, function(j) {
    loc <- j$JobLocation
    city <- chr(loc$City); st <- chr(loc$State)
    place <- if (!is.na(city) && !is.na(st)) paste0(city, ", ", st) else if (!is.na(st)) st else chr(j$LocationName)
    data.frame(Title = gsub("\\s+", " ", chr(j$JobTitle)), Location = place,
               Posted_Date = substr(chr(j$PublishedDate), 1, 10), Close_Date = NA_character_,
               Posting_ID = paste0("paylocity:", j$JobId),
               Link = paste0("https://recruiting.paylocity.com/Recruiting/Jobs/Details/", j$JobId),
               Remote = isTRUE(j$IsRemote), stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
