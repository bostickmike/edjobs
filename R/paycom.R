# Paycom ATS reader (promoted from Montana HE's direct_api_scrapers.R).
#
# Paycom's hosted career page
# (paycomonline.net/v4/ats/web.php/portal/<portal_key>/career-page) is a React
# SPA whose initial HTML embeds a short-lived Bearer JWT (~2h exp). Passing that
# JWT to portal-applicant-tracking.us-cent.paycomonline.net/api/ats/
# job-posting-previews/search returns every posting cleanly without a browser;
# salaryRange comes from each posting's detail JSON.

PAYCOM_SEARCH_URL <- "https://portal-applicant-tracking.us-cent.paycomonline.net/api/ats/job-posting-previews/search"
PAYCOM_DETAIL_URL <- "https://portal-applicant-tracking.us-cent.paycomonline.net/api/ats/job-postings/"

#' Extract the embedded JWT from a Paycom career page
#'
#' @param html_text Initial HTML of a Paycom `/portal/<portal_key>/career-page`.
#' @return The Bearer token string; stops clearly if absent.
#' @export
extract_paycom_jwt <- function(html_text) {
  m <- regmatches(html_text, regexpr("eyJ[A-Za-z0-9_-]+\\.[A-Za-z0-9_-]+\\.[A-Za-z0-9_-]+", html_text))
  if (length(m) == 0 || !nzchar(m)) stop("No JWT found in Paycom career page HTML")
  m
}

#' Fetch open postings from a Paycom ATS portal
#'
#' Works for both K-12 and higher-education Paycom boards.
#' @param portal_key Paycom `clientkey` / portal hex identifier.
#' @param institution_name Optional district or institution name (kept for call
#'   compatibility with state callers).
#' @param page_size Search API page size (default `100`).
#' @param detail_delay Seconds to pause between detail calls for posted pay
#'   (default `0.3`; set `0` in mocked tests).
#' @return Data frame with `Title`, `Location`, `Posted_Date`, `Link`, and
#'   [POSTED_PAY_COLUMNS].
#' @export
fetch_paycom_postings <- function(portal_key, institution_name = NULL, page_size = 100, detail_delay = 0.3) {
  career_page_url <- paste0("https://www.paycomonline.net/v4/ats/web.php/portal/", portal_key, "/career-page")
  career_resp <- httr2::request(career_page_url) %>% perform_with_retry()
  token <- extract_paycom_jwt(httr2::resp_body_string(career_resp))

  filters <- list(
    distanceFrom = 0, workEnvironments = list(), positionTypes = list(),
    educationLevels = list(), categories = list(), travelTypes = list(),
    shiftTypes = list(), otherFilters = list(), keywordSearchText = "",
    location = "", sortOption = "N"
  )

  all_pages <- list()
  skip <- 0
  repeat {
    resp <- httr2::request(PAYCOM_SEARCH_URL) %>%
      httr2::req_headers(Authorization = paste("Bearer", token), Locale = "en-US", `Translation-Highlights` = "false") %>%
      httr2::req_body_json(list(skip = skip, take = page_size, filtersForQuery = filters)) %>%
      perform_with_retry()
    page_df <- parse_paycom_postings(httr2::resp_body_string(resp), portal_key)
    if (nrow(page_df) == 0) break

    all_pages[[length(all_pages) + 1]] <- page_df
    if (nrow(page_df) < page_size) break
    skip <- skip + page_size
  }

  postings <- dplyr::bind_rows(all_pages)
  if (nrow(postings) == 0) return(ensure_posted_pay_columns(postings))

  job_ids <- sub("^.*/jobs/", "", postings$Link)
  pay <- dplyr::bind_rows(lapply(job_ids, function(id) {
    if (detail_delay > 0) Sys.sleep(detail_delay)
    tryCatch({
      resp <- httr2::request(paste0(PAYCOM_DETAIL_URL, id)) %>%
        httr2::req_headers(Authorization = paste("Bearer", token), Locale = "en-US", `Translation-Highlights` = "false") %>%
        perform_with_retry()
      parse_paycom_posting_pay(httr2::resp_body_string(resp))
    }, error = function(e) parse_paycom_posting_pay(NA_character_))
  }))
  cbind(postings, pay)
}

#' Extract posted pay from one Paycom posting detail JSON
#'
#' @param json_text Response body from `api/ats/job-postings/{id}`, or `NA`.
#' @return One-row data frame with [POSTED_PAY_COLUMNS].
#' @export
parse_paycom_posting_pay <- function(json_text) {
  salary_range <- NA_character_
  if (!is.na(json_text)) {
    salary_range <- jsonlite::fromJSON(json_text)$jobPosting$salaryRange
    if (is.null(salary_range) || !nzchar(trimws(salary_range))) salary_range <- NA_character_
  }
  pay <- extract_posted_pay(salary_range)
  pay$Pay_Text <- ifelse(is.na(pay$Pay_Min), NA_character_, trimws(salary_range))
  pay
}

#' Parse a Paycom `job-posting-previews/search` JSON response
#'
#' @param json_text JSON string from the search API.
#' @param portal_key Paycom portal hex key, used to build each posting's `Link`.
#' @return Data frame with `Title`, `Location`, `Posted_Date`, and `Link`.
#' @export
parse_paycom_postings <- function(json_text, portal_key) {
  empty <- data.frame(Title = character(0), Location = character(0),
                      Posted_Date = character(0), Link = character(0),
                      stringsAsFactors = FALSE)

  parsed <- jsonlite::fromJSON(json_text, simplifyVector = TRUE)
  jobs <- parsed$jobPostingPreviews
  if (is.null(jobs) || length(jobs) == 0 || nrow(jobs) == 0) return(empty)

  posted <- as.character(jobs$postedOn)
  posted[is.na(posted) | !nzchar(posted)] <- NA_character_
  loc <- as.character(jobs$locations)
  loc[is.na(loc)] <- ""

  data.frame(
    Title = trimws(as.character(jobs$jobTitle)),
    Location = loc,
    Posted_Date = posted,
    Link = paste0("https://www.paycomonline.net/v4/ats/web.php/portal/", portal_key, "/jobs/", jobs$jobId),
    stringsAsFactors = FALSE
  )
}
