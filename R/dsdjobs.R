#' Fetch Davis School District's job board (dsdjobs.net)
#'
#' The board (an Angular app) loads its list from `Jobs/GetList?page=<n>`, 50 announcements a page with the total.
#' Its robots.txt sets `Crawl-delay: 30`, so pages are requested `delay` seconds apart (69 postings on 2026-12-01 = 2
#' requests) and a failed request isn't retried at once. The list gives title, location and closing date but no posted
#' date (the detail page has `openDate`; reading it would take one request per posting at 30 s each), so the date shown
#' is the first update that found the posting. Pay isn't on the list, and the one detail read (2026-12-01) stated none.
#' @param base_url The board's address.
#' @param delay Seconds between page requests (the board's crawl delay).
#' @param max_pages Stop after this many pages.
#' @return Data frame, as from [parse_dsdjobs_postings()], one row per announcement.
#' @export
fetch_dsdjobs_postings <- function(base_url = "https://www.dsdjobs.net", delay = 30, max_pages = 10) {
  pages <- list()
  for (page in seq_len(max_pages)) {
    if (page > 1) Sys.sleep(delay)
    resp <- edjobs_request(paste0(base_url, "/Jobs/GetList")) |>
      httr2::req_url_query(page = page) |>
      httr2::req_headers(Accept = "application/json") |>
      perform_with_retry(max_tries = 1)
    json_text <- httr2::resp_body_string(resp)
    pages[[page]] <- parse_dsdjobs_postings(json_text, base_url)
    meta <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)
    seen <- sum(vapply(pages, nrow, integer(1)))
    if (!nrow(pages[[page]]) || seen >= meta$total) break
    if (page == max_pages) warn_page_cap("dsdjobs", base_url, max_pages)
  }
  out <- dplyr::bind_rows(pages)
  out[!duplicated(out$Posting_ID), , drop = FALSE]
}

#' Parse one page of dsdjobs.net's `Jobs/GetList`
#'
#' Announcements marked `inHouse` (open to current employees only) are dropped: an outside candidate can't apply.
#' @param json_text The response body.
#' @param base_url The board's address, for each posting's link.
#' @return Data frame: `Title`, `Location`, `Posted_Date` (always `NA`: the list has none), `Posting_ID`
#'   (`"dsdjobs:<id>"`), `Link` (`<base_url>/announcement/<id>`), `Close_Date` (`YYYY-MM-DD` or `NA`) and `Category`
#'   (the board's: LICENSED EDUCATOR, CLASSIFIED, ADMINISTRATIVE, SUBSTITUTE).
#' @export
parse_dsdjobs_postings <- function(json_text, base_url = "https://www.dsdjobs.net") {
  empty <- data.frame(Title = character(0), Location = character(0), Posted_Date = character(0),
                      Posting_ID = character(0), Link = character(0), Close_Date = character(0),
                      Category = character(0), stringsAsFactors = FALSE)
  parsed <- jsonlite::fromJSON(json_text, simplifyVector = TRUE)
  a <- parsed$announcements
  if (is.null(a) || !length(a) || !nrow(a)) return(empty)
  in_house <- if ("inHouse" %in% names(a)) a$inHouse %in% TRUE else rep(FALSE, nrow(a))
  a <- a[!in_house, , drop = FALSE]
  if (!nrow(a)) return(empty)
  close <- substr(as.character(a$closingDate), 1, 10)
  data.frame(
    Title = trimws(gsub("\\s+", " ", a$title)),
    Location = as.character(a$location),
    Posted_Date = NA_character_,
    Posting_ID = paste0("dsdjobs:", a$id),
    Link = paste0(base_url, "/announcement/", a$id),
    Close_Date = ifelse(is.na(close) | !nzchar(close), NA_character_, close),
    Category = as.character(a$category),
    stringsAsFactors = FALSE
  )
}
