#' Fetch a JazzHR careers page
#'
#' JazzHR's hosted careers page, `https://<subdomain>.applytojob.com/apply`, is plain server-rendered HTML. Montana
#' Tech's (`montanatechuniversity`) since 2026-08-06; Noorda College of Osteopathic Medicine's
#' (`noordacollegeofosteopathicmedicine`, Utah) from 0.182.0, when this moved from Montana's `direct_api_scrapers.R`.
#' @param subdomain The page's subdomain.
#' @param institution_name The institution the postings belong to.
#' @param department_institutions Department names that are institutions of their own on the same board: a posting
#'   whose department is exactly one of them gets it as its Institution (Montana Tech's board carries Highlands
#'   College's postings under department "Highlands College").
#' @return Data frame, as from [parse_jazzhr_postings()].
#' @export
fetch_jazzhr_postings <- function(subdomain, institution_name, department_institutions = character(0)) {
  resp <- httr2::request(paste0("https://", subdomain, ".applytojob.com/apply")) |> perform_with_retry()
  parse_jazzhr_postings(httr2::resp_body_string(resp), institution_name, department_institutions)
}

#' Parse a JazzHR careers page
#'
#' Each posting shows a city and a department; `Location` is the department (a one-campus board's city says nothing),
#' as Montana's multi-department PeopleAdmin colleges. The page has no posted date (a real absence), so `Posted_Date`
#' is `NA`.
#' @param html_text The page.
#' @param institution_name The board's institution.
#' @param department_institutions As for [fetch_jazzhr_postings()].
#' @return Data frame: `Title`, `Location` (the department), `Posted_Date` (`NA`), `Link`, `Institution`.
#' @export
parse_jazzhr_postings <- function(html_text, institution_name, department_institutions = character(0)) {
  empty <- data.frame(Title = character(0), Location = character(0), Posted_Date = character(0), Link = character(0),
                      Institution = character(0), stringsAsFactors = FALSE)
  items <- rvest::html_elements(rvest::read_html(html_text), ".jobs-list li.list-group-item")
  if (length(items) == 0) return(empty)
  do.call(rbind, lapply(items, function(item) {
    a <- rvest::html_element(item, "h3 a")
    fields <- rvest::html_text2(rvest::html_elements(item, "ul.list-group-item-text > li"))
    department <- if (length(fields) >= 2) fields[2] else institution_name
    data.frame(Title = rvest::html_text2(a), Location = department, Posted_Date = NA_character_,
               Link = rvest::html_attr(a, "href"),
               Institution = if (department %in% department_institutions) department else institution_name,
               stringsAsFactors = FALSE)
  }))
}
