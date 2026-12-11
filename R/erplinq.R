#' Fetch an ERPLinq applicant portal (EMS LINQ "Applicant Portal")
#'
#' Six Utah districts post on ERPLinq (Carbon, Kane, Millard, North Sanpete, Provo, Wasatch; 2026-12-01). Each portal
#' has an RSS feed, `<board>/search_rss.php`, that lists every open job (checked 2026-12-01 against the search page:
#' Carbon 4 of 4, Millard 6 of 6). The feed has title, location and category only; each job's detail page
#' (`job-detail-view.php?jid=`) adds the published date, closing date and a Salary field, so with `details = TRUE`
#' each is read, `pause` seconds apart (75 detail pages across the six on 2026-12-01). No robots.txt on the hosts.
#' @param board_url The portal's address, e.g. `https://ap1.erplinq.com/carbonschools` (a trailing page or slash is
#'   dropped).
#' @param details Read each job's detail page for dates and pay.
#' @param pause Seconds between detail requests.
#' @return Data frame, as from [parse_erplinq_rss()], with `Posted_Date`, `Close_Date` and [POSTED_PAY_COLUMNS] filled
#'   from the detail pages when `details = TRUE`.
#' @export
fetch_erplinq_postings <- function(board_url, details = TRUE, pause = 1) {
  base <- erplinq_base_url(board_url)
  rss <- edjobs_request(paste0(base, "/search_rss.php")) |> perform_with_retry()
  jobs <- parse_erplinq_rss(httr2::resp_body_string(rss), base)
  if (!details || !nrow(jobs)) return(jobs)
  fields <- lapply(seq_len(nrow(jobs)), function(i) {
    if (i > 1 && pause > 0) Sys.sleep(pause)
    tryCatch({
      resp <- edjobs_request(jobs$Link[i]) |> perform_with_retry()
      parse_erplinq_detail(httr2::resp_body_string(resp, encoding = "latin1"))
    }, error = function(e) parse_erplinq_detail(""))
  })
  add_erplinq_details(jobs, fields)
}

#' An ERPLinq portal's base address
#' @param board_url A portal URL, with or without a page.
#' @return `https://<host>/<tenant>`.
#' @keywords internal
erplinq_base_url <- function(board_url) {
  sub("^https?://([^/]+)/([^/?#]+).*$", "https://\\1/\\2", board_url)
}

#' Parse an ERPLinq `search_rss.php` feed
#'
#' Each item's title is `"<job>, <location>"` (split at the last comma) and its guid the job's detail page.
#' @param xml_text The feed.
#' @param base The portal's base address (from [erplinq_base_url()]), for the posting id.
#' @return Data frame: `Title`, `Location`, `Posted_Date` and `Close_Date` (`NA` here), `Posting_ID`
#'   (`"erplinq:<tenant>:<jid>"`), `Link` (https), `Category`, and [POSTED_PAY_COLUMNS] (`NA`).
#' @export
parse_erplinq_rss <- function(xml_text, base) {
  empty <- data.frame(Title = character(0), Location = character(0), Posted_Date = character(0),
                      Close_Date = character(0), Posting_ID = character(0), Link = character(0),
                      Category = character(0), Pay_Min = numeric(0), Pay_Max = numeric(0), Pay_Unit = character(0),
                      Pay_Text = character(0), stringsAsFactors = FALSE)
  # Some feeds carry a bare "&" in a title or description (Provo, 2026-12-01), which isn't valid XML.
  xml_text <- gsub("&(?!(amp|lt|gt|quot|apos|#[0-9]+|#x[0-9a-fA-F]+);)", "&amp;", xml_text, perl = TRUE)
  doc <- xml2::read_xml(xml_text)
  items <- xml2::xml_find_all(doc, "//item")
  if (!length(items)) return(empty)
  text_of <- function(tag) vapply(items, function(it) {
    n <- xml2::xml_find_first(it, tag)
    if (inherits(n, "xml_missing")) NA_character_ else trimws(xml2::xml_text(n))
  }, character(1))
  raw_title <- text_of("title")
  link <- sub("^http://", "https://", text_of("guid"))
  jid <- sub("^.*[?&]jid=([0-9]+).*$", "\\1", link)
  split <- regexpr(",[^,]*$", raw_title)
  has_loc <- split > 0
  title <- ifelse(has_loc, substr(raw_title, 1, split - 1), raw_title)
  location <- ifelse(has_loc, trimws(substr(raw_title, split + 1, nchar(raw_title))), NA_character_)
  desc <- text_of("description")
  category <- ifelse(grepl("^Category is ", desc), trimws(sub("^Category is ([^<]*)<br>.*$", "\\1", desc)), NA_character_)
  tenant <- sub("^.*/", "", base)
  data.frame(
    Title = trimws(gsub("\\s+", " ", title)), Location = location,
    Posted_Date = NA_character_, Close_Date = NA_character_,
    Posting_ID = paste0("erplinq:", tenant, ":", jid), Link = link, Category = category,
    Pay_Min = NA_real_, Pay_Max = NA_real_, Pay_Unit = NA_character_, Pay_Text = NA_character_,
    stringsAsFactors = FALSE
  )
}

#' Parse an ERPLinq job detail page
#'
#' The page's label/value table (`td.jdvtheading1` then `td.jdvdetail1`).
#' @param html_text The page.
#' @return A named list: `Published` and `Closing` (`YYYY-MM-DD` or `NA`; the page writes `MM/DD/YYYY` or `N/A`),
#'   `Salary` and `Employment` (text or `NA`).
#' @export
parse_erplinq_detail <- function(html_text) {
  out <- list(Published = NA_character_, Closing = NA_character_, Salary = NA_character_, Employment = NA_character_)
  if (is.na(html_text) || !nzchar(html_text)) return(out)
  doc <- rvest::read_html(html_text)
  labels <- rvest::html_text2(rvest::html_elements(doc, "td.jdvtheading1"))
  values <- vapply(rvest::html_elements(doc, "td.jdvtheading1"), function(td) {
    v <- xml2::xml_find_first(td, "following-sibling::td[1]")
    if (inherits(v, "xml_missing")) NA_character_ else trimws(gsub("\u00a0", " ", rvest::html_text2(v)))
  }, character(1))
  get <- function(label) {
    v <- values[trimws(labels) == label][1]
    if (is.na(v) || !nzchar(v) || toupper(v) == "N/A") NA_character_ else v
  }
  as_iso <- function(x) if (is.na(x)) NA_character_ else format(as.Date(x, format = "%m/%d/%Y"))
  out$Published <- as_iso(get("Published Date"))
  out$Closing <- as_iso(get("Closing Date"))
  out$Salary <- get("Salary")
  out$Employment <- get("Employment")
  out
}

#' Add detail-page fields to ERPLinq feed rows
#'
#' The Salary field is pay by definition, so a bare amount ("17.59/hr.", "23.78") is read as one: a `$` is put in
#' front before [extract_posted_pay()]. A unit is set only when the text names one; text with no amount ("TBA",
#' "See Athletic Director", "Stipend") gives no pay.
#' @param jobs Rows from [parse_erplinq_rss()].
#' @param fields One [parse_erplinq_detail()] list per row.
#' @return `jobs` with `Posted_Date`, `Close_Date` and [POSTED_PAY_COLUMNS] filled.
#' @export
add_erplinq_details <- function(jobs, fields) {
  pick <- function(name) vapply(fields, function(f) f[[name]] %||% NA_character_, character(1))
  jobs$Posted_Date <- pick("Published")
  jobs$Close_Date <- pick("Closing")
  salary <- sub("^\\s*\\$?\\s*([0-9][0-9,]*(\\.[0-9]+)?)", "$\\1", pick("Salary"))
  pay <- extract_posted_pay(salary)
  jobs[POSTED_PAY_COLUMNS] <- pay[POSTED_PAY_COLUMNS]
  jobs
}
