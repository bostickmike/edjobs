#' Fetch an iCIMS careers portal's job search pages
#'
#' The portal's own search pages (`<host>/jobs/search?ss=1&in_iframe=1&pr=<n>`, 20 cards a page, `pr` counting from
#' 0), read until a page has no cards or its "Page n of N" says it's the last; robots.txt allows them (Utah State
#' University, `careers-usu.icims.com`, 2026-12-01: 10 pages). Each card gives title, posted date and time, location
#' and the portal's own fields, among them Advertised Salary.
#' @param board_url The portal's address, e.g. `https://careers-usu.icims.com` (any path is dropped).
#' @param pause Seconds between page requests.
#' @param max_pages Stop after this many pages.
#' @return Data frame, as from [parse_icims_search()].
#' @export
fetch_icims_postings <- function(board_url, pause = 1, max_pages = 50) {
  host <- sub("^(https?://[^/]+).*$", "\\1", board_url)
  pages <- list()
  for (page in seq_len(max_pages)) {
    if (page > 1 && pause > 0) Sys.sleep(pause)
    resp <- edjobs_request(paste0(host, "/jobs/search")) |>
      httr2::req_url_query(ss = 1, in_iframe = 1, pr = page - 1) |>
      perform_with_retry()
    html_text <- httr2::resp_body_string(resp)
    pages[[page]] <- parse_icims_search(html_text)
    of <- regmatches(html_text, regexpr("Page\\s+[0-9]+\\s+of\\s+[0-9]+", html_text))
    last <- length(of) && {
      n <- as.integer(regmatches(of, gregexpr("[0-9]+", of))[[1]])
      n[1] >= n[2]
    }
    if (!nrow(pages[[page]]) || last) break
    if (page == max_pages) warn_page_cap("iCIMS", host, max_pages)
  }
  out <- dplyr::bind_rows(pages)
  out[!duplicated(out$Posting_ID), , drop = FALSE]
}

#' Parse one iCIMS search page
#'
#' One row per `li.iCIMS_JobCardItem`. `Location` is the card's "Job Locations" turned into "Town, ST" (iCIMS writes
#' `US-UT-Price`; several are joined with "; "), else its "Location : Name". `Posted_Date` is the date in the posted
#' time's `title` (`MM/DD/YYYY h:mm AM`). Posted pay from "Advertised Salary" through [extract_posted_pay()].
#' @param html_text The page.
#' @return Data frame: `Title`, `Location`, `Campus` (the card's Location : Name), `Posted_Date`, `Close_Date` (`NA`),
#'   `Posting_ID` (`"icims:<host>:<job id>"`), `Link` (the job's page without `in_iframe`), `Position_Type` and
#'   [POSTED_PAY_COLUMNS].
#' @export
parse_icims_search <- function(html_text) {
  empty <- data.frame(Title = character(0), Location = character(0), Campus = character(0), Posted_Date = character(0),
                      Close_Date = character(0), Posting_ID = character(0), Link = character(0),
                      Position_Type = character(0), Pay_Min = numeric(0), Pay_Max = numeric(0), Pay_Unit = character(0),
                      Pay_Text = character(0), stringsAsFactors = FALSE)
  doc <- rvest::read_html(html_text)
  cards <- rvest::html_elements(doc, "li.iCIMS_JobCardItem")
  if (!length(cards)) return(empty)
  one <- function(card, css) {
    n <- rvest::html_element(card, css)
    if (inherits(n, "xml_missing")) NA_character_ else trimws(gsub("\\s+", " ", rvest::html_text2(n)))
  }
  field <- function(card, label) {
    tags <- rvest::html_elements(card, "div.iCIMS_JobHeaderTag")
    for (t in tags) {
      dt <- trimws(gsub("\\s+", " ", rvest::html_text2(rvest::html_element(t, "dt"))))
      if (identical(dt, label)) return(trimws(gsub("\\s+", " ", rvest::html_text2(rvest::html_element(t, "dd")))))
    }
    NA_character_
  }
  rows <- lapply(cards, function(card) {
    a <- rvest::html_element(card, "div.title a")
    href <- rvest::html_attr(a, "href")
    posted <- rvest::html_attr(rvest::html_element(card, "div.header.right span[title]"), "title")
    locs <- field(card, "Job Locations")
    town <- if (is.na(locs)) NA_character_ else {
      parts <- trimws(strsplit(locs, "\\||;|\n")[[1]])
      parts <- parts[nzchar(parts)]
      paste(vapply(parts, function(p) {
        m <- regmatches(p, regexec("^[A-Z]{2}-([A-Z]{2})-(.+)$", p))[[1]]
        if (length(m) == 3) paste0(trimws(m[3]), ", ", m[2]) else p
      }, character(1)), collapse = "; ")
    }
    campus <- one(card, "div.header.left span:not(.field-label)")
    data.frame(
      Title = one(card, "div.title h3"),
      Location = if (!is.na(town) && nzchar(town)) town else campus,
      Campus = campus,
      Posted_Date = {
        d <- as.Date(sub(" .*$", "", posted %||% NA_character_), format = "%m/%d/%Y")
        if (is.na(d)) NA_character_ else format(d)
      },
      Close_Date = NA_character_,
      Posting_ID = paste0("icims:", sub("^https?://([^/]+).*$", "\\1", href), ":",
                          sub("^.*/jobs/([0-9]+)/.*$", "\\1", href)),
      Link = sub("[?&]in_iframe=1$", "", href),
      Position_Type = field(card, "Position Type (Portal Searching)"),
      Pay_Text_Raw = field(card, "Advertised Salary"),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  pay <- extract_posted_pay(out$Pay_Text_Raw)
  out$Pay_Text_Raw <- NULL
  out[POSTED_PAY_COLUMNS] <- pay[POSTED_PAY_COLUMNS]
  rownames(out) <- NULL
  out
}
