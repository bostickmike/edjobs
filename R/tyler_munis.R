# Tyler Munis Employee Self Service (ESS) Employment Opportunities reader.
#
# Unlike Tyler Portico (which exposes a public REST JSON endpoint), Tyler Munis
# ESS (`/ess/employmentopportunities/default.aspx`) is an ASP.NET WebForms app
# that redirects plain HTTP clients without JS/cookies to `Upgrade.aspx`.
# Rendering through `chromote` and switching its `RowsPerPage` `<select>` to
# `All` reveals every active posting with `JobDetail.aspx` links, school/site
# locations, and inline pay lines (`HOURLY RATE RANGE:` / `Salary:`).

#' Fetch postings from a Tyler Munis ESS employment board
#'
#' @param chromote_session An open `chromote::ChromoteSession`.
#' @param url Board URL (`https://<host>/ess/employmentopportunities/default.aspx`).
#' @param location Fallback city/district location when a posting row states none.
#' @param wait Seconds to let the page and `Rows per page: All` reload settle.
#' @return Data frame, as from [parse_tylermunis_html()].
#' @export
fetch_tylermunis_postings <- function(chromote_session, url, location = NA_character_, wait = 4) {
  edjobs_navigate(chromote_session, url)
  chromote_session$Page$loadEventFired(wait_ = TRUE, timeout_ = 30)
  Sys.sleep(wait)

  switched <- chromote_session$Runtime$evaluate("(() => {
    const sels = Array.from(document.querySelectorAll('select'));
    const s = sels.find(x => Array.from(x.options).some(o => o.value === 'All'));
    if (!s || s.value === 'All') return false;
    s.value = 'All';
    s.dispatchEvent(new Event('change', { bubbles: true }));
    return true;
  })()")$result$value

  if (isTRUE(switched)) Sys.sleep(wait + 1)
  html <- chromote_session$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  parse_tylermunis_html(html, url, location)
}

#' Parse a rendered Tyler Munis ESS employment board page
#'
#' @param html_text Rendered HTML of `/ess/employmentopportunities/default.aspx`.
#' @param url Board URL for resolving relative `JobDetail.aspx` links.
#' @param default_location Fallback location when a row lacks a `Location:` line.
#' @return Data frame with `Title`, `Location`, `Posted_Date`, `Posting_ID`,
#'   `Link`, and [POSTED_PAY_COLUMNS].
#' @export
parse_tylermunis_html <- function(html_text, url = NULL, default_location = NA_character_) {
  empty <- data.frame(
    Title = character(0), Location = character(0), Posted_Date = character(0),
    Posting_ID = character(0), Link = character(0),
    Pay_Min = numeric(0), Pay_Max = numeric(0), Pay_Unit = character(0), Pay_Text = character(0),
    stringsAsFactors = FALSE
  )
  stop_if_no_html(html_text)
  doc <- rvest::read_html(html_text)
  body_text <- trimws(rvest::html_text2(rvest::html_element(doc, "body")))
  if (grepl("Upgrade\\.aspx|ability to run Javascript has been turned off", body_text, ignore.case = TRUE) &&
      !length(rvest::html_elements(doc, "a[href*='JobDetail.aspx']"))) {
    stop("Tyler Munis returned the Upgrade Browser gate instead of the board")
  }

  rows <- rvest::html_elements(doc, "tr:has(a[href*='JobDetail.aspx'])")
  if (!length(rows)) {
    if (!grepl("Openings:|Employment Opportunities", body_text, ignore.case = TRUE)) {
      stop("Tyler Munis page did not render an Employment Opportunities board")
    }
    return(empty)
  }

  titles <- character(length(rows))
  locs <- character(length(rows))
  links <- character(length(rows))
  pids <- character(length(rows))
  pay_lines <- rep(NA_character_, length(rows))

  for (i in seq_along(rows)) {
    anchors <- rvest::html_elements(rows[[i]], "a[href*='JobDetail.aspx']")
    labels <- trimws(rvest::html_text2(anchors))
    idx <- which(tolower(labels) != "click to view full description" & nzchar(labels))
    a <- anchors[[if (length(idx)) idx[1] else 1]]
    titles[i] <- trimws(gsub("\\s+", " ", rvest::html_text2(a)))
    href <- trimws(rvest::html_attr(a, "href"))
    links[i] <- if (!is.null(url) && nzchar(url)) xml2::url_absolute(href, url) else href

    req_m <- regmatches(href, regexec("[?&]req=([^&#]+)", href, ignore.case = TRUE))[[1]]
    sreq_m <- regmatches(href, regexec("[?&]sreq=([^&#]+)", href, ignore.case = TRUE))[[1]]
    pids[i] <- if (length(req_m) >= 2 && length(sreq_m) >= 2) {
      paste0("tylermunis:", req_m[2], "-", sreq_m[2])
    } else if (length(req_m) >= 2) {
      paste0("tylermunis:", req_m[2])
    } else {
      NA_character_
    }

    ps <- trimws(rvest::html_text2(rvest::html_elements(rows[[i]], "p")))
    loc_p <- ps[grepl("^Location:\\s*", ps, ignore.case = TRUE)]
    loc_val <- if (length(loc_p)) trimws(sub("^Location:\\s*", "", loc_p[1], ignore.case = TRUE)) else ""
    locs[i] <- if (nzchar(loc_val)) loc_val else as.character(default_location)

    pay_p <- ps[grepl("(hourly|salary|annual|pay|rate).*\\$[0-9]|^\\s*\\$[0-9]", ps, ignore.case = TRUE)]
    if (length(pay_p)) pay_lines[i] <- pay_p[1]
  }

  pay <- extract_posted_pay(pay_lines)
  pay$Pay_Text <- ifelse(is.na(pay$Pay_Min), NA_character_, trimws(pay_lines))

  out <- data.frame(
    Title = titles,
    Location = locs,
    Posted_Date = NA_character_,
    Posting_ID = pids,
    Link = links,
    stringsAsFactors = FALSE
  )
  cbind(out, pay)
}
