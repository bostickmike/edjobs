# DirectEmployers job sites (0.199.0, Mike 2026-12-13/14: obey robots.txt, keep every board we ethically can).
# The University of Utah's own job site, employment.utah.edu, is a DirectEmployers microsite. Its robots.txt disallows
# only feeds; PeopleAdmin's own robots.txt (utah.peopleadmin.com) disallows every crawler but a few named ones. The
# site's pages are drawn in the browser from its search API (/api/v1/solr/search), which returns each job with the
# PeopleAdmin posting's full text: "**Label** value" blocks (Open Date, Close Date, Pay Rate Range, Job Title,
# Department, Requisition Number). Measured 2026-12-14 (claude-notes/2026-12-14_utah-directemployers/): 1,312 jobs,
# 800 "University of Utah" (the PeopleAdmin postings) and 512 "University of Utah Health" (the hospitals' own hiring
# system, numeric requisition ids, never on PeopleAdmin). Of the 801 University of Utah postings in the 2026-12-12
# archive, 799 matched one of the 800 on title and open date (the other 2 had closed), with the same department,
# closing date and pay.

#' DirectEmployers job sites
#'
#' Every job of one employer on a DirectEmployers-hosted job site, from the site's search API, 40 a page, `pause`
#' seconds apart (the University of Utah's 1,312 jobs: 33 requests). `company` picks the employer's jobs by the API's
#' `company_exact`, so `"University of Utah"` keeps the university's postings and leaves out "University of Utah
#' Health" (its hospitals). Each job's text is read as PeopleAdmin posting pages are
#' ([parse_peopleadmin_posting_dates()], [parse_peopleadmin_posting_pay()], [peopleadmin_page_places()]), since it is
#' the PeopleAdmin posting's own text.
#' @param site_url The site's address (`https://employment.utah.edu`).
#' @param company The employer's name as the API gives it (the registry's `Institution`).
#' @param pause Seconds between two page requests.
#' @param max_pages At most this many pages.
#' @param tz The time zone of a job's local day, for a posted date taken from the site's listing time (the state's,
#'   [state_timezone()]).
#' @return Data frame: `Title`, `Location`, `Posted_Date`, `Link`, `Close_Date`, `Page_Places` and the posted pay
#'   columns, one row per job.
#' @export
fetch_directemployers_postings <- function(site_url, company, pause = 2, max_pages = 100, tz = state_timezone()) {
  base <- sub("/+$", "", site_url)
  get_page <- function(p) {
    if (pause > 0 && p > 1) Sys.sleep(pause)
    req <- httr2::req_url_query(edjobs_request(paste0(base, "/api/v1/solr/search")),
                                num_items = 40, page = p, sort = "date")
    httr2::resp_body_string(perform_with_retry(req))
  }
  first <- get_page(1)
  total_pages <- jsonlite::fromJSON(first, simplifyVector = FALSE)$pagination$total_pages
  n <- min(if (is.numeric(total_pages)) as.integer(total_pages) else 1L, max_pages)
  pages <- list(parse_directemployers_search(first, base, company, tz))
  for (p in seq_len(max(n - 1L, 0L)) + 1L) pages[[p]] <- parse_directemployers_search(get_page(p), base, company, tz)
  out <- dplyr::bind_rows(pages)
  # A job added while the pages are read moves the rest down one place: the one pushed onto the next page shows twice.
  out <- out[!duplicated(out$Link), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Parse a DirectEmployers search API page
#'
#' @param json_text One page from the site's `/api/v1/solr/search`.
#' @inheritParams fetch_directemployers_postings
#' @return As [fetch_directemployers_postings()], for this page's jobs of `company`.
#' @export
parse_directemployers_search <- function(json_text, site_url, company, tz = state_timezone()) {
  jobs <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)$jobs
  jobs <- Filter(function(j) identical(j$company_exact, company), jobs)
  empty <- data.frame(Title = character(0), Location = character(0), Posted_Date = character(0), Link = character(0),
                      Close_Date = character(0), Page_Places = character(0), stringsAsFactors = FALSE)
  if (!length(jobs)) return(cbind(empty, extract_posted_pay(NA_character_)[0, POSTED_PAY_COLUMNS]))
  base <- sub("/+$", "", site_url)
  txt <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x[[1]])
  rows <- lapply(jobs, function(j) {
    f <- directemployers_fields(txt(j$description))
    page <- directemployers_fields_html(f)
    dates <- parse_peopleadmin_posting_dates(page)
    field <- function(label) { v <- unname(f[label]); if (is.na(v) || !nzchar(v)) NA_character_ else v }
    # Ten of the 800 (2026-12-14) have an empty Open Date field; date_new, when the site first listed the job, on the
    # state's local day was PeopleAdmin's open date for all ten in the 12-12 archive (2026-12-12T00:46Z is 12-11 in
    # Utah).
    posted <- dates$Open_Date
    if (is.na(posted)) {
      t <- as.POSIXct(txt(j$date_new), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
      posted <- if (is.na(t)) NA_character_ else format(t, "%Y-%m-%d", tz = tz)
    }
    city <- txt(j$location_exact)
    cbind(data.frame(
      # PeopleAdmin's feed titled staff postings by their class ("Job Title"), faculty postings by their own title:
      # all 799 matched postings (12-12 archive).
      Title = dplyr::coalesce(field("Job Title"), txt(j$title_exact)),
      # The feed's author, as fetch_peopleadmin_atom() reads it: the department ("00095 - Dept of Writing and Rhetoric").
      Location = dplyr::coalesce(field("Department"), company),
      Posted_Date = posted,
      Link = paste0(base, "/", directemployers_slug(city), "/", txt(j$title_slug), "/", txt(j$guid), "/job/"),
      Close_Date = dates$Close_Date,
      Page_Places = peopleadmin_page_places(page),
      stringsAsFactors = FALSE),
      parse_peopleadmin_posting_pay(page)[POSTED_PAY_COLUMNS])
  })
  dplyr::bind_rows(rows)
}

# The site's own link slug for a place ("Salt Lake City, UT" -> "salt-lake-city-ut"); measured on the 1,311 jobs in
# both the site's sitemap (2026-12-13) and the API (2026-12-14): every built link equals the sitemap's.
directemployers_slug <- function(x) {
  x <- gsub("[^a-z0-9]+", "-", tolower(ifelse(is.na(x), "", x)))
  gsub("^-+|-+$", "", x)
}

#' A DirectEmployers job's text as labeled fields
#'
#' The API's `description` is Markdown: each PeopleAdmin field is a line starting "**Label**", its value the rest of
#' that line and the lines up to the next label. Markdown escapes ("\\*Salary will be ...") are undone.
#' @param description One job's `description`.
#' @return A named character vector, label -> value (a repeated label keeps its first value).
#' @keywords internal
directemployers_fields <- function(description) {
  if (is.na(description) || !nzchar(description)) return(stats::setNames(character(0), character(0)))
  d <- gsub("[ \t\r]*\n[ \t\r\n]*", "\n", description)
  d <- gsub("\\\\([\\\\`*_{}\\[\\]()#+.!|-])", "\\1", d, perl = TRUE)
  parts <- strsplit(paste0("\n", d), "\n\\*\\*(?=[^*\n]{1,90}\\*\\*)", perl = TRUE)[[1]][-1]
  if (!length(parts)) return(stats::setNames(character(0), character(0)))
  label <- trimws(sub("(?s)^([^*\n]{1,90})\\*\\*.*$", "\\1", parts, perl = TRUE))
  value <- trimws(gsub("\\s+", " ", gsub("\\*\\*", "", sub("^[^*\n]{1,90}\\*\\*", "", parts, perl = TRUE))))
  keep <- !duplicated(label)
  stats::setNames(value[keep], label[keep])
}

# The fields as the label/value table rows the PeopleAdmin page parsers read (<tr><th>label</th><td>value</td></tr>).
directemployers_fields_html <- function(fields) {
  esc <- function(x) htmltools::htmlEscape(x)
  rows <- paste0("<tr><th>", esc(names(fields)), "</th><td>", esc(unname(fields)), "</td></tr>", collapse = "")
  paste0("<html><body><table>", rows, "</table></body></html>")
}
