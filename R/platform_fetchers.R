# The platform fetchers both states call: SchoolSpring (the list), TedK12,
# PeopleAdmin (the feed) and NEOGOV (the classic careers page, with each
# posting's own page for its dates). Moved from the MT and WY repos'
# direct_api_scrapers.R in phase 4 (2026-11-12), where each pair had drifted
# a few lines apart; the differences are settled here (NEWS.md, 0.11.0).
# A fix to one of these belongs here; the Claude auto-fix opens its PR on
# this repo when the broken scraper lives here.

# ---------------------------------------------------------------------------
# SchoolSpring / PowerSchool Unified Talent (K-12 districts)
# ---------------------------------------------------------------------------

#' SchoolSpring domain from a registry link
#'
#' The district's own SchoolSpring hostname, e.g. "crook1.schoolspring.com",
#' from its registry Job_Link ("https://crook1.schoolspring.com/"): the
#' `domain_name` [fetch_schoolspring_postings()] takes. Shared by the pipeline
#' and the drift check's live check, so both call the scraper the same way.
#' @param job_link The registry's Job_Link.
#' @return Character vector of SchoolSpring hostnames.
#' @export
schoolspring_domain <- function(job_link) sub("/$", "", sub("^https?://", "", job_link))

#' Fetch SchoolSpring postings
#'
#' The interactive site at a district's schoolspring.com domain sits behind
#' bot protection (Incapsula), but api.schoolspring.com, the host the site's
#' own React app calls, is not protected and takes the domain as a plain query
#' parameter. Paginated at `page_size` per page; keeps requesting pages until
#' one comes back short or empty.
#'
#' Returns Title, Location, Posted_Date, Posting_ID
#' ("schoolspring:<domain>:<job id>", the identity WY's K-12 history keys on;
#' MT builds its ids from the link and ignores it) and Link.
#' @param domain_name The district's SchoolSpring hostname, e.g.
#'   "laurel.schoolspring.com".
#' @param page_size Postings per request.
#' @param max_pages Stop after this many pages (with a warning): a board that
#'   repeats its last page would otherwise loop until the job's time limit.
#' @return Data frame of the district's postings: `Title`, `Location`, `Posted_Date`, `Posting_ID`, `Link`; zero rows when it lists none.
#' @export
fetch_schoolspring_postings <- function(domain_name, page_size = 50, max_pages = 40) {
  all_pages <- list()
  page <- 1
  repeat {
    resp <- edjobs_request("https://api.schoolspring.com/api/Jobs/GetPagedJobsWithSearch") %>%
      req_url_query(
        domainName = domain_name, keyword = "", location = "", category = "",
        gradelevel = "", jobtype = "", organization = "",
        page = page, size = page_size, sortDateAscending = "false"
      ) %>%
      perform_with_retry()

    page_df <- parse_schoolspring_json(resp_body_string(resp), domain_name)
    if (nrow(page_df) == 0) break
    if (repeats_seen_links(page_df$Link, all_pages)) break   # the board repeated a page

    all_pages[[length(all_pages) + 1]] <- page_df
    if (nrow(page_df) < page_size) break  # last page was partial -> no more pages
    if (page >= max_pages) { warn_page_cap("SchoolSpring", domain_name, max_pages); break }
    page <- page + 1
  }

  if (length(all_pages) == 0) return(schoolspring_empty())
  dplyr::bind_rows(all_pages)
}

schoolspring_empty <- function() {
  data.frame(Title = character(0), Location = character(0),
             Posted_Date = character(0), Posting_ID = character(0),
             Link = character(0), stringsAsFactors = FALSE)
}

#' Parse SchoolSpring JSON
#'
#' One page of the GetPagedJobsWithSearch response. SchoolSpring occasionally
#' exposes its own example vacancies ("Sample Certified Position") as active
#' records; they are placeholder text, not jobs a candidate can apply for, and
#' are dropped.
#' @param json_text The response body.
#' @param domain_name The district's SchoolSpring hostname (for the links and ids).
#' @keywords internal
parse_schoolspring_json <- function(json_text, domain_name) {
  parsed <- jsonlite::fromJSON(json_text, simplifyVector = TRUE)
  jobs <- parsed$value$jobsList

  if (is.null(jobs) || length(jobs) == 0 || nrow(jobs) == 0) return(schoolspring_empty())

  jobs <- jobs[!grepl("^Sample (Classified|Certified) Position$", jobs$title,
                      ignore.case = TRUE), , drop = FALSE]
  if (nrow(jobs) == 0) return(schoolspring_empty())

  data.frame(
    Title = jobs$title,
    Location = jobs$location,
    Posted_Date = substr(jobs$displayDate, 1, 10),
    Posting_ID = paste0("schoolspring:", tolower(domain_name), ":", jobs$jobId),
    Link = paste0("https://", domain_name, "/jobs/", jobs$jobId),
    stringsAsFactors = FALSE
  )
}

# ---------------------------------------------------------------------------
# TedK12 (PowerSchool's "Hire" applicant tracking system)
# ---------------------------------------------------------------------------

#' Fetch TedK12 postings
#'
#' TedK12 / PowerSchool Hire serves different content depending on the
#' request's User-Agent, not on whether a browser runs JavaScript: httr2's
#' default UA gets a near-empty modern app shell with zero job rows, while a
#' request that identifies as a real browser gets the classic job board with
#' real `<tr id="JobList_N">` rows. Confirmed 2026-08-06 by comparing a plain
#' fetch (3.7 KB shell) against a chromote-rendered page (112 KB, real rows)
#' for the same URL, then confirming a real browser UA alone reproduces the
#' rows. That explained the flaky ok/empty alternation the scrape log showed
#' for one URL across runs on the same day.
#' @param url The board URL, e.g. "https://goshen.tedk12.com/hire/index.aspx".
#' @return Data frame of the board's postings, as from `parse_tedk12_postings()`.
#' @export
fetch_tedk12_postings <- function(url) {
  resp <- edjobs_request(url) %>%
    
    perform_with_retry()
  parse_tedk12_postings(resp_body_string(resp), url)
}

#' Parse TedK12 postings
#'
#' Columns td 1..4 of each row are title / date / position / location. The
#' header row's title cell reads literally "Job Title" (its sortable-column
#' link text) and is dropped. Each row's url is the posting's own page
#' (ViewJob.aspx?JobID=<n>: a stable id, a page that says when the posting
#' closed, and the posted pay the list does not show); the board URL only
#' where a row has no such link.
#' @param html_text The board page.
#' @param url The board URL (base for relative links, fallback url).
#' @keywords internal
parse_tedk12_postings <- function(html_text, url) {
  empty <- data.frame(title = character(0), date_posted = character(0), position = character(0),
                      location = character(0), url = character(0), stringsAsFactors = FALSE)

  page <- rvest::read_html(html_text)
  rows <- rvest::html_elements(page, "tr")
  if (length(rows) == 0) return(empty)

  cell <- function(row, css) rvest::html_text(rvest::html_element(row, css), trim = TRUE)
  result <- dplyr::bind_rows(lapply(rows, function(row) {
    title_link <- rvest::html_element(row, "td:nth-child(1) a")
    href <- rvest::html_attr(title_link, "href")
    detail_url <- if (is.na(href) || !grepl("JobID=\\d+", href, ignore.case = TRUE)) url else xml2::url_absolute(href, url)
    data.frame(title = rvest::html_text(title_link, trim = TRUE),
               date_posted = cell(row, "td:nth-child(2)"),
               position = cell(row, "td:nth-child(3)"),
               location = cell(row, "td:nth-child(4)"),
               url = detail_url, stringsAsFactors = FALSE)
  }))
  if (nrow(result) == 0) return(empty)

  result <- result[!is.na(result$title) & nzchar(result$title) & result$title != "Job Title", , drop = FALSE]
  rownames(result) <- NULL
  result
}

# ---------------------------------------------------------------------------
# PeopleAdmin -- the institution's published Atom feed
# ---------------------------------------------------------------------------

#' Fetch PeopleAdmin postings from the Atom feed
#'
#' `feed_url` is the institution's own published feed, e.g.
#' "https://jobs.montana.edu/postings/search.atom" (every PeopleAdmin instance
#' checked publishes one at that path; "/postings/all_jobs" also answers).
#'
#' The feed carries no pay, so with `fetch_pay` each posting's own page is
#' read for it ([parse_peopleadmin_posting_pay()]): one request per posting,
#' spaced out. The same page gives the posting's dates
#' ([parse_peopleadmin_posting_dates()]); its open date replaces the feed's
#' `<published>`, which moves when a posting is re-published (11 of 16 MSU
#' Billings / Great Falls postings on 2026-11-04 opened earlier than
#' `<published>` said, one by two years). A failed page leaves only that
#' posting's pay and dates blank. The page also gives `Page_Places`
#' ([peopleadmin_page_places()]), the places it names, for
#' [place_he_postings()]; NA without `fetch_pay`. A page read in an earlier
#' run is carried forward from `records` while the posting stays in the feed
#' ([carry_posting_pages()], 0.198.0): only new postings' pages are requested.
#' @param feed_url The feed.
#' @param location_fallback Location for an entry with no `<author>`, or for
#'   every entry when `location_from_author` is FALSE.
#' @param fetch_pay Read each posting's page for pay and dates.
#' @param detail_delay Seconds between posting pages not read before.
#' @param first_delay Seconds between pages on the board's first read ([carry_posting_pages()]).
#' @param records Saved posting pages ([posting_records_path()]; `NA`: every page read, nothing saved).
#' @param location_from_author Use each entry's `<author><name>` (the
#'   department, e.g. "Facility Services") as its Location, falling back to
#'   `location_fallback` only where it is absent. MT's choice (its PeopleAdmin
#'   institutions are multi-department universities). FALSE gives every row
#'   `location_fallback`, WY's choice for its single-campus colleges.
#' @return Data frame of the feed's postings (`Title`, `Location`, `Posted_Date`, `Link`), with `Close_Date`, `Page_Places` and the posted pay columns when `fetch_pay` reads each posting's page.
#' @export
fetch_peopleadmin_atom <- function(feed_url, location_fallback = NA_character_, fetch_pay = TRUE, detail_delay = 2,
                                   location_from_author = TRUE, first_delay = 0.3, records = posting_records_path()) {
  resp <- edjobs_request(feed_url) %>% perform_with_retry()
  postings <- parse_peopleadmin_atom(resp_body_string(resp), location_fallback, location_from_author)
  if (!fetch_pay || nrow(postings) == 0) {
    postings <- ensure_posted_pay_columns(postings)
    postings$Close_Date <- rep(NA_character_, nrow(postings))
    postings$Page_Places <- rep(NA_character_, nrow(postings))
    return(postings)
  }
  # A page read in an earlier run is carried forward (posting_records.csv, carry_posting_pages(), 0.198.0).
  read_one <- function(link) {
    page <- tryCatch(resp_body_string(edjobs_request(link) %>% perform_with_retry()), error = function(e) NA_character_)
    # A 200 with no HTML ("Too Many Requests", an empty body) is a failed page like a request error: only this
    # posting's pay and dates stay blank. read_html() would otherwise error and fail the whole institution
    # (2026-11-17 review).
    if (is.na(page) || !grepl("<", page, fixed = TRUE)) return(NULL)
    dates <- parse_peopleadmin_posting_dates(page)
    cbind(data.frame(Posted_Date = dates$Open_Date, Close_Date = dates$Close_Date,
                     Page_Places = peopleadmin_page_places(page), stringsAsFactors = FALSE),
          parse_peopleadmin_posting_pay(page)[POSTED_PAY_COLUMNS])
  }
  prefix <- paste0("peopleadmin:", feed_url, "|")
  got <- carry_posting_pages(paste0(prefix, postings$Link), postings$Link, prefix, read_one, "PeopleAdmin",
                             new_delay = detail_delay, first_delay = first_delay, records = records)
  postings$Posted_Date <- dplyr::coalesce(got$Posted_Date, as.character(postings$Posted_Date))
  postings$Close_Date <- got$Close_Date
  # Places the page names (edjobs 0.34.0), for place_he_postings(): MSU's departments and WY's fixed campus labels
  # don't say where a job is, but some pages do ("This position is located in Joliet, Montana").
  postings$Page_Places <- got$Page_Places
  cbind(postings, got[POSTED_PAY_COLUMNS])
}

#' Parse a PeopleAdmin Atom feed
#' @inheritParams fetch_peopleadmin_atom
#' @param xml_text The feed body.
#' @keywords internal
parse_peopleadmin_atom <- function(xml_text, location_fallback = NA_character_, location_from_author = TRUE) {
  doc <- xml2::read_xml(xml_text)
  ns <- c(a = "http://www.w3.org/2005/Atom")
  entries <- xml2::xml_find_all(doc, "//a:entry", ns)

  if (length(entries) == 0) {
    return(data.frame(Title = character(0), Location = character(0),
                      Posted_Date = character(0), Link = character(0),
                      stringsAsFactors = FALSE))
  }

  titles <- xml2::xml_text(xml2::xml_find_first(entries, "a:title", ns))
  links <- xml2::xml_attr(xml2::xml_find_first(entries, "a:link", ns), "href")
  published <- xml2::xml_text(xml2::xml_find_first(entries, "a:published", ns))
  posted_date <- as.Date(substr(published, 1, 10))

  locations <- rep(location_fallback, length(entries))
  if (location_from_author) {
    authors <- xml2::xml_text(xml2::xml_find_first(entries, "a:author/a:name", ns))
    # xml_find_first() gives "" (not NA) when the element is absent.
    authors[!nzchar(authors)] <- NA_character_
    locations <- ifelse(is.na(authors), location_fallback, authors)
  }

  data.frame(
    Title = titles,
    Location = locations,
    Posted_Date = as.character(posted_date),
    Link = links,
    stringsAsFactors = FALSE
  )
}

# ---------------------------------------------------------------------------
# NEOGOV -- the classic careers page (schooljobs.com / governmentjobs.com)
# ---------------------------------------------------------------------------

#' `NEOGOV_BASE`
#'
#' The domain every NEOGOV request starts from. NEOGOV answers for any agency
#' on either of its domains and 301-redirects to the agency's own (cwc to
#' schooljobs.com, lcccwy to governmentjobs.com; measured 2026-11-12), so a
#' registry needs only the agency slug. Links are built on the domain the
#' redirect lands on, so an agency's posting URLs stay what they have always
#' been.
#' @keywords internal
NEOGOV_BASE <- "https://www.schooljobs.com"

#' The domain an agency's NEOGOV careers page lives on
#'
#' schooljobs.com sends an agency that moved to governmentjobs.com there, but since 2026-12-10 its redirect of the
#' list fragment (`/careers/home/index?agency=...`) drops the query string, and governmentjobs.com answers the bare
#' address with HTTP 400 (Ogden-Weber Technical College `otech`, LCCC `lcccwy`). The careers page itself
#' (`/careers/<slug>`) still redirects whole, so its landing domain is where the list is read.
#' @param agency_slug The agency's slug.
#' @return "https://www.schooljobs.com" or "https://www.governmentjobs.com" (the landing scheme and host);
#'   [NEOGOV_BASE] if the page can't be read.
#' @keywords internal
neogov_agency_base <- function(agency_slug) {
  resp <- tryCatch(perform_with_retry(edjobs_request(paste0(NEOGOV_BASE, "/careers/", agency_slug))), error = function(e) NULL)
  if (is.null(resp)) return(NEOGOV_BASE)
  base <- sub("^(https?://[^/]+).*$", "\\1", httr2::resp_url(resp))
  if (grepl("^https?://", base)) base else NEOGOV_BASE
}

#' Fetch NEOGOV postings
#'
#' The job list of one NEOGOV agency, read from the classic careers page's own
#' AJAX fragment (`/careers/home/index?agency=<slug>`), which the page's
#' JavaScript calls; the `X-Requested-With: XMLHttpRequest` header is what
#' makes the server return the fragment instead of an empty page shell (found
#' by tracing the page's network traffic). Paginated at 10 cards per page with
#' no total count, so this reads pages until one has no cards. The list drops
#' a posting when it closes, which NEOGOV's optional "Attract" sites do not:
#' measured 2026-11-12, every posting only an Attract site listed had closed
#' months earlier, so Attract is not read.
#'
#' Each card gives the title, campus or city, the board's pay line
#' ([parse_neogov_card_pay()]) and, on some agencies, a relative date
#' ("Posted 2 weeks ago"). With `details`, each posting's own page is read
#' for its exact posted date and closing date
#' ([fetch_neogov_posting_details()]): one request per posting. Posted_Date is
#' then the exact date where the page gave one and the card's text otherwise;
#' Close_Date is the stated closing date or NA ("Continuous", "until filled").
#' A page read in an earlier run is carried forward from `records` while the
#' posting stays listed ([carry_posting_pages()], 0.198.0).
#' @param agency_slug The agency's short code from its careers URL
#'   (schooljobs.com/careers/<slug>): "cwc", "ummissoula".
#' @param details Read each posting's page for its dates.
#' @param detail_delay Seconds between posting pages not read before.
#' @param max_pages Stop after this many list pages (with a warning).
#' @param first_delay Seconds between pages on the board's first read ([carry_posting_pages()]).
#' @param records Saved posting pages ([posting_records_path()]; `NA`: every page read, nothing saved).
#' @return Title, Location, Posted_Date, Link, the `POSTED_PAY_COLUMNS`, Close_Date.
#' @export
fetch_neogov_postings <- function(agency_slug, details = TRUE, detail_delay = 2, max_pages = 40, first_delay = 0.3,
                                  records = posting_records_path()) {
  if (grepl("^https?://", agency_slug)) {
    stop("fetch_neogov_postings() takes the agency slug ('cwc'), not a domain: NEOGOV redirects to the agency's own domain")
  }
  base <- neogov_agency_base(agency_slug)
  all_pages <- list()
  page <- 1
  repeat {
    resp <- edjobs_request(paste0(base, "/careers/home/index")) %>%
      req_url_query(agency = agency_slug, sort = "PositionTitle", isDescendingSort = "false", page = page) %>%
      req_headers(`X-Requested-With` = "XMLHttpRequest") %>%
      perform_with_retry()
    # The domain the redirect landed on (governmentjobs.com for some agencies).
    base_domain <- sub("^(https?://[^/]+).*$", "\\1", httr2::resp_url(resp))
    if (!grepl("^https?://", base_domain)) base_domain <- NEOGOV_BASE

    page_result <- parse_neogov_html(resp_body_string(resp), base_domain)
    if (nrow(page_result) == 0) break
    if (repeats_seen_links(page_result$Link, all_pages)) break   # the board repeated a page

    all_pages[[length(all_pages) + 1]] <- page_result
    if (page >= max_pages) { warn_page_cap("NEOGOV", agency_slug, max_pages); break }
    page <- page + 1
  }

  if (length(all_pages) == 0) {
    out <- neogov_empty()
    out$Close_Date <- character(0)
    return(out)
  }
  postings <- dplyr::bind_rows(all_pages)
  # No warning when no posting has a Location: some agencies' cards never show
  # one (Utah's otech, utahtech, uvu). A board that loses the Locations it used
  # to carry is flagged by the weekly drift check against its own archives
  # (build_location_coverage_report_markdown(), 0.152.0).
  postings$Close_Date <- rep(NA_character_, nrow(postings))
  if (!details) return(postings)

  found <- fetch_neogov_posting_details(postings$Link, delay = detail_delay, first_delay = first_delay,
                                       prefix = paste0("neogov:", agency_slug, ":"), records = records)
  postings$Posted_Date <- dplyr::coalesce(found$Posted_Date, as.character(postings$Posted_Date))
  postings$Close_Date <- found$Close_Date
  postings
}

# TRUE when a page brings no link not already seen (a board repeating its last
# page instead of returning an empty one).
repeats_seen_links <- function(links, pages) {
  links <- links[!is.na(links)]
  length(pages) > 0 && length(links) > 0 && all(links %in% unlist(lapply(pages, `[[`, "Link")))
}

warn_page_cap <- function(platform, board, max_pages) {
  warning(platform, " board '", board, "': stopped at ", max_pages, " pages; raise max_pages if it really has more",
          call. = FALSE)
}

neogov_empty <- function() {
  ensure_posted_pay_columns(
    data.frame(Title = character(0), Location = character(0),
               Posted_Date = character(0), Link = character(0),
               stringsAsFactors = FALSE))
}

#' Parse a NEOGOV job-list fragment
#'
#' The fragment renders each job twice: in a card `<ul>` (with location and
#' date) and again in a plain `<table>` (title only), both present regardless
#' of viewport. Only the card container is read. Pay is matched to each card
#' by job id (the number in its /jobs/<id>/ link), not by position; if the
#' pay cannot be read the postings still come through with NA pay.
#' @param html_text The fragment.
#' @param base_domain The domain the links are built on.
#' @return Data frame with one row per job card: `Title`, `Location`, `Posted_Date`, `Link` and the posted pay columns.
#' @export
parse_neogov_html <- function(html_text, base_domain) {
  soup <- rvest::read_html(html_text)
  container <- rvest::html_elements(soup, "ul.job-listing-container")
  cards <- rvest::html_elements(container, "li.list-item")
  cards <- cards[vapply(cards, function(card) length(rvest::html_elements(card, ".item-details-link")) > 0, logical(1))]
  if (length(cards) == 0) return(neogov_empty())

  # Every field is read inside its own card, so a card that lacks one gives NA
  # for that card only (matching by position across the page would shift or
  # blank every card after it).
  link_nodes <- rvest::html_element(cards, ".item-details-link")
  titles <- rvest::html_text2(link_nodes)
  links <- xml2::url_absolute(rvest::html_attr(link_nodes, "href"), base_domain)
  locations <- vapply(cards, neogov_card_location, character(1))
  posted_dates <- rvest::html_text2(rvest::html_element(cards, ".list-entry-starts span"))

  pay <- tryCatch(parse_neogov_card_pay(html_text), error = function(e) {
    message("NEOGOV card pay could not be read: ", conditionMessage(e))
    ensure_posted_pay_columns(data.frame(Job_ID = character(0), stringsAsFactors = FALSE))
  })
  idx <- match(neogov_job_id(links), pay$Job_ID)

  cbind(data.frame(Title = titles, Location = locations, Posted_Date = posted_dates,
                   Link = links, stringsAsFactors = FALSE),
        pay[idx, POSTED_PAY_COLUMNS, drop = FALSE], row.names = NULL)
}

#' The campus or city line of one NEOGOV card
#'
#' A card's `.list-meta` lines are, in order: the location, the pay line
#' ("Full-Time - $21.00 Hourly", or just the pay type: "Adjunct"), then
#' labelled lines ("Category: ...", "Department: ...", "Division: ..."). The
#' location is the first line only when it is not one of the others: it has
#' no class, no "Label:" prefix, no "$" and no nested `<span>` (the pay
#' line's separator). When a card has a single unlabelled line it is taken
#' as the location only if it does not look like pay. Measured 2026-11-12 on
#' every card in the fixtures (four agencies): all have the location first.
#' @param card One `li.list-item` node.
#' @return The location, or NA.
#' @noRd
neogov_card_location <- function(card) {
  lines <- rvest::html_elements(card, ".list-meta > li")
  if (length(lines) == 0) return(NA_character_)
  text <- trimws(rvest::html_text2(lines))
  plain <- is.na(rvest::html_attr(lines, "class")) & !grepl("^[A-Za-z ]+:", text) & nzchar(text)
  if (!plain[1]) return(NA_character_)
  has_span <- vapply(lines, function(l) length(rvest::html_elements(l, "span")) > 0, logical(1))
  looks_like_pay <- has_span[1] || grepl("$", text[1], fixed = TRUE)
  if (looks_like_pay) return(NA_character_)
  text[1]
}

#' NEOGOV job id from a posting link
#'
#' The number in /careers/<agency>/jobs/<id>/...: the posting's identity on
#' both NEOGOV domains, its Attract sites and its own page.
#' @param url Posting links.
#' @keywords internal
neogov_job_id <- function(url) sub("^.*/jobs/([0-9]+).*$", "\\1", url)

#' Fetch NEOGOV posting details
#'
#' Each posting's own page, for what the list does not give: the exact posted
#' date and the closing date. Both are in the page's schema.org JobPosting
#' block ([parse_jobposting_jsonld()]): `datePosted` on every page measured
#' (142 of 142 across five colleges, 2026-11-12), `validThrough` when the
#' posting has a closing date (25 of 142; the rest are continuous or open
#' until filled). A page that cannot be read or has no block gives NA for that
#' posting; the postings themselves are unaffected.
#' @param links Posting links.
#' @param delay,first_delay Seconds between pages not read before, and on the board's first read.
#' @param prefix The board's `Posting_ID` prefix (`"neogov:<agency>:"`; the id is the job id).
#' @param records Saved posting pages (`NA`: every page read, nothing saved).
#' @return One row per link: Link, Posted_Date, Close_Date (YYYY-MM-DD or NA).
#' @keywords internal
fetch_neogov_posting_details <- function(links, delay = 2, first_delay = 0.3, prefix = "neogov:", records = NA_character_) {
  read_one <- function(link) {
    page <- tryCatch(resp_body_string(edjobs_request(link) %>% perform_with_retry()),
                     error = function(e) NA_character_)
    if (is.na(page) || !grepl("<", page, fixed = TRUE)) return(NULL)
    one <- tryCatch(parse_neogov_posting_page(page), error = function(e) {
      message("NEOGOV posting page could not be read (", link, "): ", conditionMessage(e))
      NULL
    })
    # Every real page measured has datePosted (142 of 142); one without it is not saved, so it is read again next run.
    if (is.null(one) || is.na(one$Posted_Date)) NULL else one
  }
  ids <- if (length(links)) paste0(prefix, neogov_job_id(links)) else character(0)
  got <- carry_posting_pages(ids, links, prefix, read_one, "NEOGOV",
                             new_delay = delay, first_delay = first_delay, records = records)
  rows <- if (length(links)) list(got[c("Posted_Date", "Close_Date")]) else list()
  out <- if (length(rows) == 0) data.frame(Posted_Date = character(0), Close_Date = character(0), stringsAsFactors = FALSE) else dplyr::bind_rows(rows)
  failed <- sum(is.na(out$Posted_Date))
  if (failed > 0) message("NEOGOV posting pages without a posted date: ", failed, " of ", length(links))
  cbind(data.frame(Link = as.character(links), stringsAsFactors = FALSE), out)
}

#' Parse a NEOGOV posting page
#'
#' The posted and closing dates from the page's JobPosting block.
#' @param html_text The page, or NA.
#' @return One row: Posted_Date, Close_Date.
#' @keywords internal
parse_neogov_posting_page <- function(html_text) {
  j <- parse_jobposting_jsonld(html_text)
  data.frame(Posted_Date = j$Date_Posted, Close_Date = j$Valid_Through, stringsAsFactors = FALSE)
}

#' Parse a page's schema.org JobPosting block
#'
#' Many job boards (NEOGOV among them) embed a JSON-LD `<script
#' type="application/ld+json">` block of `@type` JobPosting, the structured
#' data search engines read. This returns its fields in the dashboards' terms:
#' Title, Date_Posted and Valid_Through (YYYY-MM-DD), Organization, Locality
#' and Region (the address), Pay_Min / Pay_Max / Pay_Unit from `baseSalary`
#' (unit "hour", "year", ... from `unitText`; a 0-0 range means none stated
#' and is NA) and Employment_Type. A page with no such block, or one that
#' cannot be parsed, gives a row of NA. The first JobPosting block is read if
#' a page has several (or a block that is an array of them).
#' @param html_text The page, or NA.
#' @return One-row data frame of the posting's fields (dates, location, pay) in the dashboards' terms; all NA when the page has no JobPosting block.
#' @export
parse_jobposting_jsonld <- function(html_text) {
  none <- jobposting_none()
  for (j in jobposting_blocks(html_text)) {
    # One odd block gives NA for that page, never an error for the board.
    row <- tryCatch(jobposting_row(j), error = function(e) {
      message("JobPosting block could not be read: ", conditionMessage(e))
      NULL
    })
    if (!is.null(row)) return(row)
  }
  none
}

# Every JobPosting object in a page's JSON-LD blocks, in page order (one per block: jobposting_find()).
jobposting_blocks <- function(html_text) {
  if (is.null(html_text) || length(html_text) != 1 || is.na(html_text)) return(list())
  blocks <- tryCatch(rvest::html_text(rvest::html_elements(rvest::read_html(html_text), "script[type='application/ld+json']")),
                     error = function(e) character(0))
  out <- list()
  for (b in blocks) {
    j <- tryCatch(jsonlite::fromJSON(b, simplifyVector = FALSE), error = function(e) NULL)
    # Trakstar writes the description's line breaks raw inside the JSON string, which strict JSON forbids
    # (St. Labre's board, 2026-11-23: every posting page). Read as spaces, the block parses.
    if (is.null(j)) j <- tryCatch(jsonlite::fromJSON(gsub("[\r\n\t]", " ", b), simplifyVector = FALSE),
                                  error = function(e) NULL)
    j <- jobposting_find(j)
    if (!is.null(j)) out[[length(out) + 1]] <- j
  }
  out
}

jobposting_none <- function() {
  data.frame(Title = NA_character_, Date_Posted = NA_character_, Valid_Through = NA_character_,
             Organization = NA_character_, Locality = NA_character_, Region = NA_character_,
             Pay_Min = NA_real_, Pay_Max = NA_real_, Pay_Unit = NA_character_,
             Employment_Type = NA_character_, stringsAsFactors = FALSE)
}

# The first JobPosting in a parsed block: the block itself, an array of
# objects, or an "@graph" list. "@type" may be a string or an array.
jobposting_find <- function(j) {
  is_jp <- function(x) is.list(x) && !is.null(names(x)) && "JobPosting" %in% unlist(x[["@type"]])
  if (is.null(j) || !is.list(j)) return(NULL)
  if (is_jp(j)) return(j)
  cand <- if (!is.null(names(j)) && is.list(j[["@graph"]])) j[["@graph"]] else if (is.null(names(j))) j else list()
  for (x in cand) if (is_jp(x)) return(x)
  NULL
}

# A named field of x, or NULL when x is not an object (a string, a number):
# schema.org lets most properties be either text or a nested object.
jp_get <- function(x, name) if (is.list(x) && !is.null(names(x))) x[[name]] else NULL

# x itself if it is an object; its first element if it is an array of them.
jp_obj <- function(x) {
  if (is.list(x) && is.null(names(x)) && length(x) > 0) x <- x[[1]]
  x
}

jp_chr <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_character_)
  if (is.list(x)) x <- x[[1]]
  if (is.null(x) || length(x) == 0 || is.list(x)) return(NA_character_)
  as.character(x[[1]])
}

jp_num <- function(x) {
  x <- jp_chr(x)
  if (is.na(x)) NA_real_ else suppressWarnings(as.numeric(gsub("[$,]", "", x)))
}

# A JSON-LD date as an ISO day. Plain "2026-11-01" as is; a date-time with a
# zone ("2026-11-02T06:59:00Z", "...-07:00") as the day in the state's time zone
# (`state_timezone()`), so a midnight-local deadline doesn't land a day late; a date-time
# with no zone, its date part. Anything else (11/01/2026, 20261101) is NA, not
# passed on as a date.
jsonld_day <- function(x, tz = state_timezone()) {
  x <- trimws(jp_chr(x))
  if (is.na(x) || !grepl("^\\d{4}-\\d{2}-\\d{2}", x)) return(NA_character_)
  d <- substr(x, 1, 10)
  if (is.na(as.Date(d, format = "%Y-%m-%d", optional = TRUE))) return(NA_character_)
  zone <- regmatches(x, regexpr("(Z|[+-]\\d{2}:?\\d{2})$", x))
  if (!grepl("T\\d{2}:\\d{2}", x) || length(zone) == 0) return(d)
  clock <- sub("^.{10}T(\\d{2}:\\d{2}(:\\d{2})?).*$", "\\1", x)
  if (nchar(clock) == 5) clock <- paste0(clock, ":00")
  utc <- as.POSIXct(paste(d, clock), format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  if (zone != "Z") {
    sgn <- if (startsWith(zone, "-")) -1 else 1
    hm <- as.integer(c(substr(gsub(":", "", zone), 2, 3), substr(gsub(":", "", zone), 4, 5)))
    utc <- utc - sgn * (hm[1] * 3600 + hm[2] * 60)
  }
  if (is.na(utc)) return(d)
  format(utc, "%Y-%m-%d", tz = tz)
}

jobposting_row <- function(j) {
  day <- jsonld_day
  # baseSalary: a MonetaryAmount whose value is a QuantitativeValue
  # ({minValue, maxValue, unitText}) or a bare number; or a bare number itself.
  base <- jp_obj(j$baseSalary)
  sal <- if (is.list(base)) jp_obj(base$value) else base
  if (is.list(sal)) {
    pay_min <- jp_num(sal$minValue %||% sal$value); pay_max <- jp_num(sal$maxValue %||% sal$value)
    unit <- jp_chr(sal$unitText %||% jp_get(base, "unitText"))
  } else {
    pay_min <- pay_max <- jp_num(sal)
    unit <- jp_chr(jp_get(base, "unitText"))
  }
  if (!is.na(pay_min) && !is.na(pay_max) && pay_min == 0 && pay_max == 0) pay_min <- pay_max <- NA_real_
  unit <- if (is.na(unit)) NA_character_ else c(HOUR = "hour", HOURLY = "hour", DAY = "day", DAILY = "day", WEEK = "week", WEEKLY = "week", MONTH = "month",
                                              MONTHLY = "month", YEAR = "year", YEARLY = "year", ANNUAL = "year", ANNUALLY = "year")[toupper(unit)]
  if (is.na(pay_min) && is.na(pay_max)) unit <- NA_character_
  org <- j$hiringOrganization
  org <- if (is.list(org)) jp_get(jp_obj(org), "name") else org
  # An address given as one string ("Missoula, MT") has no parts to split
  # reliably, so Locality and Region are NA for it.
  addr <- jp_obj(jp_get(jp_obj(j$jobLocation), "address"))
  emp <- j$employmentType
  data.frame(
    Title = jp_chr(j$title), Date_Posted = day(j$datePosted), Valid_Through = day(j$validThrough),
    Organization = jp_chr(org), Locality = jp_chr(jp_get(addr, "addressLocality")), Region = jp_chr(jp_get(addr, "addressRegion")),
    Pay_Min = pay_min, Pay_Max = pay_max, Pay_Unit = unname(unit),
    Employment_Type = if (is.null(emp)) NA_character_ else paste(unlist(emp), collapse = ","),
    stringsAsFactors = FALSE)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# ---------------------------------------------------------------------------
# Boards shared by several institutions
# ---------------------------------------------------------------------------

#' Assign postings on a shared board to the institutions it covers
#'
#' Some boards carry several institutions' postings: the University of
#' Montana's NEOGOV agency also lists Helena College, Missoula College and UM
#' Western. The registry says so as data: each covered institution has its
#' own row with `Platform` "SharesBoard", the board's slug in `board_col`,
#' and in `pattern_col` a regular expression matched against each posting's
#' Location (the board's campus name: "^Helena College"). A posting whose
#' Location matches gets that row's Institution; the rest keep theirs (the
#' board owner's). Rows are applied in registry order, later rows winning.
#' A third state's shared board is then a registry row, not code.
#' @param postings The board's postings, with Location and Institution.
#' @param board The board's slug (the value `board_col` holds).
#' @param registry The HE registry.
#' @param board_col,pattern_col,platform,location_col Registry and posting columns.
#' @return `postings` with `Institution` set from the registry's location patterns for the institutions sharing the board.
#' @export
assign_shared_board_institutions <- function(postings, board, registry, board_col = "Feed_URL",
                                             pattern_col = "Location_Pattern", platform = "SharesBoard",
                                             location_col = "Location") {
  if (nrow(postings) == 0 || !pattern_col %in% names(registry)) return(postings)
  pat <- registry[[pattern_col]]
  rows <- registry[registry$Platform == platform & registry[[board_col]] == board & !is.na(pat) & nzchar(pat), , drop = FALSE]
  loc <- as.character(postings[[location_col]])
  for (i in seq_len(nrow(rows))) {
    hit <- grepl(rows[[pattern_col]][i], loc)
    hit[is.na(hit)] <- FALSE
    postings$Institution[hit] <- rows$Institution[i]
  }
  postings
}

# ---------------------------------------------------------------------------
# Red Rover Hiring (jobs.redroverk12.com) -- the unauthenticated GraphQL API
# the board's own Next.js app calls. Moved from WY in 0.14.0; MT read the
# same boards by rendering them in Chrome until then, which gave a per-posting
# link to only some postings (Columbia Falls: 8 of 23 on 2026-11-10).
# ---------------------------------------------------------------------------

#' A Red Rover board's org slug, from its URL
#'
#' `https://jobs.redroverk12.com/org/jcsd1` -> `"jcsd1"`. The slug is what the
#' board's links carry; the API wants the numeric org ID instead, which is not
#' derivable from the slug (the board page carries it: `"orgId":"4161"` for
#' `sd659912`; some boards use the ID as their slug).
#' @param job_link The board URL.
#' @return Character vector of org slugs.
#' @export
redrover_org_slug <- function(job_link) sub(".*/org/([^/?]+).*", "\\1", job_link, ignore.case = TRUE)

#' Standing application forms a Red Rover board lists as openings
#'
#' Excluded by [parse_redrover_json()] (St. Ignatius, MT, lists two).
#' @keywords internal
REDROVER_PLACEHOLDER_TITLES <- c("Classified Application", "Certified Application", "Volunteer Application")

# Red Rover's own pay types, mapped to Pay_Unit. The labels are the ones the
# job board itself prints ("per unit" is how it shows a STIPEND, e.g. a
# coaching season). The board hides pay when minPay is empty or the type is
# UNKNOWN ("per period"), so those stay NA here too.
REDROVER_PAY_UNITS <- c(HOURLY = "hour", DAILY = "day", SALARIED = "year", STIPEND = "stipend")
REDROVER_PAY_LABELS <- c(HOURLY = "per hour", DAILY = "per day", SALARIED = "per year", STIPEND = "per unit")

redrover_pay_columns <- function(n, pay_type, min_pay, max_pay) {
  lo <- suppressWarnings(as.numeric(if (is.null(min_pay)) rep(NA, n) else min_pay))
  hi <- suppressWarnings(as.numeric(if (is.null(max_pay)) rep(NA, n) else max_pay))
  type <- if (is.null(pay_type)) rep(NA_character_, n) else as.character(pay_type)
  stated <- !is.na(lo) & lo > 0 & !is.na(type) & type %in% names(REDROVER_PAY_UNITS)
  hi <- ifelse(stated & (is.na(hi) | hi < lo), lo, hi)
  money <- function(x) paste0("$", formatC(x, format = "f", digits = 2, big.mark = ","))
  data.frame(
    Pay_Min = ifelse(stated, lo, NA_real_),
    Pay_Max = ifelse(stated, hi, NA_real_),
    Pay_Unit = ifelse(stated, unname(REDROVER_PAY_UNITS[type]), NA_character_),
    Pay_Text = ifelse(stated, paste(ifelse(hi > lo, paste(money(lo), "-", money(hi)), money(lo)),
                                    unname(REDROVER_PAY_LABELS[type])), NA_character_),
    stringsAsFactors = FALSE
  )
}

#' Fetch a Red Rover board's postings
#'
#' @param org_id The board's numeric organization ID (see [redrover_org_slug()]).
#' @param org_slug The slug its links carry, for each posting's link and ID.
#' @return Data frame of the board's postings, as from `parse_redrover_json()`.
#' @export
fetch_redrover_postings <- function(org_id, org_slug) {
  query <- 'query GetJobPostings($search: JobPostingSearchInput!) {
  jobSeekerSiteUnauthenticated {
    jobPostingSearch(search: $search) {
      results {
        id
        name
        organizationName
        location { name }
        activePublicOnDateUtc
        payTypeId
        minPay
        maxPay
      }
    }
  }
}'
  resp <- edjobs_request("https://api.redroverk12.com/graphql") %>%
    httr2::req_headers(`Content-Type` = "application/json") %>%
    httr2::req_body_json(list(
      operationName = "GetJobPostings",
      variables = list(search = list(orgId = as.character(org_id), searchTerm = "", locationIds = list(),
                                     jobPostingCategoryIds = list())),
      query = query
    )) %>%
    perform_with_retry()
  parse_redrover_json(resp_body_string(resp), org_slug)
}

#' Parse a Red Rover GraphQL response
#'
#' One row per posting: Title, Location, Posted_Date, Posting_ID
#' (`redrover:<slug>:<id>`), Link (the posting's own page) and posted pay.
#' Standing application forms ([REDROVER_PLACEHOLDER_TITLES]) are dropped.
#' @param json_text The response body.
#' @param org_slug The board's slug.
#' @return Data frame with one row per posting: `Title`, `Location`, `Posted_Date`, `Posting_ID`, `Link` and the posted pay columns; standing application forms dropped.
#' @export
parse_redrover_json <- function(json_text, org_slug) {
  empty <- data.frame(Title = character(0), Location = character(0), Posted_Date = character(0),
                      Posting_ID = character(0), Link = character(0), Pay_Min = numeric(0), Pay_Max = numeric(0),
                      Pay_Unit = character(0), Pay_Text = character(0), stringsAsFactors = FALSE)
  parsed <- jsonlite::fromJSON(json_text, simplifyVector = TRUE)
  results <- parsed$data$jobSeekerSiteUnauthenticated$jobPostingSearch$results
  if (is.null(results) || length(results) == 0 || nrow(results) == 0) return(empty)
  results <- results[!trimws(results$name) %in% REDROVER_PLACEHOLDER_TITLES, , drop = FALSE]
  if (nrow(results) == 0) return(empty)

  out <- cbind(
    data.frame(
      Title = results$name,
      # When every result's location is null, jsonlite gives an NA vector, not a data frame (2026-11-17 review).
      Location = if (is.data.frame(results$location)) results$location$name else rep(NA_character_, nrow(results)),
      Posted_Date = substr(results$activePublicOnDateUtc, 1, 10),
      Posting_ID = paste0("redrover:", tolower(org_slug), ":", results$id),
      Link = paste0("https://jobs.redroverk12.com/org/", org_slug, "/opening/", results$id),
      stringsAsFactors = FALSE
    ),
    redrover_pay_columns(nrow(results), results$payTypeId, results$minPay, results$maxPay)
  )
  rownames(out) <- NULL
  out
}

# ---------------------------------------------------------------------------
# Tyler Portico / Tyler Employee Access (K-12 districts)
# ---------------------------------------------------------------------------

# Tyler publishes no API documentation. The endpoint was found by reading the tenant's own Angular bundle
# (main.*.js under .../tess/citizen/): getOpenPositions() calls `${BaseJobBoardHref}/Positions` with
# BaseJobBoardHref == "api", unauthenticated, and gets every open posting as one JSON array (no pagination).
# A posting's link (<base>/jobs/job-list/<id>) was confirmed by driving the real app in headless Chrome and
# reading window.location.href after a click: the route is bound in JS, not a plain <a href>.
# MT's tylerportico.com tenants 301-redirect to <tenant>.employeeaccess.tylerapp.com/resident (seen 2026-11-29);
# links are still built from the registry's host so existing Posting_IDs stay the same.

tylerportico_base_url <- function(tenant_subdomain, board_url = NULL) {
  url <- if (length(board_url) == 1 && !is.na(board_url)) trimws(as.character(board_url)) else ""
  if (nzchar(url) && grepl("^https?://[a-z0-9-]+\\.(?:tylerportico\\.com|employeeaccess\\.tylerapp\\.com)/",
                           url, ignore.case = TRUE, perl = TRUE)) {
    return(sub("/jobs(/.*)?$", "", sub("/+$", "", url)))
  }
  paste0("https://", tenant_subdomain, ".tylerportico.com/tess/citizen")
}

#' Fetch a Tyler Portico / Employee Access board's postings
#'
#' Calls the Angular job-board service's unauthenticated `/api/Positions` endpoint (no pagination; returns every
#' open posting as one JSON array). Accepts either the legacy `*.tylerportico.com/tess/citizen` host or the newer
#' `*.employeeaccess.tylerapp.com/resident` host via `board_url`, defaulting to `*.tylerportico.com/tess/citizen`
#' when `board_url` is omitted (which redirects to `employeeaccess.tylerapp.com` on migrated tenants while keeping
#' existing posting link prefixes).
#' @param tenant_subdomain Subdomain before `.tylerportico.com` / `.employeeaccess.tylerapp.com`
#'   (e.g. `"kalispellpublicschoolsmt"`).
#' @param institution_name District name used as a `Location` fallback when `locationDescription` is blank.
#' @param board_url Optional board URL (`Job_Link`); when it names a `tylerportico.com` or
#'   `employeeaccess.tylerapp.com` host, its base path is used for the API call and reconstructed posting links.
#' @return Data frame of postings, as from [parse_tylerportico_positions()].
#' @export
fetch_tylerportico_postings <- function(tenant_subdomain, institution_name, board_url = NULL) {
  base_url <- tylerportico_base_url(tenant_subdomain, board_url)
  resp <- edjobs_request(paste0(base_url, "/api/Positions")) %>% perform_with_retry()
  parse_tylerportico_positions(resp_body_string(resp), institution_name, base_url)
}

#' Parse a Tyler Portico `/api/Positions` JSON response
#'
#' Extracts `Title`, `Location` (falling back to `institution_name` when `locationDescription` is blank),
#' `Posted_Date`, `Link` (`<base_url>/jobs/job-list/<id>`), `Job_Code`, `Close_Date` (through
#' [tylerportico_close_date()]), and posted pay (`Pay_Min`, `Pay_Max`, `Pay_Unit`, `Pay_Text` from `salaryRange` via
#' [extract_posted_pay()]).
#' @param json_text Response body from `/api/Positions`.
#' @param institution_name District name fallback for blank `locationDescription`.
#' @param base_url Board base URL (without trailing `/api/Positions`), used to build each posting's `Link`.
#' @param fetched Date the board was fetched, used by [tylerportico_close_date()] to drop placeholder end dates.
#' @return Data frame with columns `Title`, `Location`, `Posted_Date`, `Link`, `Job_Code`, `Close_Date`, and
#'   [POSTED_PAY_COLUMNS].
#' @export
parse_tylerportico_positions <- function(json_text, institution_name, base_url, fetched = Sys.Date()) {
  empty <- data.frame(Title = character(0), Location = character(0),
                      Posted_Date = character(0), Link = character(0), Job_Code = character(0),
                      Close_Date = character(0), Pay_Min = numeric(0), Pay_Max = numeric(0),
                      Pay_Unit = character(0), Pay_Text = character(0), stringsAsFactors = FALSE)

  positions <- jsonlite::fromJSON(json_text, simplifyVector = TRUE)
  if (length(positions) == 0 || nrow(positions) == 0) return(empty)

  # Kalispell returns locationDescription: null on every posting (49 checked 2026-08-06), so the district name
  # is the fallback; a tenant that fills it (a school name) keeps its own.
  locations <- as.character(positions$locationDescription)
  locations[is.na(locations)] <- ""
  locations <- ifelse(nzchar(locations), locations, institution_name)

  salary_range <- if ("salaryRange" %in% names(positions)) as.character(positions$salaryRange) else rep(NA_character_, nrow(positions))
  pay <- extract_posted_pay(salary_range)

  out <- cbind(
    data.frame(
      Title = positions$title,
      Location = locations,
      Posted_Date = substr(positions$postingStartDate, 1, 10),
      Link = paste0(base_url, "/jobs/job-list/", positions$id),
      # The district's own job code ("JP491280 - 1271"); OPI descriptions of the same job quote it ("JP054494"),
      # an exact key for a statewide feed's matcher (MT's opi_matcher.R).
      Job_Code = if ("code" %in% names(positions)) as.character(positions$code) else NA_character_,
      Close_Date = tylerportico_close_date(positions$postingEndDate, fetched),
      stringsAsFactors = FALSE
    ),
    pay
  )
  rownames(out) <- NULL
  out
}

#' Filter Tyler Portico's one-year placeholder closing dates
#'
#' Tyler fills an open-ended posting's `postingEndDate` with the fetch date plus one year; returns `NA` for those
#' placeholders (within one day for time zones) and `YYYY-MM-DD` for real closing dates.
#' @param end_date Character vector of `postingEndDate` values.
#' @param fetched Fetch date (default `Sys.Date()`).
#' @return Character vector of `YYYY-MM-DD` closing dates or `NA_character_`.
#' @export
# Measured: 37 of 39 Kalispell postings fetched 2026-11-03 "end" 2027-11-03; 44 of 49 fetched 2026-08-06 "end"
# 2027-08-06.
tylerportico_close_date <- function(end_date, fetched = Sys.Date()) {
  end <- as.Date(substr(as.character(end_date), 1, 10))
  placeholder <- seq(as.Date(fetched), by = "1 year", length.out = 2)[2]
  ifelse(is.na(end) | abs(as.numeric(end - placeholder)) <= 1, NA_character_, format(end))
}
