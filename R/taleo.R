#' Fetch an Oracle Taleo career section's job list
#'
#' A Taleo career section (`https://<tenant>.taleo.net/careersection/<section>/jobsearch.ftl`) is a page whose list
#' loads from a JSON endpoint: `POST /careersection/rest/jobboard/searchjobs?lang=en&portal=<portal id>`, 25 jobs a
#' page, no sign-in, with the `tz` header the page itself sends. The portal id is in the section's page (`portal=<digits>`), read first. Clark County School
#' District (NV) lists its jobs in five sections (2 licensed, 3 support staff, 4 administrative and professional,
#' 5 substitute pools, 7 extra-duty); its host has no robots.txt (404, 2026-12-11). Pages are read `pause` seconds
#' apart. The list carries no pay; Clark's postings state none (their pay is in linked PDF job descriptions).
#' @param board_url One section's search page, e.g. "https://ccsd.taleo.net/careersection/2/jobsearch.ftl".
#' @param sections Section numbers to read on the same host, as a vector or one space- or comma-separated string
#'   (a registry row's `Platform_Key`, "2 3 4 5 7"); `NULL` or blank reads `board_url`'s own section.
#' @param pause Seconds between requests.
#' @param max_pages Most list pages read per section.
#' @return Data frame, as from [parse_taleo_jobs()], every section's rows in order.
#' @export
fetch_taleo_postings <- function(board_url, sections = NULL, pause = 1, max_pages = 60) {
  board_url <- trimws(board_url)
  if (!grepl("^https?://[^/]+/careersection/[^/]+/", board_url)) {
    stop("Taleo board_url must look like https://<tenant>.taleo.net/careersection/<section>/jobsearch.ftl")
  }
  sections <- taleo_sections(sections)
  urls <- if (length(sections)) {
    vapply(sections, function(s) sub("/careersection/[^/]+/", paste0("/careersection/", s, "/"), board_url),
           character(1), USE.NAMES = FALSE)
  } else board_url
  host <- sub("^(https?://[^/]+).*$", "\\1", board_url)
  out <- list()
  for (i in seq_along(urls)) {
    if (i > 1 && pause > 0) Sys.sleep(pause)
    page_html <- edjobs_request(urls[i]) |> perform_with_retry() |> httr2::resp_body_string()
    portal <- parse_taleo_portal_id(page_html)
    if (is.na(portal)) stop("No portal id on Taleo page ", urls[i])
    page <- 1
    repeat {
      if (pause > 0) Sys.sleep(pause)
      body <- list(multilineEnabled = FALSE,
                   sortingSelection = list(sortBySelectionParam = "3", ascendingSortingOrder = "false"),
                   fieldData = list(fields = list(KEYWORD = "", LOCATION = ""), valid = TRUE),
                   filterSelectionParam = list(searchFilterSelections = list()),
                   advancedSearchFiltersSelectionParam = list(searchFilterSelections = list()),
                   pageNo = page)
      json <- edjobs_request(paste0(host, "/careersection/rest/jobboard/searchjobs")) |>
        httr2::req_url_query(lang = "en", portal = portal) |>
        # The time zone header Taleo's own page sends with this request; without it the endpoint answers 500
        # (2026-12-11). Any zone works; it only sets how dates display.
        httr2::req_headers(tz = "GMT+00:00") |>
        httr2::req_body_json(body, auto_unbox = TRUE) |>
        perform_with_retry() |> httr2::resp_body_string()
      d <- jsonlite::fromJSON(json, simplifyVector = FALSE)
      if (isTRUE(d$careerSectionUnAvailable)) stop("Taleo career section unavailable: ", urls[i])
      out[[length(out) + 1]] <- parse_taleo_jobs(json, urls[i])
      total <- d$pagingData$totalCount; size <- d$pagingData$pageSize
      if (is.null(total) || is.null(size) || page * size >= total || page >= max_pages) break
      page <- page + 1
    }
  }
  rows <- do.call(rbind, out)
  rows[!duplicated(rows$Posting_ID), , drop = FALSE]
}

#' Section numbers from a registry value
#' @noRd
taleo_sections <- function(sections) {
  if (is.null(sections)) return(character(0))
  s <- unlist(strsplit(as.character(sections), "[[:space:],]+"))
  s[!is.na(s) & nzchar(s)]
}

#' The portal id on a Taleo career section's page
#'
#' @param html_text The section's `jobsearch.ftl` page.
#' @return The first `portal=<digits>` value, as text; `NA` when the page has none.
#' @export
parse_taleo_portal_id <- function(html_text) {
  m <- regmatches(html_text, regexpr("portal=[0-9]+", html_text))
  if (!length(m)) NA_character_ else sub("^portal=", "", m)
}

#' Parse one page of a Taleo job list
#'
#' Each job's `column` holds the section's list columns, which differ by section: the title is the linked column,
#' the location columns (`locationsColumns`) are JSON arrays as text, and a column reading like "Dec 10, 2026" is
#' the posted date (sections without one give `NA`).
#' @param json_text One `searchjobs` response.
#' @param board_url The section's search page (for each job's link).
#' @return Data frame: `Title`, `Location` (the first location column's values, "; "-joined: Clark gives a school's
#'   street address in some sections and "CITY-SITE" in others), `Posted_Date` (YYYY-MM-DD or `NA`), `Close_Date`
#'   (`NA`), `Posting_ID` (`"taleo:<tenant>:<job number>"`, the job number being `contestNo`), `Link` (the job's
#'   `jobdetail.ftl` page in its section).
#' @export
parse_taleo_jobs <- function(json_text, board_url) {
  empty <- data.frame(Title = character(0), Location = character(0), Posted_Date = character(0),
                      Close_Date = character(0), Posting_ID = character(0), Link = character(0),
                      stringsAsFactors = FALSE)
  d <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)
  jobs <- d$requisitionList
  if (!length(jobs)) return(empty)
  tenant <- sub("^https?://([^./]+)\\..*$", "\\1", board_url)
  section_base <- sub("/jobsearch\\.ftl.*$", "", sub("[?#].*$", "", board_url))
  chr <- function(x) if (is.null(x) || !nzchar(trimws(as.character(x)))) NA_character_ else trimws(as.character(x))
  rows <- lapply(jobs, function(j) {
    cols <- vapply(j$column, function(x) if (is.null(x)) NA_character_ else as.character(x), character(1))
    title_i <- if (is.null(j$linkedColumn)) 1L else as.integer(j$linkedColumn) + 1L
    loc_i <- unlist(j$locationsColumns)
    location <- NA_character_
    if (length(loc_i)) {
      raw <- cols[as.integer(loc_i[1]) + 1L]
      vals <- tryCatch(unlist(jsonlite::fromJSON(raw)), error = function(e) raw)
      vals <- trimws(vals[!is.na(vals) & nzchar(trimws(vals))])
      if (length(vals)) location <- paste(vals, collapse = "; ")
    }
    date_i <- which(grepl("^[A-Z][a-z]{2} [0-9]{1,2}, [0-9]{4}$", trimws(cols)))
    posted <- if (length(date_i)) taleo_date(cols[date_i[1]]) else NA_character_
    no <- chr(j$contestNo)
    if (is.na(no)) no <- chr(j$jobId)
    data.frame(Title = gsub("\\s+", " ", chr(cols[title_i])), Location = location, Posted_Date = posted,
               Close_Date = NA_character_, Posting_ID = paste0("taleo:", tenant, ":", no),
               Link = paste0(section_base, "/jobdetail.ftl?job=", utils::URLencode(no, reserved = TRUE), "&lang=en"),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

#' "Dec 10, 2026" as "2026-12-10", whatever the locale
#' @noRd
taleo_date <- function(x) {
  m <- regmatches(x, regexec("^([A-Z][a-z]{2}) ([0-9]{1,2}), ([0-9]{4})$", trimws(x)))[[1]]
  if (length(m) != 4) return(NA_character_)
  mon <- match(m[2], month.abb)
  if (is.na(mon)) return(NA_character_)
  sprintf("%s-%02d-%02d", m[4], mon, as.integer(m[3]))
}
