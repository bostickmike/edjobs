#' Fetch a SmartRecruiters careers page
#'
#' The company's public careers page (`https://careers.smartrecruiters.com/<company>/`) lists jobs grouped by location:
#' the first groups on the page itself, the rest from `/<company>/api/groups?page=<n>` (the page's `data-groups-pages`
#' says how many), and a group's jobs beyond the first few from `/<company>/api/more?type=location&value=<location>&
#' page=<n>` (each group's header gives its count). These are the requests the page makes. SmartRecruiters' Posting
#' API (`api.smartrecruiters.com`) is not used: its robots.txt disallows every agent but LinkedInBot. The careers pages
#' have no robots.txt (2026-12-09). Unitek Learning's page (Eagle Gate College, Provo College and about 20 campuses in
#' six states, 218 jobs) is read for Utah; its rows set `Location_Pattern` to their own towns.
#' @param company The company's identifier in the page's address ("UnitekLearning").
#' @param pause Seconds between requests.
#' @param max_pages Stop after this many group pages, and this many "more" pages per group.
#' @return Data frame, as from [parse_smartrecruiters_groups()] (without `Group_Count`).
#' @export
fetch_smartrecruiters_postings <- function(company, pause = 1, max_pages = 30) {
  base <- paste0("https://careers.smartrecruiters.com/", company)
  get_page <- function(url, query = list()) {
    if (pause > 0) Sys.sleep(pause)
    httr2::resp_body_string(perform_with_retry(httr2::req_url_query(httr2::request(url), !!!query)))
  }
  first <- get_page(paste0(base, "/"))
  n_pages <- suppressWarnings(as.integer(sub('^.*data-groups-pages="([0-9]+)".*$', "\\1",
                                             regmatches(first, regexpr('data-groups-pages="[0-9]+"', first)))))
  if (!length(n_pages) || is.na(n_pages)) n_pages <- 1L
  groups <- list(parse_smartrecruiters_groups(first, company))
  for (p in seq_len(min(n_pages - 1L, max_pages))) {
    groups[[length(groups) + 1]] <- parse_smartrecruiters_groups(get_page(paste0(base, "/api/groups"), list(page = p)), company)
  }
  out <- dplyr::bind_rows(groups)
  if (!nrow(out)) return(out[setdiff(names(out), "Group_Count")])
  # A group showing fewer jobs than its header counts: the rest from /api/more, a page at a time.
  for (loc in unique(out$Location)) {
    want <- out$Group_Count[match(loc, out$Location)]
    page <- 1
    while (!is.na(want) && sum(out$Location == loc) < want && page <= max_pages) {
      more <- parse_smartrecruiters_jobs(get_page(paste0(base, "/api/more"),
                                                  list(type = "location", value = paste0(loc, ", US"), page = page)),
                                         company, loc)
      if (!nrow(more)) break
      more$Group_Count <- want
      out <- dplyr::bind_rows(out, more[!more$Posting_ID %in% out$Posting_ID, , drop = FALSE])
      page <- page + 1
    }
  }
  out <- out[!duplicated(out$Posting_ID), , drop = FALSE]
  out$Group_Count <- NULL
  rownames(out) <- NULL
  out
}

#' Parse a SmartRecruiters careers page's location groups
#'
#' @param html_text The careers page, or an `/api/groups` page.
#' @param company The company's identifier.
#' @return Data frame: `Title`, `Location` (the group's "City, ST"), `Posted_Date`, `Close_Date` (`NA`), `Posting_ID`
#'   (`"smartrecruiters:<company>:<job id>"`), `Link`, `Employment_Type` (the job's "Full-time", "Part-time" ...) and
#'   `Group_Count` (the group's header count).
#' @export
parse_smartrecruiters_groups <- function(html_text, company) {
  sections <- rvest::html_elements(rvest::read_html(html_text), "section.js-group")
  dplyr::bind_rows(c(list(parse_smartrecruiters_jobs("", company, NA_character_)), lapply(sections, function(s) {
    loc <- trimws(rvest::html_text2(rvest::html_element(s, "h3.opening-title")))
    jobs <- parse_smartrecruiters_jobs(as.character(s), company, loc)
    jobs$Group_Count <- rep(suppressWarnings(as.integer(rvest::html_attr(s, "data-qty"))), nrow(jobs))
    jobs
  })))
}

# One group's (or one /api/more page's) job links.
parse_smartrecruiters_jobs <- function(html_text, company, location) {
  empty <- data.frame(Title = character(0), Location = character(0), Posted_Date = character(0),
                      Close_Date = character(0), Posting_ID = character(0), Link = character(0),
                      Employment_Type = character(0), Group_Count = integer(0), stringsAsFactors = FALSE)
  if (!nzchar(html_text)) return(empty)
  links <- rvest::html_elements(rvest::read_html(html_text), "a.js-job-ad-link")
  if (!length(links)) return(empty)
  href <- rvest::html_attr(links, "href")
  title <- vapply(links, function(a) trimws(gsub("\\s+", " ", rvest::html_text2(rvest::html_element(a, ".job-title")))),
                  character(1))
  type <- vapply(links, function(a) {
    n <- rvest::html_element(a, ".job-desc span")
    if (inherits(n, "xml_missing")) NA_character_ else trimws(rvest::html_text2(n))
  }, character(1))
  id <- sub("^.*/([0-9]+)-[^/]*$", "\\1", href)
  data.frame(Title = title, Location = rep(location, length(links)), Posted_Date = NA_character_,
             Close_Date = NA_character_, Posting_ID = paste0("smartrecruiters:", company, ":", id), Link = href,
             Employment_Type = type, Group_Count = NA_integer_, stringsAsFactors = FALSE)
}
