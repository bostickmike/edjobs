#' Fetch Canyons School District's two job boards (jobs.canyonsdistrict.org)
#'
#' Canyons posts licensed jobs on one board and classified jobs on another (2026-12-01: 22 and 104 open). Both are read
#' through the calls their own pages make; the host has no robots.txt.
#' * Licensed (`/hr/home.cfm`): the table's server-side source, `/hr/server_home.cfm`, with every filter at 0 ("Do
#'   Not Filter"; left empty the reply is empty). Title, category, location, job type, posting and closing dates; no
#'   pay.
#' * Classified (`/human-resources/`): `index.cfm/job/list?filter={"perPage":100,"page":n,"statusCode":"O"}`, paged
#'   to `data.count`. Title, `payrate` (all 104 on 2026-12-01), open and close times, location, category.
#' @param base_url The site's address.
#' @param per_page Classified jobs per request.
#' @param max_pages Stop after this many classified pages.
#' @return Data frame: the licensed rows ([parse_canyons_licensed()]) then the classified rows
#'   ([parse_canyons_classified()]).
#' @export
fetch_canyons_postings <- function(base_url = "https://jobs.canyonsdistrict.org", per_page = 100, max_pages = 20) {
  licensed <- edjobs_request(paste0(base_url, "/hr/server_home.cfm")) |>
    httr2::req_url_query(jf = 0, cat = 0, loc = 0, jt = 0, sEcho = 1, iColumns = 7, iDisplayStart = 0,
                         iDisplayLength = 1000, iSortCol_0 = 4, sSortDir_0 = "asc", iSortingCols = 1, category = 0) |>
    perform_with_retry()
  lic <- parse_canyons_licensed(httr2::resp_body_string(licensed), base_url)
  pages <- list()
  for (page in seq_len(max_pages)) {
    filter <- jsonlite::toJSON(list(perPage = per_page, page = page, statusCode = "O"), auto_unbox = TRUE)
    resp <- edjobs_request(paste0(base_url, "/human-resources/index.cfm/job/list")) |>
      httr2::req_url_query(filter = as.character(filter)) |>
      httr2::req_headers(Accept = "application/json") |>
      perform_with_retry()
    json_text <- httr2::resp_body_string(resp)
    pages[[page]] <- parse_canyons_classified(json_text, base_url)
    total <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)$data$count
    if (!nrow(pages[[page]]) || sum(vapply(pages, nrow, integer(1))) >= total) break
    if (page == max_pages) warn_page_cap("Canyons", base_url, max_pages)
  }
  cls <- dplyr::bind_rows(pages)
  out <- dplyr::bind_rows(lic, cls[!duplicated(cls$Posting_ID), , drop = FALSE])
  rownames(out) <- NULL
  out
}

canyons_empty <- function() {
  data.frame(Title = character(0), Location = character(0), Posted_Date = character(0), Close_Date = character(0),
             Posting_ID = character(0), Link = character(0), Category = character(0), Job_Type = character(0),
             Pay_Min = numeric(0), Pay_Max = numeric(0), Pay_Unit = character(0), Pay_Text = character(0),
             stringsAsFactors = FALSE)
}

#' Parse Canyons' licensed board (`/hr/server_home.cfm`)
#'
#' DataTables rows: title, category, location, job type, posting date (`MM/DD/YYYY`), closing date (a date or "Open
#' Until Filled"), and a link holding the job id.
#' @param json_text The response body.
#' @param base_url The site's address, for each job's link.
#' @return Data frame as [fetch_canyons_postings()] returns, pay `NA`; `Posting_ID` `"canyons:licensed:<jid>"`.
#' @export
parse_canyons_licensed <- function(json_text, base_url = "https://jobs.canyonsdistrict.org") {
  rows <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)$aaData
  if (!length(rows)) return(canyons_empty())
  col <- function(i) vapply(rows, function(r) if (length(r) >= i && !is.null(r[[i]])) trimws(as.character(r[[i]])) else NA_character_,
                            character(1))
  jid <- sub("^.*jid=([0-9]+).*$", "\\1", col(7))
  as_iso <- function(x) { d <- as.Date(x, format = "%m/%d/%Y"); ifelse(is.na(d), NA_character_, format(d)) }
  out <- canyons_empty()[rep(NA_integer_, length(rows)), ]
  out$Title <- gsub("\\s+", " ", col(1)); out$Category <- col(2); out$Location <- col(3); out$Job_Type <- col(4)
  out$Posted_Date <- as_iso(col(5)); out$Close_Date <- as_iso(col(6))
  out$Posting_ID <- paste0("canyons:licensed:", jid)
  out$Link <- paste0(base_url, "/hr/viewjob.cfm?jid=", jid)
  rownames(out) <- NULL
  out
}

#' Parse one page of Canyons' classified board (`index.cfm/job/list`)
#'
#' Rows of `data.collection`; only open ones (`statusCode` "o"). `payrate` ("$18.91-$20.51", "$17.23") through
#' [extract_posted_pay()]: the board names no unit, so `Pay_Unit` stays `NA`.
#' @param json_text The response body.
#' @param base_url The site's address, for each job's link.
#' @return Data frame as [fetch_canyons_postings()] returns; `Posting_ID` `"canyons:classified:<urlToken>"`.
#' @export
parse_canyons_classified <- function(json_text, base_url = "https://jobs.canyonsdistrict.org") {
  rows <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)$data$collection
  rows <- Filter(function(r) identical(tolower(r$statusCode %||% ""), "o"), rows)
  if (!length(rows)) return(canyons_empty())
  get <- function(k) vapply(rows, function(r) { v <- r[[k]]; if (is.null(v)) NA_character_ else trimws(as.character(v)) },
                            character(1))
  day <- function(x) { d <- substr(x, 1, 10); ifelse(is.na(d) | !grepl("^\\d{4}-\\d{2}-\\d{2}$", d), NA_character_, d) }
  out <- canyons_empty()[rep(NA_integer_, length(rows)), ]
  out$Title <- gsub("\\s+", " ", get("title")); out$Location <- get("locationDescription")
  out$Category <- get("categoryDescription"); out$Job_Type <- get("type")
  out$Posted_Date <- day(get("openAt")); out$Close_Date <- day(get("closeAt"))
  token <- get("urlToken")
  out$Posting_ID <- paste0("canyons:classified:", token)
  out$Link <- paste0(base_url, "/human-resources/index.cfm#!/jobDetails/", token)
  pay <- extract_posted_pay(get("payrate"))
  out[POSTED_PAY_COLUMNS] <- pay[POSTED_PAY_COLUMNS]
  rownames(out) <- NULL
  out
}
