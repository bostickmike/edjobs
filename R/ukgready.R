#' Fetch a UKG Ready (saashr.com) careers page's job requisitions
#'
#' The careers page (`https://<host>/ta/<company id>.careers?CareersSearch`) loads its list from
#' `/ta/rest/ui/recruitment/companies/|<company id>/job-requisitions?offset=<1-based>&size=<n>`, the call made here,
#' paged to `_paging.total`; robots.txt disallows only `/---`. Four Utah technical colleges post here (2026-12-01:
#' Bridgerland 16, Uintah Basin 14, Southwest 5, Tooele 2). Title, city and state, employee type and posted pay
#' (`base_pay_from`/`base_pay_to`, `base_pay_frequency`); no posted or closing date, in the list or a job's own record,
#' so the date shown is the first update that found the job.
#' @param board_url The careers page's address.
#' @param size Requisitions per request.
#' @param max_pages Stop after this many requests.
#' @return Data frame, as from [parse_ukgready_requisitions()].
#' @export
fetch_ukgready_postings <- function(board_url, size = 100, max_pages = 20) {
  host <- sub("^(https?://[^/]+).*$", "\\1", board_url)
  company <- sub("^.*/ta/([0-9]+)\\.careers.*$", "\\1", board_url)
  if (!grepl("^[0-9]+$", company)) stop("UKG Ready: no company id in ", board_url)
  pages <- list(); offset <- 1
  for (page in seq_len(max_pages)) {
    resp <- edjobs_request(paste0(host, "/ta/rest/ui/recruitment/companies/%7C", company, "/job-requisitions")) |>
      httr2::req_url_query(offset = offset, size = size, sort = "desc", ein_id = "", lang = "en-US") |>
      httr2::req_headers(Accept = "application/json") |>
      perform_with_retry()
    json_text <- httr2::resp_body_string(resp)
    pages[[page]] <- parse_ukgready_requisitions(json_text, board_url)
    total <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)$`_paging`$total %||% 0
    offset <- offset + size
    if (!nrow(pages[[page]]) || offset > total) break
    if (page == max_pages) warn_page_cap("UKG Ready", board_url, max_pages)
  }
  out <- dplyr::bind_rows(pages)
  out[!duplicated(out$Posting_ID), , drop = FALSE]
}

#' Parse UKG Ready's `job-requisitions` response
#'
#' Posted pay: `base_pay_from` (and `base_pay_to` when given) with `base_pay_frequency` as the unit (HOUR, YEAR, ...).
#' @param json_text The response body.
#' @param board_url The careers page's address, for each job's link (`...careers?ShowJob=<id>`).
#' @return Data frame: `Title`, `Location` ("City, ST"), `Posted_Date` and `Close_Date` (`NA`), `Posting_ID`
#'   (`"ukgready:<company id>:<id>"`), `Link`, `Employee_Type` and [POSTED_PAY_COLUMNS].
#' @export
parse_ukgready_requisitions <- function(json_text, board_url) {
  empty <- data.frame(Title = character(0), Location = character(0), Posted_Date = character(0),
                      Close_Date = character(0), Posting_ID = character(0), Link = character(0),
                      Employee_Type = character(0), Pay_Min = numeric(0), Pay_Max = numeric(0),
                      Pay_Unit = character(0), Pay_Text = character(0), stringsAsFactors = FALSE)
  reqs <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)$job_requisitions
  if (!length(reqs)) return(empty)
  careers <- sub("^(https?://[^?]+\\.careers).*$", "\\1", board_url)
  company <- sub("^.*/ta/([0-9]+)\\.careers.*$", "\\1", board_url)
  num <- function(x) if (is.null(x)) NA_real_ else suppressWarnings(as.numeric(x))
  chr <- function(x) if (is.null(x)) NA_character_ else trimws(as.character(x))
  lo <- vapply(reqs, function(r) num(r$base_pay_from), numeric(1))
  hi <- vapply(reqs, function(r) num(r$base_pay_to), numeric(1))
  lo2 <- ifelse(is.na(lo), hi, lo); hi2 <- ifelse(is.na(hi), lo, hi)
  freq <- tolower(vapply(reqs, function(r) chr(r$base_pay_frequency), character(1)))
  unit <- ifelse(freq %in% c("hour", "day", "week", "month", "year"), freq, NA_character_)
  has <- !is.na(lo2) & lo2 > 0
  money <- function(x) vapply(x, function(v) if (is.na(v)) NA_character_ else
    formatC(v, format = "f", digits = if (v == round(v)) 0 else 2, big.mark = ","), character(1))
  city <- vapply(reqs, function(r) chr(r$location$city), character(1))
  st <- vapply(reqs, function(r) chr(r$location$state), character(1))
  ids <- vapply(reqs, function(r) chr(r$id), character(1))
  data.frame(
    Title = gsub("\\s+", " ", vapply(reqs, function(r) chr(r$job_title), character(1))),
    Location = ifelse(is.na(city), NA_character_, ifelse(is.na(st), city, paste0(city, ", ", st))),
    Posted_Date = NA_character_, Close_Date = NA_character_,
    Posting_ID = paste0("ukgready:", company, ":", ids),
    Link = paste0(careers, "?ShowJob=", ids),
    Employee_Type = vapply(reqs, function(r) chr(r$employee_type$name), character(1)),
    Pay_Min = ifelse(has, lo2, NA_real_), Pay_Max = ifelse(has, hi2, NA_real_),
    Pay_Unit = ifelse(has, unit, NA_character_),
    Pay_Text = ifelse(!has, NA_character_, paste0("$", money(lo2), ifelse(hi2 > lo2, paste0(" - $", money(hi2)), ""),
                                                  ifelse(is.na(unit), "", paste0(" per ", unit)))),
    stringsAsFactors = FALSE
  )
}
