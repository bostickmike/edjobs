#' Fetch an ApplicantPro job board
#'
#' The board page (`https://<subdomain>.applicantpro.com/jobs/`) names its `domainId`; its list comes from
#' `/core/jobs/<domainId>`, the call the page itself makes (robots.txt disallows only the internal-job paths). Dixie
#' Technical College (Utah), 2026-12-01: 9 jobs, all with posted pay.
#' @param board_url The board's address.
#' @return Data frame, as from [parse_applicantpro_jobs()].
#' @export
fetch_applicantpro_postings <- function(board_url) {
  host <- sub("^(https?://[^/]+).*$", "\\1", board_url)
  page <- edjobs_request(paste0(host, "/jobs/")) |> perform_with_retry()
  html_text <- httr2::resp_body_string(page)
  id <- regmatches(html_text, regexpr("domainId[\"']?\\s*[:=]\\s*[\"']?[0-9]+", html_text))
  if (!length(id)) stop("ApplicantPro board ", host, ": no domainId on the page")
  id <- sub("^.*?([0-9]+)$", "\\1", id)
  params <- jsonlite::toJSON(list(isInternal = 0, showPayFrequency = 1, showLocation = 1, showEmploymentType = 1,
                                  showDate = 1), auto_unbox = TRUE)
  resp <- edjobs_request(paste0(host, "/core/jobs/", id)) |>
    httr2::req_url_query(getParams = as.character(params)) |>
    perform_with_retry()
  parse_applicantpro_jobs(httr2::resp_body_string(resp))
}

#' Parse ApplicantPro's `/core/jobs/<domainId>` response
#'
#' `Posted_Date` from `startDateRef` ("Sep 02, 2026"); `Close_Date` from `endDateRef` unless the job is open until
#' filled (`untilFilled` 1: ApplicantPro then sets an end five years out). Posted pay from `minSalary`/`maxSalary`
#' with the unit `payTypeFrame` names ("per hour", "per year"); one bound alone is both.
#' @param json_text The response body.
#' @return Data frame: `Title`, `Location` ("City, ST"), `Posted_Date`, `Close_Date`, `Posting_ID`
#'   (`"applicantpro:<subdomain>:<id>"`), `Link`, `Employment_Type` and [POSTED_PAY_COLUMNS].
#' @export
parse_applicantpro_jobs <- function(json_text) {
  empty <- data.frame(Title = character(0), Location = character(0), Posted_Date = character(0),
                      Close_Date = character(0), Posting_ID = character(0), Link = character(0),
                      Employment_Type = character(0), Pay_Min = numeric(0), Pay_Max = numeric(0),
                      Pay_Unit = character(0), Pay_Text = character(0), stringsAsFactors = FALSE)
  jobs <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)$data$jobs
  if (!length(jobs)) return(empty)
  get <- function(k) vapply(jobs, function(j) { v <- j[[k]]; if (is.null(v)) NA_character_ else trimws(as.character(v)) },
                            character(1))
  day <- function(x) { d <- as.Date(x, format = "%b %d, %Y"); ifelse(is.na(d), NA_character_, format(d)) }
  num <- function(x) suppressWarnings(as.numeric(ifelse(is.na(x) | !nzchar(x), NA, gsub("[$,]", "", x))))
  lo <- num(get("minSalary")); hi <- num(get("maxSalary"))
  lo2 <- ifelse(is.na(lo), hi, lo); hi2 <- ifelse(is.na(hi), lo, hi)
  frame <- tolower(sub("^per\\s+", "", get("payTypeFrame")))
  unit <- ifelse(frame %in% c("hour", "day", "week", "month", "year"), frame, NA_character_)
  has <- !is.na(lo2)
  money <- function(x) vapply(x, function(v) if (is.na(v)) NA_character_ else
    formatC(v, format = "f", digits = if (v == round(v)) 0 else 2, big.mark = ","), character(1))
  until <- get("untilFilled") %in% c("1", "TRUE", "true")
  city <- get("city"); st <- get("abbreviation")
  data.frame(
    Title = gsub("\\s+", " ", get("title")),
    Location = ifelse(is.na(city), NA_character_, ifelse(is.na(st), city, paste0(city, ", ", st))),
    Posted_Date = day(get("startDateRef")),
    Close_Date = ifelse(until, NA_character_, day(get("endDateRef"))),
    Posting_ID = paste0("applicantpro:", get("subdomain"), ":", get("id")),
    Link = get("jobUrl"),
    Employment_Type = get("employmentType"),
    Pay_Min = ifelse(has, lo2, NA_real_), Pay_Max = ifelse(has, hi2, NA_real_),
    Pay_Unit = ifelse(has, unit, NA_character_),
    Pay_Text = ifelse(!has, NA_character_, paste0("$", money(lo2), ifelse(hi2 > lo2, paste0(" - $", money(hi2)), ""),
                                                  ifelse(is.na(unit), "", paste0(" per ", unit)))),
    stringsAsFactors = FALSE
  )
}
