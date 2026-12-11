#' Fetch an ADP Workforce Now career center's job requisitions
#'
#' The public recruitment page (`workforcenow.adp.com/mascsr/default/mdf/recruitment/recruitment.html?cid=<cid>&ccId=
#' <ccId>`) is a client-rendered app; every build of it calls the same unauthenticated JSON API,
#' `mascsr/default/careercenter/public/events/staffing/v1/job-requisitions`, the call made here. `cid` is the
#' employer's ADP client id and `ccId` its career center (`19000101_000001` at most sites; Rocky Mountain University of
#' Health Professions' is `9200946555009_3`, from the `<recruitment-current-openings>` tag on its careers page).
#' Moved from Montana's `direct_api_scrapers.R` (University of Providence, since 2026-08-07) in 0.182.0, unchanged.
#' @param cid The employer's ADP client id.
#' @param cc_id The career center id.
#' @param institution_name Unused (kept for the registry spec's argument list).
#' @param top Requisitions to ask for.
#' @return Data frame, as from [parse_adp_workforcenow_postings()].
#' @export
fetch_adp_workforcenow_postings <- function(cid, cc_id, institution_name = NULL, top = 100) {
  resp <- edjobs_request("https://workforcenow.adp.com/mascsr/default/careercenter/public/events/staffing/v1/job-requisitions") |>
    httr2::req_url_query(cid = cid, ccId = cc_id, lang = "en_US", locale = "en_US", `$top` = top) |>
    perform_with_retry()
  parse_adp_workforcenow_postings(httr2::resp_body_string(resp), cid, cc_id)
}

# ExternalJobID is a stringField in each job's customFieldGroup, not a top-level field; clicking a posting on the
# recruitment page appends "&jobId=<ExternalJobID>" to its URL (client-side routing, confirmed with chromote).
adp_extract_external_job_id <- function(job) {
  for (field in job$customFieldGroup$stringFields) {
    if (identical(field$nameCode$codeValue, "ExternalJobID")) return(field$stringValue)
  }
  NA_character_
}

#' Parse ADP Workforce Now's `job-requisitions` response
#'
#' @param json_text The response body.
#' @param cid,cc_id The employer's client and career center ids, for each job's link.
#' @return Data frame: `Title`, `Location` (the first requisition location's city), `Posted_Date` (YYYY-MM-DD) and
#'   `Link` (the recruitment page with `&jobId=`).
#' @export
parse_adp_workforcenow_postings <- function(json_text, cid, cc_id) {
  empty <- data.frame(Title = character(0), Location = character(0), Posted_Date = character(0), Link = character(0),
                      stringsAsFactors = FALSE)
  jobs <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)$jobRequisitions
  if (is.null(jobs) || length(jobs) == 0) return(empty)
  base_url <- paste0("https://workforcenow.adp.com/mascsr/default/mdf/recruitment/recruitment.html?cid=",
                     cid, "&ccId=", cc_id, "&type=JS&lang=en_US")
  rows <- lapply(jobs, function(job) {
    city <- tryCatch(job$requisitionLocations[[1]]$address$cityName, error = function(e) NA_character_)
    if (is.null(city)) city <- NA_character_
    data.frame(Title = job$requisitionTitle, Location = city, Posted_Date = substr(job$postDate, 1, 10),
               Link = paste0(base_url, "&jobId=", adp_extract_external_job_id(job)), stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
