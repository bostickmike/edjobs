# How edjobs identifies itself and counts its requests (2026-12-11).
#
# Mark Perkins (Colorado dashboard) asked that scraping not push the job-board vendors several state dashboards share
# (Frontline, PowerSchool, Workday, Finalsite) into tightening access for everyone; Mike agreed: no bursts, limits per
# site. Step 1 (here): every request edjobs builds goes through edjobs_request(), which sends an honest User-Agent and
# counts the request by host and vendor, so an update can say how many requests each vendor got. The pace limits come
# next, set from those counts (a blanket per-host pause could push the weekly render past its time limit: one host
# serves many boards, e.g. www.applitrack.com).
#
# The User-Agent: the fixed "Chrome 120 on Mac" string the plain-HTTP readers sent before is what bot detection looks
# for (a curl connection claiming to be Chrome). Measured 2026-12-11 on GitHub Actions: all 130 boards read that way
# (MT 90, WY 9, UT 31, TedK12 included) gave the same postings to this one (the workspace's
# claude-notes/2026-12-11_ua-measure/README.md).

#' The User-Agent every edjobs request sends
#'
#' The standard crawler form (`Mozilla/5.0 (compatible; <name>/<version>; +<url>)`): it names the reader, its version
#' and where to read about it, so a site owner can reach the project rather than only block it.
#' @return One string.
#' @export
edjobs_user_agent <- function() {
  sprintf("Mozilla/5.0 (compatible; edjobs/%s; +https://github.com/bostickmike/edjobs)", utils::packageVersion("edjobs"))
}

#' Job-board vendors by host suffix
#'
#' A host ending in one of these is counted under the vendor: one vendor serves many employers' boards from its own
#' hosts, and a vendor that tightens access does so for all of them. Other hosts count under their own name.
#' @export
REQUEST_VENDORS <- c(
  "applitrack.com" = "Frontline (AppliTrack)", "schoolspring.com" = "PowerSchool (SchoolSpring)",
  "tedk12.com" = "PowerSchool (TedK12)", "myworkdayjobs.com" = "Workday", "redroverk12.com" = "Red Rover",
  "tylerportico.com" = "Tyler (Portico)", "governmentjobs.com" = "NEOGOV", "schooljobs.com" = "NEOGOV",
  "peopleadmin.com" = "PeopleAdmin", "icims.com" = "iCIMS", "paycomonline.net" = "Paycom", "paycom.com" = "Paycom",
  "bamboohr.com" = "BambooHR", "smartrecruiters.com" = "SmartRecruiters", "applytojob.com" = "JazzHR",
  "paylocity.com" = "Paylocity", "adp.com" = "ADP", "teachers-teachers.com" = "Teachers-Teachers",
  "ultipro.com" = "UKG", "ukg.net" = "UKG", "hire.trakstar.com" = "Trakstar", "interfolio.com" = "Interfolio",
  "applicantpro.com" = "ApplicantPro", "taleo.net" = "Oracle (Taleo)", "oraclecloud.com" = "Oracle",
  "sites.google.com" = "Google", "docs.google.com" = "Google", "drive.google.com" = "Google",
  "isolvedhire.com" = "isolved", "nimblehcm.com" = "Nimble", "erplinq.com" = "ERPLinq"
)

#' The host of a URL, lower case
#' @param url URLs.
#' @return Hosts (`NA` where none).
#' @keywords internal
request_host <- function(url) {
  h <- tolower(sub("^[A-Za-z][A-Za-z0-9+.-]*://([^/:?#]+).*$", "\\1", url))
  h[!grepl("^[A-Za-z][A-Za-z0-9+.-]*://", url)] <- NA_character_
  h
}

#' The vendor a host belongs to
#' @param host Hosts.
#' @return The vendor from [REQUEST_VENDORS], or the host itself.
#' @export
request_vendor <- function(host) {
  vapply(host, function(h) {
    if (is.na(h)) return(NA_character_)
    hit <- names(REQUEST_VENDORS)[h == names(REQUEST_VENDORS) | endsWith(h, paste0(".", names(REQUEST_VENDORS)))]
    if (length(hit)) unname(REQUEST_VENDORS[hit[1]]) else h
  }, character(1), USE.NAMES = FALSE)
}

.request_state <- new.env(parent = emptyenv())
.request_state$counts <- integer(0)
.request_state$hooked <- FALSE

#' Count one request
#'
#' Adds one to the URL's host. The first count in an R process, when `EDJOBS_REQUEST_LOG` names a file, also arranges
#' for the counts to be appended there when R exits ([write_request_counts()]), so the weekly run's render, the
#' presence check and the drift check each add their own rows without any state code calling it.
#' @param url The request's URL.
#' @return Invisibly, the host.
#' @keywords internal
count_request <- function(url) {
  h <- request_host(url)
  if (is.na(h)) return(invisible(h))
  cur <- .request_state$counts[h]
  .request_state$counts[h] <- if (is.na(cur)) 1L else cur + 1L
  # Tests build requests against mocked responses; those aren't requests to anyone, so they aren't logged.
  if (!.request_state$hooked && nzchar(Sys.getenv("EDJOBS_REQUEST_LOG")) && !identical(Sys.getenv("TESTTHAT"), "true")) {
    .request_state$hooked <- TRUE
    reg.finalizer(.request_state, function(e) {
      tryCatch(write_request_counts(Sys.getenv("EDJOBS_REQUEST_LOG")), error = function(err) NULL)
    }, onexit = TRUE)
  }
  invisible(h)
}

#' An httr2 request with edjobs' User-Agent, counted
#'
#' Every request edjobs builds starts here: [httr2::request()] with [edjobs_user_agent()], counted by host and vendor
#' ([request_counts()]). A caller may still set another User-Agent after it (the live dashboard check names itself).
#' The count is of requests built; a retry [perform_with_retry()] makes is not counted again.
#' @param url The URL.
#' @return An httr2 request.
#' @export
edjobs_request <- function(url) {
  count_request(url)
  httr2::req_user_agent(httr2::request(url), edjobs_user_agent())
}

#' The requests counted in this R process
#' @return Data frame: `Host`, `Vendor`, `Requests`, most first.
#' @export
request_counts <- function() {
  n <- .request_state$counts
  out <- data.frame(Host = names(n), Vendor = request_vendor(names(n)), Requests = as.integer(n), stringsAsFactors = FALSE)
  out[order(-out$Requests, out$Host), , drop = FALSE]
}

#' Forget the requests counted so far
#' @return Invisibly, `NULL`.
#' @export
reset_request_counts <- function() {
  .request_state$counts <- integer(0)
  invisible(NULL)
}

#' Append this process's request counts to a file
#'
#' One row per host: `Time` (UTC), `Process` (the R script running, or "R"), `Host`, `Vendor`, `Requests`. Appends,
#' so the steps of one update share a file.
#' @param path The CSV file.
#' @return Invisibly, the rows written.
#' @export
write_request_counts <- function(path) {
  rc <- request_counts()
  if (nrow(rc) == 0 || !nzchar(path)) return(invisible(rc[0, , drop = FALSE]))
  file_arg <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  rows <- data.frame(Time = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                     Process = if (length(file_arg)) basename(file_arg[1]) else "R", rc, stringsAsFactors = FALSE)
  utils::write.table(rows, path, sep = ",", row.names = FALSE, col.names = !file.exists(path), append = file.exists(path),
                     qmethod = "double")
  invisible(rows)
}
