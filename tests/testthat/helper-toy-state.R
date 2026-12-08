# Toy-state helpers (moved from test-toy-state.R, 2026-12-08, so other test files can use the toy state).

toy_fixture <- function(name) test_path("fixtures", name)

toy_state_env <- function() {
  toy_dir <- system.file("toystate", package = "edjobs")
  # Only the package's exports, as a state attaching library(edjobs) sees them.
  env <- new.env(parent = as.environment("package:edjobs"))
  env$toy_dir <- toy_dir
  sys.source(file.path(toy_dir, "state_config.R"), envir = env)
  sys.source(file.path(toy_dir, "pipeline.R"), envir = env)
  env
}

# Run 1 serves every fixture as captured; run 2 drops SchoolSpring's first posting (filled) and serves empty
# TedK12 and PeopleAdmin boards.
toy_http <- function(run) {
  applitrack <- readBin(toy_fixture("applitrack_output_park1_pay.bin"), "raw", file.size(toy_fixture("applitrack_output_park1_pay.bin")))
  spring <- jsonlite::fromJSON(toy_fixture("schoolspring_lewistown.json"), simplifyVector = FALSE)
  if (run == 2) spring$value$jobsList <- spring$value$jobsList[-1]
  spring_page <- jsonlite::toJSON(spring, auto_unbox = TRUE, null = "null")
  spring_empty <- '{"success":true,"message":"","validationErrors":[],"value":{"page":2,"size":50,"jobsList":[]}}'
  tedk12 <- paste(readLines(toy_fixture("tedk12_goshen.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  if (run == 2) tedk12 <- sub("(?s)<table.*</table>", "<table></table>", tedk12, perl = TRUE)
  pa_atom <- paste(readLines(toy_fixture("peopleadmin_atom_mt.xml"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  if (run == 2) pa_atom <- '<?xml version="1.0" encoding="UTF-8"?><feed xml:lang="en-US" xmlns="http://www.w3.org/2005/Atom"><title>Empty</title></feed>'
  pa_page <- paste(readLines(toy_fixture("peopleadmin_posting_msu_51221_2026-11-01.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  neogov_p1 <- paste(readLines(toy_fixture("neogov_cwc.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  neogov_empty <- '<div class="jobs-not-found-container"><h2 class="not-found-text">No jobs at this time.</h2></div>'
  neogov_detail <- paste(readLines(toy_fixture("neogov_posting_cwc_5473025_jsonld_2026-11-12.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  function(req) {
    u <- req$url
    if (grepl("applitrack\\.com/aldercreek/", u)) {
      return(httr2::response(status_code = 200, url = u, body = applitrack))
    } else if (grepl("schoolspring\\.com/api/", u)) {
      return(httr2::response(status_code = 200, url = u, body = charToRaw(if (grepl("[?&]page=1(&|$)", u)) spring_page else spring_empty)))
    } else if (grepl("cedarflats\\.tedk12\\.com", u)) {
      return(httr2::response(status_code = 200, url = u, body = charToRaw(enc2utf8(tedk12))))
    } else if (grepl("jobs\\.aldercollege\\.example/postings/search\\.atom", u)) {
      return(httr2::response(status_code = 200, url = u, headers = list("Content-Type" = "application/atom+xml; charset=utf-8"),
                             body = charToRaw(enc2utf8(pa_atom))))
    } else if (grepl("jobs\\.gfcmsu\\.edu/postings/", u)) {
      return(httr2::response(status_code = 200, url = u, body = charToRaw(enc2utf8(pa_page))))
    } else if (grepl("schooljobs\\.com/careers/home/index", u)) {
      return(httr2::response(status_code = 200, url = u, body = charToRaw(enc2utf8(if (grepl("[?&]page=1(&|$)", u)) neogov_p1 else neogov_empty))))
    } else if (grepl("schooljobs\\.com/careers/cwc/jobs/", u)) {
      return(httr2::response(status_code = 200, url = u, body = charToRaw(enc2utf8(neogov_detail))))
    }
    stop("toy state: unexpected request ", u)
  }
}
