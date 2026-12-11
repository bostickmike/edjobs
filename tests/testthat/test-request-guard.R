# edjobs_request(): one honest User-Agent and a count per host for every request (2026-12-11; R/request_guard.R).

test_that("edjobs_user_agent is the crawler form, naming the version and the project", {
  ua <- edjobs_user_agent()
  expect_match(ua, "^Mozilla/5\\.0 \\(compatible; edjobs/[0-9.]+; \\+https://github\\.com/bostickmike/edjobs\\)$")
  expect_false(grepl("Chrome/|Safari/|Macintosh", ua))
})

test_that("edjobs_request sets the User-Agent and counts by host", {
  reset_request_counts()
  withr::defer(reset_request_counts())
  r <- edjobs_request("https://www.applitrack.com/billings/onlineapp/default.aspx")
  edjobs_request("https://www.applitrack.com/helena/onlineapp/default.aspx")
  edjobs_request("https://byu.wd1.myworkdayjobs.com/wday/cxs/byu/byu-careers/jobs")
  expect_identical(r$options$useragent, edjobs_user_agent())
  rc <- request_counts()
  expect_identical(rc$Host, c("www.applitrack.com", "byu.wd1.myworkdayjobs.com"))
  expect_identical(rc$Vendor, c("Frontline (AppliTrack)", "Workday"))
  expect_identical(rc$Requests, c(2L, 1L))
})

test_that("a caller can still name itself after edjobs_request", {
  r <- httr2::req_user_agent(edjobs_request("https://example.org/"), "edjobs live dashboard check")
  expect_identical(r$options$useragent, "edjobs live dashboard check")
  reset_request_counts()
})

test_that("request_vendor maps vendor hosts by suffix and leaves other hosts as they are", {
  expect_identical(request_vendor(c("api.schoolspring.com", "goshen.tedk12.com", "sites.google.com",
                                    "www.custerschools.org", NA)),
                   c("PowerSchool (SchoolSpring)", "PowerSchool (TedK12)", "Google", "www.custerschools.org", NA))
  # A suffix matches whole labels only.
  expect_identical(request_vendor("notapplitrack.com"), "notapplitrack.com")
})

test_that("request_host reads the host and gives NA for a string with no scheme", {
  expect_identical(request_host(c("https://WWW.Example.org:8443/a?b", "http://x.y/", "not a url")),
                   c("www.example.org", "x.y", NA))
})

test_that("write_request_counts appends one row per host, header once", {
  reset_request_counts()
  withr::defer(reset_request_counts())
  f <- withr::local_tempfile(fileext = ".csv")
  edjobs_request("https://a.example/"); edjobs_request("https://a.example/2"); edjobs_request("https://b.example/")
  write_request_counts(f)
  write_request_counts(f)
  x <- utils::read.csv(f, stringsAsFactors = FALSE)
  expect_identical(names(x), c("Time", "Process", "Host", "Vendor", "Requests", "Skipped", "Stopped_By"))
  expect_identical(x$Host, rep(c("a.example", "b.example"), 2))
  expect_identical(x$Requests, rep(c(2L, 1L), 2))
})

test_that("every request in the package goes through edjobs_request, and no browser User-Agent is left", {
  files <- list.files(test_path("..", "..", "R"), pattern = "[.]R$", full.names = TRUE)
  skip_if(length(files) == 0, "package sources not available (installed tests)")
  for (f in setdiff(files, grep("request_guard[.]R$", files, value = TRUE))) {
    code <- grep("^\\s*#", readLines(f, warn = FALSE), value = TRUE, invert = TRUE)
    expect_false(any(grepl("(^|[^A-Za-z0-9_.:])request\\(|httr2::request\\(", code)), info = basename(f))
    expect_false(any(grepl("Chrome/[0-9]|AppleWebKit|Macintosh;", code)), info = basename(f))
    # req_error() replaces the whole error policy, dropping the check that stops a refusing vendor
    expect_false(any(grepl("(^|[^A-Za-z0-9_.])req_error\\(", code)), info = basename(f))
  }
})

# The vendor stop (edjobs 0.193.0): the first 403 or 429 from a vendor stops it for the rest of the R process.
local_vendor_stop <- function(env = parent.frame()) {
  reset_request_counts()
  withr::defer(reset_request_counts(), envir = env)
  withr::local_options(edjobs.stop_refused_vendors = TRUE, .local_envir = env)
}

test_that("a 403 from one AppliTrack board stops AppliTrack, not other hosts", {
  local_vendor_stop()
  httr2::local_mocked_responses(function(req) {
    if (grepl("billings", req$url)) httr2::response(403) else httr2::response(200, body = charToRaw("ok"))
  })
  expect_message(
    expect_error(httr2::req_perform(edjobs_request("https://www.applitrack.com/billings/onlineapp/")),
                 class = "httr2_http_403"),
    "Frontline \\(AppliTrack\\) answered HTTP 403 \\(www\\.applitrack\\.com\\); not requested again")
  err <- expect_error(edjobs_request("https://www.applitrack.com/helena/onlineapp/"), class = "edjobs_vendor_stopped")
  expect_match(conditionMessage(err), "^Not requested: Frontline \\(AppliTrack\\) refused an earlier request in this update \\(HTTP 403 from www\\.applitrack\\.com\\)\\.$")
  # Not "HTTP 403 ...": blocked_board_sources() badges only a board that refused, not one skipped
  expect_false(grepl("^HTTP 403\\b", conditionMessage(err)))
  expect_identical(httr2::resp_status(httr2::req_perform(edjobs_request("https://www.custerschools.org/jobs"))), 200L)
  expect_identical(stopped_vendors(), c("Frontline (AppliTrack)" = "HTTP 403 from www.applitrack.com"))
  rc <- request_counts()
  expect_identical(rc$Host, c("www.applitrack.com", "www.custerschools.org"))
  expect_identical(rc$Requests, c(1L, 1L))
  expect_identical(rc$Skipped, c(1L, 0L))
  expect_identical(rc$Stopped_By, c("HTTP 403 from www.applitrack.com", NA))
})

test_that("a 429 stops the vendor across its tenants' hosts, even when the caller treats no status as an error", {
  local_vendor_stop()
  httr2::local_mocked_responses(function(req) httr2::response(429))
  r <- suppressMessages(httr2::req_perform(edjobs_req_error(edjobs_request("https://byu.wd1.myworkdayjobs.com/x"),
                                                            is_error = function(resp) FALSE)))
  expect_identical(httr2::resp_status(r), 429L)
  expect_error(edjobs_request("https://ensigncollege.wd501.myworkdayjobs.com/x"), class = "edjobs_vendor_stopped")
  rc <- request_counts()
  expect_identical(rc$Requests[rc$Host == "ensigncollege.wd501.myworkdayjobs.com"], 0L)
  expect_identical(rc$Skipped[rc$Host == "ensigncollege.wd501.myworkdayjobs.com"], 1L)
})

test_that("a 404 or 500 doesn't stop anything, and a body policy keeps the check", {
  local_vendor_stop()
  httr2::local_mocked_responses(function(req) httr2::response(if (grepl("gone", req$url)) 404 else 500))
  expect_error(httr2::req_perform(edjobs_request("https://www.applitrack.com/gone")), class = "httr2_http_404")
  expect_error(httr2::req_perform(edjobs_req_error(edjobs_request("https://www.applitrack.com/x"),
                                                   body = function(resp) "server")), class = "httr2_http_500")
  expect_length(stopped_vendors(), 0)
  httr2::local_mocked_responses(function(req) httr2::response(429))
  expect_error(suppressMessages(httr2::req_perform(edjobs_req_error(edjobs_request("https://api.example/v1"),
                                                                    body = function(resp) "slow down"))),
               class = "httr2_http_429")
  expect_named(stopped_vendors(), "api.example")
})

test_that("under testthat the stop is off unless asked for", {
  reset_request_counts()
  withr::defer(reset_request_counts())
  withr::local_options(edjobs.stop_refused_vendors = NULL)
  withr::local_envvar(TESTTHAT = "true")
  httr2::local_mocked_responses(function(req) httr2::response(403))
  expect_error(httr2::req_perform(edjobs_request("https://www.applitrack.com/a")), class = "httr2_http_403")
  expect_no_error(edjobs_request("https://www.applitrack.com/b"))
  expect_length(stopped_vendors(), 0)
})
