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
  expect_identical(names(x), c("Time", "Process", "Host", "Vendor", "Requests", "Skipped", "Stopped_By", "Robots"))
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

# robots.txt (edjobs 0.199.0): read once per host; a disallowed URL isn't requested; Crawl-delay paces the host.
local_robots <- function(robots_txt, env = parent.frame()) {
  reset_request_counts()
  withr::defer(reset_request_counts(), envir = env)
  withr::local_options(edjobs.robots = TRUE, edjobs.request_gap = 0, .local_envir = env)
  seen <- new.env()
  seen$robots <- 0L
  httr2::local_mocked_responses(function(req) {
    if (grepl("/robots[.]txt$", req$url)) {
      seen$robots <- seen$robots + 1L
      if (is.null(robots_txt)) return(httr2::response(404))
      return(httr2::response(200, headers = "Content-Type: text/plain", body = charToRaw(robots_txt)))
    }
    httr2::response(200, body = charToRaw("ok"))
  }, env = env)
  seen
}

test_that("parse_robots and robots_path_allowed follow RFC 9309", {
  g <- robots_for_agent(parse_robots(paste(
    "User-agent: Googlebot", "Allow: /", "", "User-agent: *", "Disallow: /private", "Allow: /private/ok",
    "Disallow: /*.pdf$", "Disallow: /*?*q=", "Crawl-delay: 7", sep = "\r\n")))
  expect_identical(g$delay, 7)
  ok <- function(p) robots_path_allowed(g$rules, p)$allowed
  expect_true(ok("/jobs"))
  expect_false(ok("/private/x"))
  expect_true(ok("/private/ok/1"))     # longer Allow wins
  expect_false(ok("/files/a.pdf"))
  expect_true(ok("/files/a.pdf?x=1"))  # $ anchors the end
  expect_false(ok("/search?a=1&q=2"))
  expect_true(ok("/search?a=1"))
  # A group naming edjobs replaces *
  e <- robots_for_agent(parse_robots("User-agent: *\nDisallow: /\n\nUser-agent: EdJobs\nDisallow: /admin\n"))
  expect_true(robots_path_allowed(e$rules, "/jobs")$allowed)
  # A tie between Allow and Disallow goes to Allow; an empty Disallow allows all
  t <- robots_for_agent(parse_robots("User-agent: *\nDisallow: /a\nAllow: /a\n"))
  expect_true(robots_path_allowed(t$rules, "/a/b")$allowed)
  expect_true(robots_path_allowed(robots_for_agent(parse_robots("User-agent: *\nDisallow:\n"))$rules, "/x")$allowed)
})

test_that("a URL robots.txt disallows is not requested, and robots.txt is read once per host", {
  seen <- local_robots("User-agent: *\nDisallow: /\nAllow: /robots.txt\n")
  err <- expect_error(edjobs_request("https://www.broadviewschools.org/apps/jobs/"), class = "edjobs_robots_disallowed")
  expect_match(conditionMessage(err),
               "^Not requested: www[.]broadviewschools[.]org's robots[.]txt asks crawlers not to read /apps/jobs/ \\(Disallow: /\\)[.]$")
  expect_error(edjobs_request("https://www.broadviewschools.org/apps/jobs/2"), class = "edjobs_robots_disallowed")
  expect_identical(seen$robots, 1L)
  rc <- request_counts()
  expect_identical(rc$Requests, 1L)   # the robots.txt itself
  expect_identical(rc$Skipped, 2L)
  expect_identical(rc$Robots, "disallowed")
  # Not "HTTP 403 ...": a board skipped by robots.txt isn't badged as having refused
  expect_false(grepl("^HTTP 403\\b", conditionMessage(err)))
})

test_that("no robots.txt allows everything; Crawl-delay sets the host's pace", {
  seen <- local_robots(NULL)
  expect_identical(httr2::resp_status(httr2::req_perform(edjobs_request("https://a.example/jobs"))), 200L)
  expect_identical(seen$robots, 1L)
  reset_request_counts()
  local_robots("User-agent: *\nCrawl-delay: 10\n")
  r <- edjobs_request("https://slow.example/jobs")
  expect_identical(r$policies$throttle_realm, "crawl-delay:slow.example")
  expect_identical(robots_rules("https://slow.example/")$delay, 10)
})

test_that("robots.txt is not read offline or under testthat unless asked", {
  reset_request_counts()
  withr::defer(reset_request_counts())
  withr::local_options(edjobs.robots = NULL)
  withr::local_envvar(TESTTHAT = "true")
  httr2::local_mocked_responses(function(req) stop("no request expected: ", req$url))
  expect_no_error(edjobs_request("https://www.example.org/jobs"))
  withr::local_options(edjobs.robots = TRUE)
  withr::local_envvar(EDJOBS_OFFLINE = "true")
  expect_error(edjobs_request("https://www.example.org/jobs"), class = "edjobs_offline")
  reset_request_counts()
  expect_true(robots_verdict("https://www.example.org/jobs")$allowed)   # checked without fetching robots.txt
  expect_length(request_counts()$Host, 0)
})

test_that("Chrome loads go through robots.txt and are counted (edjobs_navigate)", {
  seen <- local_robots("User-agent: *\nDisallow: /private/\n")
  loaded <- character(0)
  fake <- list(Page = list(navigate = function(url) loaded <<- c(loaded, url)))
  edjobs_navigate(fake, "https://board.example/jobs")
  err <- expect_error(edjobs_navigate(fake, "https://board.example/private/x"), class = "edjobs_robots_disallowed")
  expect_match(conditionMessage(err), "board[.]example's robots[.]txt asks crawlers not to read /private/x")
  expect_equal(loaded, "https://board.example/jobs")
  rc <- request_counts()
  expect_identical(rc$Requests[rc$Host == "board.example"], 2L)   # robots.txt + the page
  expect_identical(rc$Skipped[rc$Host == "board.example"], 1L)
})

test_that("the live check reads the state's own dashboard though its host's robots.txt disallows all", {
  # Connect Cloud's robots.txt is `Disallow: /`; from 0.200.0 every live check failed "Not requested" (MT 2026-12-14).
  seen <- local_robots("User-agent: *\nDisallow: /\n")
  url <- "https://example-dashboard.share.connect.posit.cloud/"
  expect_error(edjobs_request(url), class = "edjobs_robots_disallowed")
  page <- fetch_live_page(url)
  expect_identical(page$status, 200L)
  expect_identical(page$body, "ok")
  expect_true(getOption("edjobs.robots"))   # restored after the call
})
