# edjobs_request(): one honest User-Agent and a count per host for every request (2026-12-11, Mark Perkins's concern;
# R/request_guard.R).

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
  expect_identical(names(x), c("Time", "Process", "Host", "Vendor", "Requests"))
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
  }
})
