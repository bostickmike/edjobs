# Posting pages read once and carried forward (carry_posting_pages(), 0.198.0), and the per-vendor gap.
read_fixture <- function(name) paste(readLines(test_path("fixtures", name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")

test_that("PeopleAdmin: pages read once are carried forward; only new postings are requested", {
  atom <- read_fixture("peopleadmin_atom_mt.xml")
  page <- read_fixture("peopleadmin_posting_msu_53598_2026-11-16.html")
  pages <- character(0)
  httr2::local_mocked_responses(function(req) {
    if (grepl("search.atom$", req$url)) return(httr2::response(200, headers = list("Content-Type" = "application/atom+xml"),
                                                               body = charToRaw(atom)))
    pages <<- c(pages, req$url)
    httr2::response(200, headers = list("Content-Type" = "text/html"), body = charToRaw(page))
  })
  feed <- "https://jobs.gfcmsu.edu/postings/search.atom"
  path <- withr::local_tempfile(fileext = ".csv")
  # A record saved by 0.197.0 (no Page_Places column) for another board, and one of this board no longer listed.
  write.csv(data.frame(Posting_ID = c("workday:byu:JR-1", paste0("peopleadmin:", feed, "|https://gone/1")),
                       Read_Date = "2026-12-01", Location = NA, Posted_Date = "2026-11-01", Close_Date = NA,
                       Time_Type = NA, Pay_Min = NA, Pay_Max = NA, Pay_Unit = NA, Pay_Text = NA),
            path, row.names = FALSE, na = "")
  run <- function(records) suppressMessages(fetch_peopleadmin_atom(feed, "Great Falls College MSU", detail_delay = 0,
                                                                   first_delay = 0, records = records))
  d1 <- run(path)
  expect_length(pages, 9)
  saved <- read_posting_records(path)
  expect_equal(nrow(saved), 10)
  expect_true("workday:byu:JR-1" %in% saved$Posting_ID)
  expect_false(any(grepl("gone", saved$Posting_ID)))
  expect_true(any(!is.na(d1$Pay_Min)))
  pages <- character(0)
  d2 <- run(path)
  expect_length(pages, 0)
  expect_equal(d2, d1)
  # No path: every page requested, nothing saved, same rows.
  d3 <- run(NA_character_)
  expect_length(pages, 9)
  expect_equal(d3, d1)
})

test_that("NEOGOV: a failed page is not saved and is the only one requested next run", {
  page1 <- read_fixture("neogov_ummissoula_p1_2026-10-30.html")
  none <- '<div class="jobs-not-found-container"><h2>No jobs at this time.</h2></div>'
  dated <- read_fixture("neogov_posting_ummissoula_5533670_jsonld_2026-11-12.html")
  undated <- read_fixture("neogov_posting_ummissoula_5287236_jsonld_2026-11-12.html")
  fail <- "5505116"
  seen <- character(0)
  local_mocked_bindings(neogov_agency_base = function(slug) NEOGOV_BASE)
  httr2::local_mocked_responses(function(req) {
    if (grepl("/careers/home/index", req$url, fixed = TRUE)) {
      body <- if (grepl("page=1", req$url, fixed = TRUE)) page1 else none
      return(httr2::response(200, url = req$url, body = charToRaw(body)))
    }
    seen <<- c(seen, req$url)
    if (grepl(paste0("/jobs/", fail), req$url, fixed = TRUE)) return(httr2::response(200, url = req$url,
                                                                                      body = charToRaw("Too Many Requests")))
    httr2::response(200, url = req$url, body = charToRaw(if (grepl("/jobs/5533670", req$url)) dated else undated))
  })
  path <- withr::local_tempfile(fileext = ".csv")
  run <- function() suppressMessages(fetch_neogov_postings("ummissoula", detail_delay = 0, first_delay = 0, records = path))
  d1 <- run()
  expect_length(seen, 10)
  expect_equal(nrow(read_posting_records(path)), 9)
  expect_match(d1$Posted_Date[neogov_job_id(d1$Link) == fail], "^Posted ")
  seen <- character(0)
  fail <- "none"
  d2 <- run()
  expect_length(seen, 1)
  expect_match(seen, "/jobs/5505116")
  expect_equal(nrow(read_posting_records(path)), 10)
  expect_equal(d2$Posted_Date[neogov_job_id(d2$Link) != "5505116"], d1$Posted_Date[neogov_job_id(d1$Link) != "5505116"])
  expect_equal(d2$Posted_Date[neogov_job_id(d2$Link) == "5505116"], "2026-05-25")
})

test_that("carry_posting_pages stops trying once the page's vendor is stopped", {
  old <- .request_state$stopped
  withr::defer(.request_state$stopped <- old)
  tried <- 0
  read_one <- function(link) {
    tried <<- tried + 1
    .request_state$stopped["NEOGOV"] <- "HTTP 429 from www.schooljobs.com"
    NULL
  }
  links <- paste0("https://www.schooljobs.com/careers/x/jobs/", 1:3)
  expect_message(got <- carry_posting_pages(paste0("neogov:x:", 1:3), links, "neogov:x:", read_one, "NEOGOV",
                                            new_delay = 0, first_delay = 0, records = NA_character_),
                 "2 other page\\(s\\) not tried")
  expect_equal(tried, 1)
  expect_equal(got$Read, c(FALSE, FALSE, FALSE))
  expect_equal(nrow(carry_posting_pages(character(0), character(0), "neogov:x:", read_one, "NEOGOV",
                                        records = NA_character_)), 0)
})

test_that("every edjobs request is throttled per vendor when the gap is on; off under testthat by default", {
  expect_equal(request_gap(), 0)
  expect_null(edjobs_request("https://a.schoolspring.com/x")$policies$throttle_realm)
  withr::local_options(edjobs.request_gap = 0.5)
  expect_equal(edjobs_request("https://a.schoolspring.com/x")$policies$throttle_realm, "PowerSchool (SchoolSpring)")
  expect_equal(edjobs_request("https://example.org/")$policies$throttle_realm, "example.org")
})

test_that("carry_posting_pages paces new pages at new_delay, a first read and a big backlog faster", {
  waits <- numeric(0)
  local_mocked_bindings(Sys.sleep = function(time) waits <<- c(waits, time), .package = "base")
  read_one <- function(link) data.frame(Posted_Date = "2026-12-01")
  path <- withr::local_tempfile(fileext = ".csv")
  ids <- paste0("neogov:x:", 1:4)
  carry_posting_pages(ids[1:2], ids[1:2], "neogov:x:", read_one, "NEOGOV", records = path)
  expect_equal(waits, c(0.3, 0.3))
  waits <- numeric(0)
  suppressMessages(carry_posting_pages(ids, ids, "neogov:x:", read_one, "NEOGOV", records = path))
  expect_equal(waits, c(2, 2))
  waits <- numeric(0)
  more <- paste0("neogov:x:", 1:204)
  suppressMessages(carry_posting_pages(more, more, "neogov:x:", read_one, "NEOGOV", records = path))
  expect_equal(unique(waits), 1.5)  # 300 s over 200 new pages
})

test_that("PeopleAdmin under its robots.txt: the feed is read (exception), pages are not; saved pages stay", {
  # PeopleAdmin's robots.txt (measured 2026-12-13).
  robots <- paste("User-Agent: *", "Disallow: /", "User-agent: Twitterbot", "Allow: /postings",
                  "User-agent: Googlebot", "Allow: /", sep = "\n")
  atom <- read_fixture("peopleadmin_atom_mt.xml")
  page <- read_fixture("peopleadmin_posting_msu_53598_2026-11-16.html")
  feed <- "https://jobs.gfcmsu.edu/postings/search.atom"
  reset_request_counts()
  withr::defer(reset_request_counts())
  withr::local_options(edjobs.robots = TRUE, edjobs.request_gap = 0)
  sent <- character(0)
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, req$url)
    if (grepl("/robots[.]txt$", req$url)) return(httr2::response(200, headers = "Content-Type: text/plain",
                                                                 body = charToRaw(robots)))
    if (grepl("search.atom$", req$url)) return(httr2::response(200, headers = list("Content-Type" = "application/atom+xml"),
                                                               body = charToRaw(atom)))
    httr2::response(200, headers = list("Content-Type" = "text/html"), body = charToRaw(page))
  })
  v <- robots_verdict(feed)
  expect_true(v$allowed)
  expect_equal(v$rule, "Disallow: /; exception: peopleadmin_atom_feed")
  expect_false(robots_verdict("https://jobs.gfcmsu.edu/postings/2546")$allowed)
  expect_false(robots_verdict("https://jobs.gfcmsu.edu/postings/search.atom.bak")$allowed)
  # One posting's page was read in an earlier run: it keeps its pay; the other 8 are not requested.
  links <- parse_peopleadmin_atom(atom)$Link
  path <- withr::local_tempfile(fileext = ".csv")
  write.csv(data.frame(Posting_ID = paste0("peopleadmin:", feed, "|", links[1]), Read_Date = "2026-12-10",
                       Location = NA, Posted_Date = "2026-08-06", Close_Date = "2026-12-31", Time_Type = NA,
                       Pay_Min = 18, Pay_Max = 20, Pay_Unit = "hour", Pay_Text = "$18-$20 per hour", Page_Places = NA),
            path, row.names = FALSE, na = "")
  expect_message(d <- fetch_peopleadmin_atom(feed, "Great Falls College MSU", detail_delay = 0, first_delay = 0,
                                             records = path),
                 "8 page\\(s\\) not requested: robots.txt disallows them")
  expect_equal(sent, c("https://jobs.gfcmsu.edu/robots.txt", feed))
  expect_equal(nrow(d), 9)
  expect_equal(d$Pay_Min[1], 18)
  expect_equal(d$Close_Date[1], "2026-12-31")
  expect_true(all(is.na(d$Pay_Min[-1])))
  expect_true(all(!is.na(d$Title)) && all(!is.na(d$Posted_Date)))
  expect_equal(nrow(read_posting_records(path)), 1)
})
