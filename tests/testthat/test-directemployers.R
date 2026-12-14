# employment.utah.edu (a DirectEmployers job site), search API page 1 of 33 (40 jobs a page, sorted by date), captured
# 2026-12-14 with edjobs' User-Agent: 26 "University of Utah" jobs (PeopleAdmin postings) and 14 "University of Utah
# Health" (the hospitals' own hiring system).
de_fx <- function() paste(readLines(test_path("fixtures", "directemployers_utah_search_2026-12-14.json"), warn = FALSE,
                                    encoding = "UTF-8"), collapse = "\n")

test_that("parse_directemployers_search() reads the University of Utah's 26 jobs as PeopleAdmin's feed and pages did", {
  d <- parse_directemployers_search(de_fx(), "https://employment.utah.edu", "University of Utah", tz = "America/Denver")
  expect_equal(nrow(d), 26)
  expect_named(d, c("Title", "Location", "Posted_Date", "Link", "Close_Date", "Page_Places", POSTED_PAY_COLUMNS))
  expect_equal(anyDuplicated(d$Link), 0)
  # A staff posting is titled by its class ("Job Title"), not the working title "Call Center Agent II".
  expect_equal(d$Title[1], "Call Center Agents")
  expect_equal(d$Location[1], "01555 - UIT INFRASTRUCTURE & OPS")
  expect_equal(d$Posted_Date[1], "2026-12-14")
  expect_equal(d$Link[1],
               "https://employment.utah.edu/salt-lake-city-ut/call-center-agent-ii/9E891167CFA44837AB4699517459C349/job/")
  expect_equal(d$Close_Date[1], "2026-12-21")
  expect_equal(d$Pay_Text[1], "$16.00/hour")
  expect_equal(c(d$Pay_Min[1], d$Pay_Max[1]), c(16, 16))
  expect_equal(d$Pay_Unit[1], "hour")
  expect_equal(as.vector(table(d$Pay_Unit, useNA = "always")), c(10, 14, 2))   # hour, year, none
  expect_equal(sum(d$Close_Date == "Open Until Filled"), 1)
  # Markdown escapes undone: PeopleAdmin's text is "*Salary will be determined ...".
  sales <- d[d$Title == "Sales Administration Management", ]
  expect_match(sales$Pay_Text, "$85,000 to $125,000 *Salary will", fixed = TRUE)
  expect_equal(c(sales$Pay_Min, sales$Pay_Max), c(85000, 125000))
  expect_equal(sales$Pay_Unit, "year")
})

test_that("a blank Open Date falls back to the listing time's local day; other employers' jobs are left out", {
  d <- parse_directemployers_search(de_fx(), "https://employment.utah.edu/", "University of Utah", tz = "America/Denver")
  # date_new 2026-12-12T00:46:49Z is 12-11 in Utah, PeopleAdmin's open date (12-12 archive).
  trio <- d[grepl("/progam-coordinator-trio-sss/", d$Link, fixed = TRUE), ]
  expect_equal(trio$Posted_Date, "2026-12-11")
  expect_equal(trio$Title, "Coordinator, Administrative Program")
  expect_true(all(startsWith(d$Link, "https://employment.utah.edu/")))
  expect_equal(sum(startsWith(d$Link, "https://employment.utah.edu/salt-lake-city-ut/")), 25)
  expect_true(any(grepl("^https://employment\\.utah\\.edu/st-george-ut/community-health-worker-coordinator/", d$Link)))
  h <- parse_directemployers_search(de_fx(), "https://employment.utah.edu", "University of Utah Health",
                                    tz = "America/Denver")
  expect_equal(nrow(h), 14)
  empty <- parse_directemployers_search('{"jobs": [], "pagination": {"total_pages": 0}}', "https://x", "University of Utah",
                                        tz = "America/Denver")
  expect_equal(nrow(empty), 0)
  expect_named(empty, names(d))
})

test_that("directemployers_fields() reads labels and multi-line values", {
  f <- directemployers_fields("x\n**Open Date** 09/24/2026\n  \n**Close Date**\n  \n**Work Schedule Summary**\nMon\n  Fri\n")
  expect_equal(unname(f[c("Open Date", "Close Date", "Work Schedule Summary")]), c("09/24/2026", "", "Mon Fri"))
  expect_length(directemployers_fields(NA_character_), 0)
})

test_that("fetch_directemployers_postings() reads every page the first names and drops a job seen twice", {
  calls <- character(0)
  page <- de_fx()
  local_mocked_bindings(perform_with_retry = function(req, ...) {
    calls[[length(calls) + 1]] <<- req$url
    body <- if (length(calls) == 1) sub("\"total_pages\":33", "\"total_pages\":2", page, fixed = TRUE) else page
    httr2::response(status_code = 200, url = req$url, headers = list("Content-Type" = "application/json"),
                    body = charToRaw(enc2utf8(body)))
  })
  d <- fetch_directemployers_postings("https://employment.utah.edu/", "University of Utah", pause = 0,
                                      tz = "America/Denver")
  expect_length(calls, 2)
  expect_match(calls[1], "^https://employment\\.utah\\.edu/api/v1/solr/search\\?num_items=40&page=1&sort=date$")
  expect_match(calls[2], "page=2", fixed = TRUE)
  expect_equal(nrow(d), 26)   # the same 26 twice
  expect_equal(default_scraper_specs()$DirectEmployers$fn, "fetch_directemployers_postings")
})
