# BIE's current-vacancies page (bie.edu/current-vacancies), saved 2026-12-10: 36 USAJOBS listings (two vacancies listed
# twice, once per way to apply) and 25 school announcements. No job that day was in MT, WY or UT, so the place filter
# is checked on towns the page did list.
bie_fixture <- function() {
  paste(readLines(test_path("fixtures", "bie_current_vacancies_2026-12-10.html"), warn = FALSE, encoding = "UTF-8"),
        collapse = "\n")
}

test_that("parse_bie_vacancies reads both parts of the real page", {
  x <- parse_bie_vacancies(bie_fixture())
  expect_equal(nrow(x), 59)
  expect_equal(sum(startsWith(x$Posting_ID, "usajobs:")), 34)
  expect_equal(sum(startsWith(x$Posting_ID, "bie:")), 25)
  expect_false(anyDuplicated(x$Posting_ID) > 0)
  expect_false(any(is.na(x$Location) | is.na(x$Posted_Date) | is.na(x$Close_Date) | is.na(x$Pay_Min)))

  u <- x[x$Posting_ID == "usajobs:886644100", ]
  expect_equal(u$Title, "Vision Care Instructor")
  expect_equal(u$Location, "Albuquerque, New Mexico")
  expect_equal(c(u$Posted_Date, u$Close_Date), c("2026-11-19", "2026-12-18"))
  expect_equal(u$Link, "https://www.usajobs.gov/job/886644100")
  expect_equal(c(u$Pay_Min, u$Pay_Unit, u$Pay_Text), c("75489", "year", "Starting at $75,489.00"))
  # Its second listing (another way to apply: same title, place, pay and dates) is kept once.
  expect_false("usajobs:886646300" %in% x$Posting_ID)

  a <- x[x$Posting_ID == "bie:2027-d01b02-001", ]
  expect_equal(a$Title, "School Kitchen Helper")
  expect_equal(a$Location, "Anadarko, OK")
  expect_equal(c(a$Posted_Date, a$Close_Date), c("2026-11-20", "2026-12-11"))
  expect_equal(a$Link, "https://www.bie.edu/jobposting/2027-d01b02-001")
  expect_equal(c(a$Pay_Min, a$Pay_Max), c(15.45, 25.37))
  expect_equal(a$Pay_Unit, "hour")
})

test_that("a school's place pattern keeps its town's jobs, from either part", {
  x <- parse_bie_vacancies(bie_fixture())
  pine <- keep_location_postings(x, "Pine Ridge")
  expect_equal(nrow(pine), 8)
  expect_true(all(grepl("Pine Ridge", pine$Location)))
  # The St. Stephens pattern WY's registry uses: no St. Stephens job on 12-10.
  expect_equal(nrow(keep_location_postings(x, "(St\\.?|Saint) Stephens")), 0)
  expect_equal(nrow(keep_location_postings(x, "Anadarko, OK")), 1)
})

test_that("parse_bie_vacancies gives zero rows, not an error, on a page without listings", {
  out <- parse_bie_vacancies("<html><body><p>No vacancies</p></body></html>")
  expect_equal(nrow(out), 0)
  expect_true(all(c("Title", "Location", "Posted_Date", "Close_Date", "Posting_ID", "Link") %in% names(out)))
})

test_that("BIE spec, source label and posting identity", {
  spec <- default_scraper_specs()$BIE
  expect_equal(spec$fn, "fetch_bie_vacancies")
  expect_equal(spec$parse_fn, "parse_bie_vacancies")
  expect_equal(k12_posting_source_label("BIE"), "Bureau of Indian Education (BIE job board)")
  row <- data.frame(District = "St. Stephens Indian School", City = "St. Stephens", Platform = "BIE",
                    Platform_Key = "(St\\.?|Saint) Stephens", Job_Link = "https://www.bie.edu/current-vacancies",
                    stringsAsFactors = FALSE)
  src <- scraper_registry(row, "District", "k12_district_registry.csv", specs = default_scraper_specs())
  call <- resolve_scraper_call("St. Stephens Indian School", list(src))
  expect_equal(call$fn, "fetch_bie_vacancies")
  expect_equal(call$args, list("(St\\.?|Saint) Stephens"))
  x <- parse_bie_vacancies(bie_fixture())[c(1, 35), ]
  raw <- k12_raw_rows(x, row)
  expect_equal(raw$posting_id, x$Posting_ID)
  expect_equal(raw$Pay_Unit, c("year", "hour"))
  # Two titles never share a BIE or USAJOBS number, but if they did the number still names one posting.
  expect_equal(drop_board_page_ids(c("bie:2027-d01b02-001", "bie:2027-d01b02-001"), c("Cook", "School Cook")),
               c("bie:2027-d01b02-001", "bie:2027-d01b02-001"))
})
