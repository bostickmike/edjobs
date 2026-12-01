# Dixie Technical College's ApplicantPro board, /core/jobs/14951 captured 2026-12-01 (9 jobs).
test_that("parse_applicantpro_jobs() reads Dixie Tech's 9 jobs with pay, dates and until-filled closings", {
  d <- parse_applicantpro_jobs(paste(readLines(test_path("fixtures", "applicantpro_dixietech_jobs_2026-12-01.json"),
                                               warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
  expect_equal(nrow(d), 9)
  expect_equal(anyDuplicated(d$Posting_ID), 0)
  expect_equal(d$Posting_ID[1], "applicantpro:dixietech:4195064")
  expect_equal(d$Link[1], "https://dixietech.applicantpro.com/jobs/4195064")
  expect_equal(d$Location[1], "St. George, UT")
  expect_equal(d$Posted_Date[1], "2026-09-02")
  expect_true(all(is.na(d$Close_Date)))                  # all open until filled (end set 5 years out)
  expect_equal(c(d$Pay_Min[1], d$Pay_Max[1]), c(36.9, 36.9))   # only maxSalary given
  expect_equal(d$Pay_Text[4], "$75,000 - $80,000 per year"); expect_equal(d$Pay_Unit[4], "year")
  expect_equal(sum(!is.na(d$Pay_Min)), 9)
})

test_that("a job with an end date and no pay; an empty board", {
  json <- '{"success":true,"data":{"jobs":[{"id":1,"title":"Aide","city":"Cedar City","abbreviation":"UT",
    "subdomain":"x","startDateRef":"Nov 30, 2026","endDateRef":"Dec 14, 2026","untilFilled":0,"minSalary":"",
    "maxSalary":"","payTypeFrame":"per hour","jobUrl":"https://x.applicantpro.com/jobs/1"}]}}'
  d <- parse_applicantpro_jobs(json)
  expect_equal(d$Close_Date, "2026-12-14")
  expect_true(is.na(d$Pay_Min)); expect_true(is.na(d$Pay_Text))
  expect_equal(nrow(parse_applicantpro_jobs('{"success":true,"data":{"jobs":[]}}')), 0)
  expect_equal(default_scraper_specs()$ApplicantPro$fn, "fetch_applicantpro_postings")
})
