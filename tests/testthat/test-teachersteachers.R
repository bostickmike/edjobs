# Beaver County School District's teachers-teachers.com widget (519), captured 2026-12-01: 17 jobs.
test_that("parse_teachersteachers_jobs() reads Beaver's 17 jobs: towns, posted dates, job pages", {
  d <- parse_teachersteachers_jobs(paste(readLines(test_path("fixtures", "teachersteachers_widget519_beaver_2026-12-01.json"),
                                                   warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
  expect_equal(nrow(d), 17)
  expect_equal(anyDuplicated(d$Posting_ID), 0)
  expect_equal(d$Posting_ID[1], "teachersteachers:4729011")
  expect_equal(d$Location[1], "Beaver, UT")
  expect_equal(d$Posted_Date[1], "2024-09-19")
  expect_match(d$Link[1], "^https://www\\.teachers-teachers\\.com/referral/beaver-county-school-district/job/")
  expect_false(any(grepl("<", d$Location)))
  expect_equal(sort(unique(d$Location)), c("Beaver, UT", "Milford, UT", "Minersville, UT"))
})

test_that("several towns, a missing link, an empty widget; the spec and label", {
  d <- parse_teachersteachers_jobs('[{"id":1,"title":"A","location":"Beaver, UT<BR>Milford, UT<br/>","postedDate":"11/13/2026 9:42:20 PM"}]')
  expect_equal(d$Location, "Beaver, UT; Milford, UT")
  expect_equal(d$Posted_Date, "2026-11-13")
  expect_true(is.na(d$Link))
  expect_equal(nrow(parse_teachersteachers_jobs("[]")), 0)
  expect_equal(default_scraper_specs()$TeachersTeachers$fn, "fetch_teachersteachers_postings")
  expect_equal(k12_posting_source_label("TeachersTeachers"), "Teachers-Teachers (employer job board)")
})

test_that("shared multi-employer widget filters by exact district name or semicolon-separated aliases", {
  raw601 <- paste(readLines(test_path("fixtures", "teachersteachers_widget601_charters_2026-12-02.json"),
                            warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  all601 <- parse_teachersteachers_jobs(raw601)
  expect_equal(nrow(all601), 104)

  jh <- parse_teachersteachers_jobs(raw601, employer = "john hancock charter school")
  expect_equal(nrow(jh), 6)
  expect_true(all(grepl("Pleasant Grove", jh$Location)))

  uma <- parse_teachersteachers_jobs(raw601, employer = "Utah Military Academy;Valdez Peterson Campus, Utah Military Academy")
  expect_equal(nrow(uma), 7)

  none <- parse_teachersteachers_jobs(raw601, employer = "Nonexistent Charter School")
  expect_equal(nrow(none), 0)
  expect_equal(names(none), names(all601))

  seen_widget <- NULL
  httr2::local_mocked_responses(function(req) {
    seen_widget <<- sub("^.*WidgetID=([^&]+).*$", "\\1", req$url)
    httr2::response(status_code = 200, url = req$url, body = charToRaw(enc2utf8(raw601)))
  })
  fetched <- fetch_teachersteachers_postings("601|Renaissance Academy")
  expect_equal(seen_widget, "601")
  expect_equal(nrow(fetched), 3)
})
