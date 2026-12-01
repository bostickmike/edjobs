# Utah State University's iCIMS portal, search pages 1 and 10 of 10 captured 2026-12-01 (20 and 7 cards).
ic_fx <- function(name) paste(readLines(test_path("fixtures", name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")

test_that("parse_icims_search() reads page 1's 20 cards: towns, posted dates, advertised pay", {
  d <- parse_icims_search(ic_fx("icims_usu_search_p1_2026-12-01.html"))
  expect_equal(nrow(d), 20)
  expect_equal(anyDuplicated(d$Posting_ID), 0)
  expect_equal(d$Title[1], "Part-Time Seasonal Custodial Position")
  expect_equal(d$Location[1], "Price, UT")
  expect_equal(d$Campus[1], "Price Campus")
  expect_equal(d$Posted_Date[1], "2026-11-30")
  expect_equal(d$Posting_ID[1], "icims:careers-usu.icims.com:11048")
  expect_equal(d$Link[1], "https://careers-usu.icims.com/jobs/11048/part-time-seasonal-custodial-position/job")
  expect_equal(c(d$Pay_Min[1], d$Pay_Max[1]), c(11, 12)); expect_equal(d$Pay_Unit[1], "hour")
  expect_false(any(is.na(d$Posted_Date)))
  expect_true(all(grepl(", UT$", d$Location)))
})

test_that("the last page: 7 cards, several towns on one card, cards without pay", {
  d <- parse_icims_search(ic_fx("icims_usu_search_p10_2026-12-01.html"))
  expect_equal(nrow(d), 7)
  expect_true("Logan, UT; Price, UT; Vernal, UT" %in% d$Location)
  expect_equal(sum(is.na(d$Pay_Min)), 3)
  expect_equal(nrow(parse_icims_search("<html><body><ul class='iCIMS_JobsTable'></ul></body></html>")), 0)
})

test_that("the iCIMS spec reads Feed_URL", {
  spec <- default_scraper_specs()$iCIMS
  expect_equal(spec$fn, "fetch_icims_postings")
  expect_equal(spec$args, list("Feed_URL"))
})
