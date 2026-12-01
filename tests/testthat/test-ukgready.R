# UKG Ready careers pages of two Utah technical colleges, captured 2026-12-01 (job descriptions and the portal's
# reapply/knockout messages removed): Bridgerland 16 requisitions, Southwest 5.
ukg_fx <- function(name) paste(readLines(test_path("fixtures", name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")

test_that("parse_ukgready_requisitions() reads Bridgerland's 16 with pay and links", {
  d <- parse_ukgready_requisitions(ukg_fx("ukgready_bridgerland_6211822_2026-12-01.json"),
                                   "https://secure7.saashr.com/ta/6211822.careers?CareersSearch")
  expect_equal(nrow(d), 16)
  expect_equal(anyDuplicated(d$Posting_ID), 0)
  expect_equal(d$Title[1], "Substitute Drafting and Design Instructor")
  expect_equal(d$Location[1], "Logan, UT")
  expect_equal(d$Posting_ID[1], "ukgready:6211822:654794951")
  expect_equal(d$Link[1], "https://secure7.saashr.com/ta/6211822.careers?ShowJob=654794951")
  expect_equal(d$Pay_Text[1], "$20 - $22 per hour")
  expect_equal(as.vector(table(d$Pay_Unit)), c(14, 2))   # hour, year
  expect_true(all(is.na(d$Posted_Date)))
})

test_that("Southwest's 5, one with only base_pay_from; an empty list", {
  d <- parse_ukgready_requisitions(ukg_fx("ukgready_southwest_6211713_2026-12-01.json"),
                                   "https://secure7.saashr.com/ta/6211713.careers?CareersSearch")
  expect_equal(nrow(d), 5)
  expect_equal(c(d$Pay_Min[1], d$Pay_Max[1]), c(25, 25))
  expect_equal(d$Location[3], "Kanab, UT")
  expect_equal(nrow(parse_ukgready_requisitions('{"job_requisitions":[],"_paging":{"total":0}}', "https://x/ta/1.careers")), 0)
  expect_equal(default_scraper_specs()$UKGReady$fn, "fetch_ukgready_postings")
})
