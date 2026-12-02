test_that("parse_bamboohr_postings parses real Providence Hall JSON fixture", {
  json_text <- paste(readLines(test_path("fixtures", "bamboohr_providencehall_2026-12-02.json"), warn = FALSE),
                     collapse = "\n")
  out <- parse_bamboohr_postings(json_text, "https://providencehall.bamboohr.com/careers")

  expect_equal(nrow(out), 7)
  expect_equal(out$Title[1:3], c(
    "Cafeteria Aide Part-Time (Elementary School)",
    "Elementary (K-5) Teacher's Aide Part-time",
    "Cafeteria Aide Part-Time High School"
  ))
  expect_true(all(out$Location == "Herriman, Utah"))
  expect_true(all(is.na(out$Posted_Date)))
  expect_equal(out$Posting_ID[1:2], c("bamboohr:329", "bamboohr:331"))
  expect_equal(out$Link[1:2], c(
    "https://providencehall.bamboohr.com/careers/329",
    "https://providencehall.bamboohr.com/careers/331"
  ))
})

test_that("parse_bamboohr_postings returns 0 rows on an empty board and falls back to default_location", {
  empty <- parse_bamboohr_postings('{"meta":{},"result":[]}', "https://example.bamboohr.com/careers/")
  expect_equal(nrow(empty), 0)
  expect_equal(names(empty), c("Title", "Location", "Posted_Date", "Posting_ID", "Link"))

  one <- parse_bamboohr_postings(
    '{"result":[{"id":"42","jobOpeningName":"Math Teacher","location":{},"atsLocation":{}}]}',
    "https://example.bamboohr.com/careers",
    default_location = "Herriman"
  )
  expect_equal(one$Location, "Herriman")
  expect_equal(one$Link, "https://example.bamboohr.com/careers/42")
})

test_that("BambooHR default scraper spec, source label, and posting identity match expectations", {
  spec <- default_scraper_specs()$BambooHR
  expect_equal(spec$fn, "fetch_bamboohr_postings")
  expect_equal(k12_posting_source_label("BambooHR"), "BambooHR (direct board)")

  row <- data.frame(District = "Providence Hall Charter School", City = "Herriman",
                    Platform = "BambooHR", Platform_Key = "",
                    Job_Link = "https://providencehall.bamboohr.com/careers", stringsAsFactors = FALSE)
  raw <- k12_raw_rows(parse_bamboohr_postings(
    paste(readLines(test_path("fixtures", "bamboohr_providencehall_2026-12-02.json"), warn = FALSE), collapse = "\n"),
    row$Job_Link, row$City
  ), row)
  id_res <- k12_posting_identity(raw)
  expect_equal(id_res$Posting_ID[1], "bamboohr:329")
  expect_true(all(id_res$Posting_Identity_Method == "Stable per-posting ID"))
})
