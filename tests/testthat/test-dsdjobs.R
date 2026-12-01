# Davis School District's board (dsdjobs.net), both list pages captured 2026-12-01 (69 announcements, 50 + 19).
dsd_fx <- function(name) paste(readLines(test_path("fixtures", name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")

test_that("parse_dsdjobs_postings() reads both captured pages: 69 distinct announcements", {
  p1 <- parse_dsdjobs_postings(dsd_fx("dsdjobs_davis_p1_2026-12-01.json"))
  p2 <- parse_dsdjobs_postings(dsd_fx("dsdjobs_davis_p2_2026-12-01.json"))
  expect_equal(c(nrow(p1), nrow(p2)), c(50, 19))
  all <- rbind(p1, p2)
  expect_equal(anyDuplicated(all$Posting_ID), 0)
  expect_true(all(grepl("^dsdjobs:\\d+$", all$Posting_ID)))
  expect_true(all(startsWith(all$Link, "https://www.dsdjobs.net/announcement/")))
  expect_true(all(nzchar(all$Title)) && !any(grepl("\\s{2}", all$Title)))
  expect_true(all(is.na(all$Posted_Date)))
  expect_equal(sum(!is.na(all$Close_Date)), 23)
  expect_false(any(is.na(as.Date(all$Close_Date[!is.na(all$Close_Date)], format = "%Y-%m-%d"))))
  expect_setequal(unique(all$Category), c("CLASSIFIED", "ADMINISTRATIVE", "LICENSED EDUCATOR", "SUBSTITUTE"))
})

test_that("an in-house announcement (current employees only) is dropped; an empty page gives zero rows", {
  json <- '{"total":2,"page":1,"pageSize":50,"announcements":[
    {"id":1,"title":"Teacher","category":"LICENSED EDUCATOR","location":"A","closingDate":null,"inHouse":true},
    {"id":2,"title":"Aide","category":"CLASSIFIED","location":"B","closingDate":"2026-12-04T00:00:00-07:00","inHouse":false}]}'
  out <- parse_dsdjobs_postings(json)
  expect_equal(out$Posting_ID, "dsdjobs:2")
  expect_equal(out$Close_Date, "2026-12-04")
  expect_equal(nrow(parse_dsdjobs_postings('{"total":0,"page":1,"pageSize":50,"announcements":[]}')), 0)
})

test_that("the DSDJobs spec passes the board's address from Job_Link", {
  spec <- default_scraper_specs()$DSDJobs
  expect_equal(spec$fn, "fetch_dsdjobs_postings")
  expect_equal(spec$args[[1]](list(Job_Link = "https://www.dsdjobs.net/")), "https://www.dsdjobs.net")
  expect_equal(k12_posting_source_label("DSDJobs"), "dsdjobs.net (direct district board)")
})

test_that("k12_raw_rows() maps a DSDJobs fetch to the archive's raw row", {
  fetched <- parse_dsdjobs_postings(dsd_fx("dsdjobs_davis_p2_2026-12-01.json"))
  row <- data.frame(District = "Davis School District", City = "Farmington", Platform = "DSDJobs", Platform_Key = "",
                    Job_Link = "https://www.dsdjobs.net/", stringsAsFactors = FALSE)
  raw <- k12_raw_rows(fetched, row)
  expect_equal(nrow(raw), 19)
  expect_equal(raw$posting_id, fetched$Posting_ID)
  expect_equal(raw$url, fetched$Link)
  expect_equal(raw$Close_Date, fetched$Close_Date)
})
