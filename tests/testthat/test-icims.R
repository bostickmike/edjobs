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

test_that("the iCIMS spec reads Feed_URL, or Job_Link on a K-12 row (Edith Bowen on USU's portal)", {
  spec <- default_scraper_specs()$iCIMS
  expect_equal(spec$fn, "fetch_icims_postings")
  arg <- spec$args[[1]]
  expect_equal(arg(data.frame(Feed_URL = "https://careers-usu.icims.com", Job_Link = "x")), "https://careers-usu.icims.com")
  expect_equal(arg(data.frame(Job_Link = "https://careers-usu.icims.com")), "https://careers-usu.icims.com")
  expect_equal(arg(data.frame(Feed_URL = "", Job_Link = "https://careers-usu.icims.com")), "https://careers-usu.icims.com")
})

test_that("Title_Pattern keeps and Title_Exclude drops a shared board's postings, so each job counts once", {
  d <- parse_icims_search(ic_fx("icims_usu_search_p1_2026-12-01.html"))
  d$Title[2:3] <- c("Edith Bowen Laboratory School Substitute Teacher", "Edith Bowen Lab School Bus Driver")
  k12 <- keep_title_postings(d, keep = "edith bowen")
  he <- keep_title_postings(d, drop = "edith bowen")
  expect_equal(nrow(k12), 2); expect_equal(nrow(he), 18)
  expect_equal(nrow(keep_title_postings(d)), 20)
  expect_error(keep_title_postings(data.frame(Name = "a"), "x"), "no Title column")
  reg <- data.frame(District = c("Edith Bowen Laboratory School", "Some District"), Platform = c("iCIMS", "iCIMS"),
                    Job_Link = "https://careers-usu.icims.com", Title_Pattern = c("Edith Bowen", ""),
                    stringsAsFactors = FALSE)
  src <- scraper_registry(reg, "District", "k12_district_registry.csv", specs = default_scraper_specs())
  call <- resolve_scraper_call("Edith Bowen Laboratory School", list(src))
  expect_equal(call$keep_title, "Edith Bowen"); expect_true(is.na(call$drop_title))
  expect_equal(call$args[[1]], "https://careers-usu.icims.com")
  expect_true(is.na(resolve_scraper_call("Some District", list(src))$keep_title))
  call$fn <- "fake_board"; fake_board <- function(...) d
  expect_equal(nrow(run_scraper_call(call)), 2)
  call$keep_title <- NA_character_; call$drop_title <- "edith bowen"
  expect_equal(nrow(run_scraper_call(call)), 18)
})
