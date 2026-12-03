# Canyons School District's two boards, captured 2026-12-01: licensed (22 rows) and classified (104 rows on two
# pages; fixture rows keep only the fields the reader uses, no staff emails).
can_fx <- function(name) paste(readLines(test_path("fixtures", name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")

test_that("parse_canyons_licensed() reads the 22 licensed rows with dates and job links", {
  l <- parse_canyons_licensed(can_fx("canyons_licensed_2026-12-01.json"))
  expect_equal(nrow(l), 22)
  expect_equal(l$Title[1], "Head Boys Volleyball Coach (2026-27)")
  expect_equal(l$Location[1], "Corner Canyon High")
  expect_equal(l$Posted_Date[1], "2026-05-13")
  expect_true(is.na(l$Close_Date[1]))            # "Open Until Filled"
  expect_equal(l$Posting_ID[1], "canyons:licensed:25533")
  expect_equal(l$Link[1], "https://jobs.canyonsdistrict.org/hr/viewjob.cfm?jid=25533")
  expect_true(all(is.na(l$Pay_Min)))
  expect_false(any(grepl("\\s$", l$Title)))
})

test_that("parse_canyons_classified() reads 104 open rows over two pages, all with posted pay", {
  c1 <- parse_canyons_classified(can_fx("canyons_classified_p1_2026-12-01.json"))
  c2 <- parse_canyons_classified(can_fx("canyons_classified_p2_2026-12-01.json"))
  all <- rbind(c1, c2)
  expect_equal(c(nrow(c1), nrow(c2)), c(100, 4))
  expect_equal(anyDuplicated(all$Posting_ID), 0)
  expect_equal(sum(!is.na(all$Pay_Min)), 104)
  expect_equal(c1$Pay_Min[1], 18.91); expect_equal(c1$Pay_Max[1], 20.51)
  expect_equal(c1$Pay_Unit[1], "hour")            # a bare $7.25-$60 pay field is hourly (0.153.0)
  expect_equal(c1$Posted_Date[1], "2026-11-30"); expect_equal(c1$Close_Date[1], "2026-12-11")
  expect_true(is.na(c1$Close_Date[2]))            # closeAt ""
  expect_match(c1$Link[1], "^https://jobs\\.canyonsdistrict\\.org/human-resources/index\\.cfm#!/jobDetails/[A-Z0-9]+$")
  expect_equal(sum(all$Pay_Unit %in% "day"), 2)   # "$150-$180 per day" substitutes
  # A closed row is dropped.
  closed <- '{"data":{"count":1,"collection":[{"title":"X","statusCode":"c","urlToken":"A"}]}}'
  expect_equal(nrow(parse_canyons_classified(closed)), 0)
})

test_that("the Canyons spec passes the host of Job_Link; k12_raw_rows() keeps dates and pay", {
  spec <- default_scraper_specs()$Canyons
  expect_equal(spec$fn, "fetch_canyons_postings")
  expect_equal(spec$args[[1]](list(Job_Link = "https://jobs.canyonsdistrict.org/hr/home.cfm")), "https://jobs.canyonsdistrict.org")
  expect_equal(k12_posting_source_label("Canyons"), "Canyons district site (direct board)")
  fetched <- rbind(parse_canyons_licensed(can_fx("canyons_licensed_2026-12-01.json")),
                   parse_canyons_classified(can_fx("canyons_classified_p1_2026-12-01.json")))
  row <- data.frame(District = "Canyons School District", City = "Sandy", Platform = "Canyons", Platform_Key = "",
                    Job_Link = "https://jobs.canyonsdistrict.org/hr/home.cfm", stringsAsFactors = FALSE)
  raw <- k12_raw_rows(fetched, row)
  expect_equal(nrow(raw), 122)
  expect_equal(raw$Pay_Min, fetched$Pay_Min)
  expect_equal(raw$date_posted, fetched$Posted_Date)
  expect_equal(raw$posting_id, fetched$Posting_ID)
})
