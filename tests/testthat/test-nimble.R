# Nebo School District's Nimble board, captured 2026-12-01 (46 roles; the board record's signed logo URL removed).
nimble_fx <- function(name) paste(readLines(test_path("fixtures", name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")

test_that("parse_nimble_postings() reads Nebo's 46 roles with their posted pay", {
  board <- jsonlite::fromJSON(nimble_fx("nimble_jobboard_nebo_2026-12-01.json"))
  expect_equal(c(board$id, board$district_id), c(967, 1054))
  d <- parse_nimble_postings(nimble_fx("nimble_roles_nebo_2026-12-01.json"), board$title, tz = "America/Denver")
  expect_equal(nrow(d), 46)
  expect_equal(anyDuplicated(d$Posting_ID), 0)
  expect_true(all(grepl("^nimble:\\d+$", d$Posting_ID)))
  expect_true(all(startsWith(d$Link, "https://app.hirenimble.com/jobview/")))
  expect_true(all(is.na(d$Posted_Date)))
  expect_equal(sum(!is.na(d$Pay_Min)), 31)
  expect_equal(as.vector(table(d$Pay_Unit)), c(29, 2))   # hour, year
  expect_equal(sum(d$Location == "Nebo School District"), 2)   # roles with no school take the district's name
  i <- match("2026/27 - Valley View Middle - 7th Grade Math Teacher - CT500", d$Title)
  expect_equal(d$Pay_Text[i], "$64,352 per year")
  expect_equal(d$Pay_Unit[i], "year")
  # The bus attendant's $17.81 is marked "per year" on the board; drop_implausible_pay() blanks it.
  expect_equal(sum(!is.na(suppressMessages(drop_implausible_pay(d))$Pay_Min)), 30)
})

test_that("deadlines are dates in Mountain time; internal-only roles are dropped; ranges read", {
  json <- '[{"id":1,"title":"Teacher","schools":[{"name":"A"},{"name":"B"}],"deadline":"2026-12-05T05:00:00Z",
             "salary_min":40000,"salary_max":60000.5,"salary_type":4,"internal_only":false},
            {"id":2,"title":"Aide","schools":[],"deadline":null,"salary_min":null,"salary_max":18,
             "salary_type":1,"internal_only":false},
            {"id":3,"title":"Internal","schools":[],"deadline":null,"salary_min":null,"salary_max":null,
             "salary_type":null,"internal_only":true}]'
  d <- parse_nimble_postings(json, "D", tz = "America/Denver")
  expect_equal(d$Posting_ID, c("nimble:1", "nimble:2"))
  expect_equal(d$Close_Date, c("2026-12-04", NA))   # 05:00 UTC is the evening before in Denver
  expect_equal(d$Location, c("A; B", "D"))
  expect_equal(d$Pay_Text, c("$40,000 - $60,000.50 per year", "$18 per hour"))
  expect_equal(d$Pay_Min, c(40000, 18))
  expect_equal(nrow(parse_nimble_postings("[]", "D", tz = "America/Denver")), 0)
})

test_that("the Nimble spec passes the slug from Job_Link; k12_raw_rows() keeps the pay", {
  spec <- default_scraper_specs()$Nimble
  expect_equal(spec$fn, "fetch_nimble_postings")
  expect_equal(spec$args[[1]](list(Job_Link = "https://app.hirenimble.com/jobs/nebo")), "nebo")
  expect_equal(k12_posting_source_label("Nimble"), "Nimble (direct district board)")
  fetched <- parse_nimble_postings(nimble_fx("nimble_roles_nebo_2026-12-01.json"), "Nebo School District", tz = "America/Denver")
  row <- data.frame(District = "Nebo School District", City = "Spanish Fork", Platform = "Nimble", Platform_Key = "",
                    Job_Link = "https://app.hirenimble.com/jobs/nebo", stringsAsFactors = FALSE)
  raw <- k12_raw_rows(fetched, row)
  expect_equal(nrow(raw), 46)
  expect_equal(raw$Pay_Min, fetched$Pay_Min)
  expect_equal(raw$posting_id, fetched$Posting_ID)
})
