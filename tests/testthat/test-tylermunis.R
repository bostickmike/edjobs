test_that("parse_tylermunis_html extracts real Park City postings, locations, IDs, and pay", {
  html_text <- paste(readLines(test_path("fixtures", "tylermunis_parkcity_2026-12-02.html"), warn = FALSE),
                     collapse = "\n")
  out <- parse_tylermunis_html(html_text, "https://pcsd.munisselfservice.com/ess/employmentopportunities/default.aspx",
                               "Park City")

  expect_equal(nrow(out), 14)
  expect_equal(out$Title[1:3], c(
    "AQUATIC INSTRUCTORS",
    "AQUATIC SUPERVISOR",
    "ASSISTANT COACHES FOR ATHLETICS (PARK CITY HIGH SCHOOL)"
  ))
  expect_equal(out$Location[1], "PARK CITY AQUATIC CENTER")
  expect_equal(out$Location[8], "PARLEYS PARK ELEMENTARY")
  expect_equal(out$Posting_ID[c(1, 12, 13, 14)], c(
    "tylermunis:1000-35", "tylermunis:20271-58", "tylermunis:20271-59", "tylermunis:20271-60"
  ))
  expect_equal(out$Pay_Min[1], 13.95)
  expect_equal(out$Pay_Max[1], 17.23)
  expect_equal(out$Pay_Unit[1], "hour")
  expect_equal(out$Pay_Min[7], 62074)
  expect_equal(out$Pay_Unit[7], "year")
})

test_that("parse_tylermunis_html errors on Upgrade Browser gate and returns empty on Openings: 0", {
  gate <- "<html><title>Upgrade Browser</title><body>Your browser's ability to run Javascript has been turned off.</body></html>"
  expect_error(parse_tylermunis_html(gate), "Upgrade Browser")

  empty_html <- "<html><body><h1>Employment Opportunities</h1><div>Openings: 0</div></body></html>"
  empty <- parse_tylermunis_html(empty_html)
  expect_equal(nrow(empty), 0)
  expect_equal(names(empty), c("Title", "Location", "Posted_Date", "Posting_ID", "Link",
                                "Pay_Min", "Pay_Max", "Pay_Unit", "Pay_Text"))
})

test_that("TylerMunis default scraper spec uses chromote session and sets label", {
  spec <- default_scraper_specs()$TylerMunis
  expect_equal(spec$fn, "fetch_tylermunis_postings")
  expect_true(isTRUE(spec$session))
  expect_equal(k12_posting_source_label("TylerMunis"), "Tyler Munis (direct district board)")
})
