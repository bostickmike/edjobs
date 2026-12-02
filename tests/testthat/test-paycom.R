test_that("parse_paycom_postings extracts real FVCC, APA, and Lincoln Paycom fields", {
  read_fx <- function(name) paste(readLines(test_path("fixtures", name), warn = FALSE), collapse = "\n")

  fvcc <- parse_paycom_postings(read_fx("paycom_fvcc.json"), "23D9610C7FF62DF6DF80223B0B1ED6E3")
  expect_equal(nrow(fvcc), 29)
  expect_equal(fvcc$Title[1:3], c(
    "Adjunct Instructor, Music", "Temp, Barista, Common Grounds", "Coordinator, Communications and Social Media"
  ))
  expect_equal(fvcc$Location[1], "KALISPELL, MT 59901")
  expect_equal(fvcc$Link[2], "https://www.paycomonline.net/v4/ats/web.php/portal/23D9610C7FF62DF6DF80223B0B1ED6E3/jobs/74763")
  expect_true(all(is.na(fvcc$Posted_Date)))

  apa <- parse_paycom_postings(read_fx("paycom_apa_2026-12-02.json"), "C126D0FB88263FB854A5139FECF46E55")
  expect_equal(nrow(apa), 11)
  expect_equal(apa$Title[1:3], c(
    "Draper - Operations Specialist",
    "West Valley - After School Mentor",
    "West Valley - Elementary School Teacher"
  ))
  expect_equal(apa$Location[1], "Draper 2 - Draper, UT 84020")
  expect_equal(apa$Link[1], "https://www.paycomonline.net/v4/ats/web.php/portal/C126D0FB88263FB854A5139FECF46E55/jobs/265906")

  lincoln <- parse_paycom_postings(read_fx("paycom_lincoln_2026-12-02.json"), "DA4678285C1AB8E38A218F8F4DA1EEAF")
  expect_equal(nrow(lincoln), 4)
  expect_equal(lincoln$Title, c("Elementary TA K-5th", "Music Teacher", "Secondary TA", "Paraeducator - Secondary"))
  expect_equal(lincoln$Location[1], "")
})

test_that("parse_paycom_postings handles empty boards cleanly", {
  empty_response <- '{"jobPostingPreviews":[],"jobPostingPreviewsCount":0}'
  result <- parse_paycom_postings(empty_response, "23D9610C7FF62DF6DF80223B0B1ED6E3")
  expect_equal(nrow(result), 0)
  expect_equal(names(result), c("Title", "Location", "Posted_Date", "Link"))
})

test_that("extract_paycom_jwt finds or rejects the career page JWT", {
  html <- paste(readLines(test_path("fixtures", "paycom_fvcc_career_page.html"), warn = FALSE), collapse = "\n")
  token <- extract_paycom_jwt(html)
  expect_true(grepl("^eyJ", token))
  expect_equal(length(strsplit(token, "\\.")[[1]]), 3)
  expect_error(extract_paycom_jwt("<html><body>no token here</body></html>"), "No JWT found")
})

test_that("fetch_paycom_postings retrieves search results and detail pay", {
  read_fx <- function(name) paste(readLines(test_path("fixtures", name), warn = FALSE), collapse = "\n")
  career_html <- read_fx("paycom_fvcc_career_page.html")
  jobs_json <- read_fx("paycom_fvcc.json")
  stated_json <- read_fx("paycom_fvcc_posting_125040_2026-10-30.json")
  none_json <- read_fx("paycom_fvcc_posting_6792_2026-10-30.json")
  json_resp <- function(body) httr2::response(200, headers = list("Content-Type" = "application/json"), body = charToRaw(body))

  httr2::local_mocked_responses(function(req) {
    if (grepl("career-page", req$url, fixed = TRUE)) {
      return(httr2::response(200, headers = list("Content-Type" = "text/html; charset=utf-8"), body = charToRaw(career_html)))
    }
    if (grepl("job-posting-previews/search", req$url, fixed = TRUE)) return(json_resp(jobs_json))
    if (grepl("job-postings/74763$", req$url)) return(json_resp(stated_json))
    json_resp(none_json)
  })

  result <- fetch_paycom_postings("23D9610C7FF62DF6DF80223B0B1ED6E3", "Flathead Valley Community College",
                                  detail_delay = 0)
  expect_equal(nrow(result), 29)
  expect_equal(result$Pay_Text[2], "$125,000.00 - $155,000.00 Salary")
  expect_equal(sum(!is.na(result$Pay_Min)), 1)
})

test_that("Paycom spec resolves both K-12 (Platform_Key/District) and HE (Feed_URL/Institution)", {
  spec <- default_scraper_specs()$Paycom
  expect_equal(spec$fn, "fetch_paycom_postings")
  expect_equal(k12_posting_source_label("Paycom"), "Paycom (direct board)")

  k12_row <- data.frame(District = "American Preparatory Academy", Platform = "Paycom",
                        Platform_Key = "C126D0FB88263FB854A5139FECF46E55", stringsAsFactors = FALSE)
  he_row <- data.frame(Institution = "Flathead Valley Community College", Platform = "Paycom",
                       Feed_URL = "23D9610C7FF62DF6DF80223B0B1ED6E3", stringsAsFactors = FALSE)
  expect_equal(vapply(spec$args, function(f) f(k12_row), character(1)),
               c("C126D0FB88263FB854A5139FECF46E55", "American Preparatory Academy"))
  expect_equal(vapply(spec$args, function(f) f(he_row), character(1)),
               c("23D9610C7FF62DF6DF80223B0B1ED6E3", "Flathead Valley Community College"))
})
