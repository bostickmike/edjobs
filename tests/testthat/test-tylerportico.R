# Tyler Portico / Tyler Employee Access (R/platform_fetchers.R)

read_tyler_fixture <- function(name) {
  paste(readLines(test_path("fixtures", name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

test_that("parse_tylerportico_positions extracts real Kalispell posting fields, falling back to institution_name for location", {
  fixture <- read_tyler_fixture("tylerportico_kalispell.json")
  result <- parse_tylerportico_positions(
    fixture,
    institution_name = "Kalispell Public Schools",
    base_url = "https://kalispellpublicschoolsmt.tylerportico.com/tess/citizen"
  )

  expect_equal(nrow(result), 49)
  expect_equal(result$Title[1:3], c("BUS - DRIVER", "BUS MONITOR", "CENTRAL OFFICE STUDENT INTERN"))
  expect_equal(result$Posted_Date[1:3], c("2026-06-29", "2025-07-30", "2026-08-06"))
  expect_true(all(result$Location == "Kalispell Public Schools"))
  expect_equal(
    result$Link[1],
    "https://kalispellpublicschoolsmt.tylerportico.com/tess/citizen/jobs/job-list/a76ba87a-ff37-4194-9f9d-b47800b87221"
  )
  expect_true(all(POSTED_PAY_COLUMNS %in% names(result)))
  expect_true(all(is.na(result$Pay_Min)))
})

test_that("parse_tylerportico_positions prefers a real locationDescription over institution_name when present", {
  json_with_location <- '[{"id":"abc-123","title":"Some Position","postingStartDate":"2026-01-15T00:00:00","postingEndDate":null,"locationDescription":"Glacier High School"}]'
  result <- parse_tylerportico_positions(
    json_with_location,
    institution_name = "Kalispell Public Schools",
    base_url = "https://kalispellpublicschoolsmt.tylerportico.com/tess/citizen"
  )
  expect_equal(result$Location, "Glacier High School")
})

test_that("parse_tylerportico_positions returns zero rows with full schema for an empty postings array", {
  result <- parse_tylerportico_positions(
    "[]",
    institution_name = "Kalispell Public Schools",
    base_url = "https://kalispellpublicschoolsmt.tylerportico.com/tess/citizen"
  )
  expect_equal(nrow(result), 0)
  expect_equal(names(result), c("Title", "Location", "Posted_Date", "Link", "Job_Code", "Close_Date", POSTED_PAY_COLUMNS))
})

test_that("parse_tylerportico_positions extracts salaryRange posted pay on real Bozeman and Juab responses", {
  bozeman <- parse_tylerportico_positions(
    read_tyler_fixture("tylerportico_bozeman_2026-11-29.json"),
    institution_name = "Bozeman Public Schools",
    base_url = "https://bozemanschooldistrict7mt.tylerportico.com/tess/citizen",
    fetched = as.Date("2026-11-29")
  )
  expect_equal(nrow(bozeman), 49)
  expect_equal(sum(!is.na(bozeman$Pay_Min)), 6)
  hourly <- bozeman[!is.na(bozeman$Pay_Unit) & bozeman$Pay_Unit == "hour", ]
  expect_equal(nrow(hourly), 1)
  expect_equal(hourly$Pay_Min, 28.16)
  annual <- bozeman[!is.na(bozeman$Pay_Unit) & bozeman$Pay_Unit == "year", ]
  expect_equal(nrow(annual), 5)
  expect_true(any(annual$Pay_Min == 53407 & annual$Pay_Max == 73856))
  expect_true(any(annual$Pay_Min == 100000 & annual$Pay_Max == 105000))

  juab <- parse_tylerportico_positions(
    read_tyler_fixture("tylerportico_juab_2026-11-29.json"),
    institution_name = "Juab School District",
    base_url = "https://juabschooldistrictut.employeeaccess.tylerapp.com/resident",
    fetched = as.Date("2026-11-29")
  )
  expect_equal(nrow(juab), 7)
  expect_equal(sum(!is.na(juab$Pay_Min)), 5)
  expect_equal(juab$Pay_Min[1:3], c(17.22, 17.22, 17.22))
  expect_equal(juab$Pay_Unit[1:3], c("hour", "hour", "hour"))
  # Juab's School Nurse lists "$50,000.00 per hour": extract_posted_pay() drops the implausible unit to NA.
  nurse <- juab[juab$Title == "School Nurse", ]
  expect_equal(nurse$Pay_Min, 50000)
  expect_true(is.na(nurse$Pay_Unit))
  expect_equal(
    juab$Link[1],
    "https://juabschooldistrictut.employeeaccess.tylerapp.com/resident/jobs/job-list/b90b4405-4e34-4561-a96e-b50c00a3f02c"
  )
})

test_that("fetch_tylerportico_postings supports legacy tylerportico.com and employeeaccess.tylerapp.com board_url", {
  fixture <- read_tyler_fixture("tylerportico_juab_2026-11-29.json")
  urls_seen <- character(0)
  httr2::local_mocked_responses(function(req) {
    urls_seen <<- c(urls_seen, req$url)
    httr2::response(200, headers = list("Content-Type" = "application/json; charset=utf-8"), body = charToRaw(fixture))
  })

  res_legacy <- fetch_tylerportico_postings("kalispellpublicschoolsmt", "Kalispell Public Schools")
  expect_equal(nrow(res_legacy), 7)
  expect_equal(urls_seen[1], "https://kalispellpublicschoolsmt.tylerportico.com/tess/citizen/api/Positions")
  expect_match(res_legacy$Link[1], "^https://kalispellpublicschoolsmt\\.tylerportico\\.com/tess/citizen/jobs/job-list/")

  res_juab <- fetch_tylerportico_postings(
    "juabschooldistrictut",
    "Juab School District",
    "https://juabschooldistrictut.employeeaccess.tylerapp.com/resident/jobs/job-list/jobs"
  )
  expect_equal(nrow(res_juab), 7)
  expect_equal(urls_seen[2], "https://juabschooldistrictut.employeeaccess.tylerapp.com/resident/api/Positions")
  expect_match(res_juab$Link[1], "^https://juabschooldistrictut\\.employeeaccess\\.tylerapp\\.com/resident/jobs/job-list/")
})

test_that("Tyler Portico Close_Date keeps real end dates, not the fetch-date-plus-a-year placeholder", {
  fixture <- read_tyler_fixture("tylerportico_kalispell_2026-11-03.json")
  result <- parse_tylerportico_positions(
    fixture,
    "Kalispell Public Schools",
    "https://kalispellpublicschoolsmt.tylerportico.com/tess/citizen",
    fetched = as.Date("2026-11-03")
  )
  expect_equal(sort(result$Close_Date[!is.na(result$Close_Date)]), c("2026-05-20", "2027-06-05"))
  expect_equal(sum(is.na(result$Close_Date)), nrow(result) - 2)
  expect_true(is.na(tylerportico_close_date("2027-11-03T00:00:00", as.Date("2026-11-02"))))
  expect_equal(tylerportico_close_date("2026-12-15T00:00:00", as.Date("2026-11-03")), "2026-12-15")
})

test_that("Tyler Portico rows map through k12_raw_rows() and k12_posting_identity() with stable IDs", {
  juab <- parse_tylerportico_positions(
    read_tyler_fixture("tylerportico_juab_2026-11-29.json"),
    institution_name = "Juab School District",
    base_url = "https://juabschooldistrictut.employeeaccess.tylerapp.com/resident",
    fetched = as.Date("2026-11-29")
  )
  reg <- data.frame(
    District = "Juab School District", NCES_LEAID = "4900450", City = "Nephi", County = "Juab County",
    Latitude = 39.716964, Longitude = -111.829635, Platform = "TylerPortico", Platform_Key = "juabschooldistrictut",
    Job_Link = "https://juabschooldistrictut.employeeaccess.tylerapp.com/resident/jobs/job-list/jobs",
    List_Start = "", List_Stop = "", List_Skip = "", stringsAsFactors = FALSE
  )
  raw <- k12_raw_rows(juab, reg, extra = "Job_Code")
  expect_equal(names(raw), c(K12_RAW_ROW_COLUMNS, "Job_Code"))
  expect_true(all(raw$Posting_Source == "Tyler Portico (direct district board)"))
  expect_equal(raw$Job_Code[1], "JP571770 - 890")
  id <- k12_posting_identity(raw)
  expect_true(all(id$Posting_Identity_Method == "Stable per-posting ID"))
  expect_equal(id$Posting_ID[1], "tylerportico:juabschooldistrictut:b90b4405-4e34-4561-a96e-b50c00a3f02c")
})
