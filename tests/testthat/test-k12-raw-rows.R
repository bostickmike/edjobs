# k12_raw_rows() (edjobs 0.114.0, Utah phase 0 gap 1): every board fetch mapped to one raw row, on real captured
# boards through their real parsers.

read_fixture <- function(name, encoding = "UTF-8") {
  paste(readLines(test_path("fixtures", name), warn = FALSE, encoding = encoding), collapse = "\n")
}

reg_row <- function(platform, key = "", link = "", city = "", district = "Test District") {
  data.frame(District = district, NCES_LEAID = "", City = city, County = "", Latitude = NA_real_,
             Longitude = NA_real_, Platform = platform, Platform_Key = key, Job_Link = link, List_Start = "",
             List_Stop = "", List_Skip = "", stringsAsFactors = FALSE)
}

test_that("AppliTrack: each posting's own page and job ID, the board's position kept (real East Helena board)", {
  fixture <- paste(readLines(test_path("fixtures", "applitrack_output_mt.txt"), warn = FALSE), collapse = "\n")
  df <- parse_applitrack_output(fixture)
  row <- reg_row("AppliTrack", "easthelena", "https://www.applitrack.com/easthelena/onlineapp/default.aspx",
                 "East Helena", "East Helena Public Schools")
  out <- k12_raw_rows(df, row)
  expect_equal(names(out), K12_RAW_ROW_COLUMNS)
  expect_equal(nrow(out), nrow(df))
  expect_equal(out$title, df$title)
  expect_equal(out$position, df$position)          # the board's own category (Mike, 2026-11-28)
  has_id <- !is.na(df$job_id) & nzchar(df$job_id)
  expect_true(any(has_id))
  expect_equal(out$url[has_id], applitrack_posting_url("easthelena", df$job_id[has_id]))
  expect_equal(out$posting_id[has_id], paste0("applitrack:easthelena:", df$job_id[has_id]))
  expect_true(all(out$Posting_Source == "AppliTrack (direct district board)"))
  expect_true(all(out$District == "East Helena Public Schools"))
  expect_equal(out$Close_Date, as.character(df$closing_date))
  expect_type(out$Pay_Min, "double")
  # A blank place takes the registry's City (every platform; Mike, 2026-11-28); a stated one is kept.
  blank <- is.na(df$location) | !nzchar(trimws(df$location))
  expect_equal(out$location[!blank], df$location[!blank])
  if (any(blank)) expect_true(all(out$location[blank] == "East Helena"))
  # Without a job ID: the board's own link.
  df2 <- df[1, ]; df2$job_id <- NA_character_
  expect_equal(k12_raw_rows(df2, row)$url, row$Job_Link)
  expect_true(is.na(k12_raw_rows(df2, row)$posting_id))
})

test_that("SchoolSpring and Red Rover: the fetcher's Posting_ID and Link (real Lewistown and St. Ignatius boards)", {
  spring <- parse_schoolspring_json(read_fixture("schoolspring_lewistown.json"), "lewistown.schoolspring.com")
  out <- k12_raw_rows(spring, reg_row("SchoolSpring", "lewistown.schoolspring.com", city = "Lewistown"))
  expect_equal(out$title, as.character(spring$Title))
  expect_equal(out$url, as.character(spring$Link))
  expect_equal(out$posting_id, as.character(spring$Posting_ID))
  expect_equal(out$date_posted, as.character(spring$Posted_Date))
  expect_true(all(is.na(out$position)))
  expect_true(all(out$Posting_Source == "SchoolSpring (direct district board)"))

  json <- paste(readLines(test_path("fixtures", "redrover_graphql_stignatius_2261_2026-11-13.json"), warn = FALSE),
                collapse = "\n")
  rr <- parse_redrover_json(json, "2261")
  out <- k12_raw_rows(rr, reg_row("RedRoverK12", "2261", city = "St. Ignatius"))
  expect_equal(out$posting_id, as.character(rr$Posting_ID))
  blank <- is.na(rr$Location) | !nzchar(trimws(rr$Location))
  # What Montana's Red Rover block did: a blank place is the registry's City.
  expect_equal(out$location, ifelse(blank, "St. Ignatius", as.character(rr$Location)))
  expect_true(all(out$Posting_Source == "Red Rover (direct district board)"))
})

test_that("TedK12: the board's columns as they are; extra columns kept as text; empty fetch gives NULL", {
  html <- read_fixture("tedk12_goshen.html", encoding = "UTF-8")
  ted <- parse_tedk12_postings(html, "https://goshen.tedk12.com/hire/index.aspx")
  out <- k12_raw_rows(ted, reg_row("TedK12", link = "https://goshen.tedk12.com/hire/index.aspx"))
  expect_equal(out$url, ted$url)
  expect_equal(out$position, as.character(ted$position))
  expect_true(all(is.na(out$posting_id)))
  ted$Job_Code <- seq_len(nrow(ted))
  out <- k12_raw_rows(ted, reg_row("TylerPortico"), extra = c("Job_Code", "Not_There"))
  expect_equal(names(out), c(K12_RAW_ROW_COLUMNS, "Job_Code", "Not_There"))
  expect_equal(out$Job_Code, as.character(seq_len(nrow(ted))))
  expect_true(all(is.na(out$Not_There)))
  expect_true(all(out$Posting_Source == "Tyler Portico (direct district board)"))
  expect_null(k12_raw_rows(ted[0, ], reg_row("TedK12")))
  expect_null(k12_raw_rows(NULL, reg_row("TedK12")))
})

test_that("k12_posting_source_label(): the labels both states' archives carry; an unknown platform warns", {
  expect_equal(k12_posting_source_label(c("AppliTrack", "SchoolSpring", "TedK12", "RedRoverK12", "Apptegy", NA)),
               c("AppliTrack (direct district board)", "SchoolSpring (direct district board)",
                 "TedK12 (direct district board)", "Red Rover (direct district board)",
                 "Apptegy district site (direct board)", NA))
  expect_equal(k12_posting_source_label(c("TextBoard", "Joomla", "GoogleDoc", "GoogleSites")),
               c("District site (direct board)", "Joomla district site (direct board)",
                 "Google Docs district site (direct board)", "Google Sites district site (direct board)"))
  expect_warning(lab <- k12_posting_source_label("NoSuchPlatform"), "No Posting_Source label")
  expect_equal(lab, "NoSuchPlatform (direct board)")
})
