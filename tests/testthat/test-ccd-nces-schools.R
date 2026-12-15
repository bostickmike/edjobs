# The CCD school directory from NCES's own files (ccd_nces_schools.R, 0.204.0). Fixtures are real NCES files, cut
# down (claude-notes/2026-12-14_nces-ccd-school/build_fixtures.sh): the 2024-25 listing of every level's files as NCES
# served it 12-14, and the 2024-25 school directory / membership / staff / lunch files restricted to Wyoming's schools,
# the BIE school located in Wyoming (St. Stephens Indian School) and two Montana schools (Billings Elem). Membership
# keeps every row for Snowy Range Academy and only the education-unit totals for the rest. Built from the fixtures,
# Wyoming's 367 rows are identical to the build from the full national files.

fx <- function(...) test_path("fixtures", ...)
sch_zips <- c(directory = "ccd_sch_029_2425_w_1a_073025.zip", membership = "ccd_sch_052_2425_l_1a_073025.zip",
              staff = "ccd_sch_059_2425_l_1a_073025.zip", lunch = "ccd_sch_033_2425_l_2a_073025.zip")

# A stand-in for NCES: the lookup and the 2024-25 listing as text, 2025-26 listing nothing; a zip copied to the path.
nces_school_double <- function(seen = new.env()) {
  seen$urls <- character(0)
  function(req, path = NULL, ...) {
    url <- req$url
    seen$urls <- c(seen$urls, url)
    if (!is.null(path)) {
      file.copy(fx("nces_ccd_sch_2425", basename(url)), path, overwrite = TRUE)
      return(httr2::response(200, url = url))
    }
    body <- if (grepl("/Lookup/$", url)) readLines(fx("nces_ccd_lookup.json"), warn = FALSE)
            else if (grepl("/File/0/0/39/0/0/0$", url)) readLines(fx("nces_ccd_all_files_2024.json"), warn = FALSE)
            else if (grepl("/File/0/0/40/0/0/0$", url)) '{"selectionGroupModels": []}'
            else stop("unexpected URL ", url)
    httr2::response(200, url = url, body = charToRaw(paste(body, collapse = "\n")))
  }
}

test_that("the listing of every level gives the four school zips, highest version first", {
  u <- parse_nces_ccd_school_files(paste(readLines(fx("nces_ccd_all_files_2024.json"), warn = FALSE), collapse = ""))
  expect_equal(unname(basename(u)), unname(sch_zips))
  expect_equal(names(u), c("directory", "membership", "staff", "lunch"))
  expect_match(u[["lunch"]], "_2a_073025\\.zip$")       # 2024-25's lunch file is version 2a
  # District files in the same listing are not school files.
  expect_false(any(grepl("ccd_lea_", u)))
  expect_true(all(is.na(parse_nces_ccd_school_files("{}"))))
})

test_that("the state's schools in Urban's columns, with the BIE school located in it; Montana's left out", {
  s <- read_nces_ccd_schools(setNames(fx("nces_ccd_sch_2425", sch_zips), names(sch_zips)), "56")
  expect_equal(nrow(s), 367)                            # 366 Wyoming schools + St. Stephens
  expect_true(all(s$fips == 56 | s$leaid == "5900141"))
  expect_false(any(startsWith(s$leaid, "30")))
  expect_true(all(c("ncessch", "leaid", "state_location", "city_location", "enrollment", "teachers_fte",
                    "free_or_reduced_price_lunch") %in% names(s)))
  sr <- s[s$ncessch == "560073000216", ]
  expect_equal(sr$school_name, "Snowy Range Academy"); expect_equal(sr$city_location, "Laramie")
  expect_equal(sr$enrollment, 260)                      # the total row, not a subtotal or a grade
  expect_equal(sr$teachers_fte, 23.55)                  # NCES's decimals (Urban truncated to 23)
  expect_equal(sr$free_or_reduced_price_lunch, 78)
  st <- s[s$ncessch == "590014100003", ]
  expect_equal(st$state_location, "WY"); expect_equal(st$enrollment, 193); expect_equal(st$teachers_fte, 13)
  expect_equal(st$free_or_reduced_price_lunch, 190)
  # Montana from the same files: its two schools and no Wyoming ones.
  m <- read_nces_ccd_schools(setNames(fx("nces_ccd_sch_2425", sch_zips), names(sch_zips)), "30")
  expect_setequal(m$ncessch, c("300387000059", "300387000061"))
})

test_that("the school rows feed the lunch share, the school towns and school-level staffing as Urban's did", {
  s <- read_nces_ccd_schools(setNames(fx("nces_ccd_sch_2425", sch_zips), names(sch_zips)), "56")
  frl <- parse_ccd_frl_share(s, list(`Snowy Range Academy` = "560073000216", `St. Stephens` = "5900141"))
  expect_equal(frl$Free_Reduced_Lunch_Share, c(78 / 260, 190 / 193))
  staff <- parse_ccd_school_staffing(s, list(`Snowy Range Academy` = "560073000216"))
  expect_equal(staff$Teachers_Total_FTE, 23.55); expect_equal(staff$Enrollment, 260)
  d <- data.frame(leaid = c("5600730", "5900141"), city_location = c("Laramie", "St. Stephens"))
  towns <- ccd_district_towns(s, d, 2024)
  expect_equal(towns$School_Towns[towns$NCES_LEAID == "5900141"], "St. Stephens")
})

test_that("fetch_ccd_school_directory reads a listed year once and keeps it in the extract", {
  rm(list = ls(.ccd_nces_cache), envir = .ccd_nces_cache)
  seen <- new.env()
  local_mocked_bindings(perform_with_retry = nces_school_double(seen))
  store <- withr::local_tempfile(fileext = ".csv")
  s <- fetch_ccd_school_directory("56", 2024, store = store)
  expect_equal(nrow(s), 367)
  expect_equal(unique(s$CCD_Year), 2024L)
  expect_equal(sum(grepl("\\.zip$", seen$urls)), 4)
  expect_true(file.exists(store))

  # Next run (no memo), same files listed: the extract, no download.
  rm(list = ls(.ccd_nces_cache), envir = .ccd_nces_cache)
  seen$urls <- character(0)
  again <- fetch_ccd_school_directory("56", 2024, store = store)
  expect_equal(sum(grepl("\\.zip$", seen$urls)), 0)
  expect_equal(again$ncessch, s$ncessch)              # 12-digit ids keep their text
  expect_equal(again$teachers_fte, s$teachers_fte)
  expect_equal(again$free_or_reduced_price_lunch, s$free_or_reduced_price_lunch)

  # A year NCES doesn't list (2026) or lists without the files (2025): no rows, nothing downloaded or dropped.
  expect_equal(nrow(fetch_ccd_school_directory("56", 2026, store = store)), 0)
  expect_equal(nrow(fetch_ccd_school_directory("56", 2025, store = store)), 0)
  expect_equal(sum(grepl("\\.zip$", seen$urls)), 0)
  expect_equal(nrow(utils::read.csv(store)), 367)

  # Another year's rows stay in the extract when a year is rebuilt from new files.
  k <- utils::read.csv(store, colClasses = c(ncessch = "character", leaid = "character"))
  old <- k[1:3, ]; old$CCD_Year <- 2023L
  k$CCD_Files <- "older files"
  utils::write.csv(rbind(k, old), store, row.names = FALSE)
  rm(list = ls(.ccd_nces_cache), envir = .ccd_nces_cache)
  seen$urls <- character(0)
  fetch_ccd_school_directory("56", 2024, store = store)
  expect_equal(sum(grepl("\\.zip$", seen$urls)), 4)
  k2 <- utils::read.csv(store)
  expect_equal(as.vector(table(k2$CCD_Year)[c("2023", "2024")]), c(3L, 367L))
  expect_false(any(k2$CCD_Files == "older files"))
})

test_that("the lunch share walks back to the newest year NCES lists; a failed request is an error, not blanks", {
  rm(list = ls(.ccd_nces_cache), envir = .ccd_nces_cache)
  local_mocked_bindings(perform_with_retry = nces_school_double(), ccd_school_store = function() NULL)
  r <- fetch_ccd_frl_share(56, list(`Snowy Range Academy` = "560073000216"), start_year = 2026, years_back = 3)
  expect_equal(r$FRL_Year, "2024"); expect_equal(r$Free_Reduced_Lunch_Share, 78 / 260)
  rm(list = ls(.ccd_nces_cache), envir = .ccd_nces_cache)
  local_mocked_bindings(perform_with_retry = function(req, ...) stop("HTTP 503"))
  expect_error(fetch_ccd_frl_share(56, list(a = "5600730"), start_year = 2025, years_back = 1), "503")
})
