# The CCD district directory from NCES's own files (ccd_nces.R, 0.203.0). Fixtures are real NCES files, cut down:
# the 2024-25 district file listing and school-year lookup as NCES served them 12-14, the EDGE page's PUBLICLEA link
# lines, and the 2024-25 directory / membership / staff / EDGE files restricted to Wyoming's districts, the BIE school
# located in Wyoming (St. Stephens, 5900141) and two Montana districts (Billings Elem left out of the EDGE extract).

fx <- function(...) test_path("fixtures", ...)
zips <- c(directory = "ccd_lea_029_2425_w_1a_073025.zip", membership = "ccd_lea_052_2425_l_1a_073025.zip",
          staff = "ccd_lea_059_2425_l_1a_073025.zip", edge = "EDGE_GEOCODE_PUBLICLEA_2425.zip")

# A stand-in for NCES: the listing, the lookup and the EDGE page as text; a zip copied to the download path.
nces_double <- function(seen = new.env()) {
  seen$urls <- character(0)
  function(req, path = NULL, ...) {
    url <- req$url
    seen$urls <- c(seen$urls, url)
    if (!is.null(path)) {
      file.copy(fx("nces_ccd_2425", basename(url)), path, overwrite = TRUE)
      return(httr2::response(200, url = url))
    }
    body <- if (grepl("/Lookup/$", url)) readLines(fx("nces_ccd_lookup.json"), warn = FALSE)
            else if (grepl("/File/0/0/39/7/0/0$", url)) readLines(fx("nces_ccd_district_files_2024.json"), warn = FALSE)
            else if (grepl("/File/0/0/40/7/0/0$", url)) '{"selectionGroupModels": []}'
            else if (grepl("SchoolLocations$", url)) readLines(fx("nces_edge_locations_excerpt.html"), warn = FALSE)
            else stop("unexpected URL ", url)
    httr2::response(200, url = url, body = charToRaw(paste(body, collapse = "\n")))
  }
}

test_that("the file listing gives the directory, membership and staff zips", {
  u <- parse_nces_ccd_district_files(paste(readLines(fx("nces_ccd_district_files_2024.json"), warn = FALSE), collapse = ""))
  expect_equal(unname(basename(u)), unname(zips[1:3]))
  expect_equal(names(u), c("directory", "membership", "staff"))
  two <- paste(u[["directory"]], sub("_1a_073025", "_2a_010126", u[["directory"]]))
  expect_match(parse_nces_ccd_district_files(two)[["directory"]], "_2a_010126\\.zip$")
  expect_true(all(is.na(parse_nces_ccd_district_files("{}"))))
})

test_that("EDGE: the newest district geocode file at or before the CCD year; commented-out links don't count", {
  html <- paste(readLines(fx("nces_edge_locations_excerpt.html"), warn = FALSE), collapse = "\n")
  expect_match(html, "PUBLICLEA_2526")   # announced in a comment, not yet out
  expect_equal(parse_nces_edge_lea_url(html, 2025), "https://nces.ed.gov/programs/edge/data/EDGE_GEOCODE_PUBLICLEA_2425.zip")
  expect_equal(parse_nces_edge_lea_url(html, 2023), "https://nces.ed.gov/programs/edge/data/EDGE_GEOCODE_PUBLICLEA_2324.zip")
  expect_true(is.na(parse_nces_edge_lea_url(html, 2010)))
})

test_that("the state's rows, in Urban's columns, with the BIE school located in it and NCES's exact FTE", {
  d <- read_nces_ccd_districts(setNames(fx("nces_ccd_2425", zips), names(zips)), "56")
  expect_equal(nrow(d), 63)                       # 62 Wyoming rows + St. Stephens; Montana's left out
  expect_true(all(d$fips == 56 | d$leaid == "5900141"))
  expect_true(all(c("leaid", "lea_name", "agency_type", "number_of_schools", "city_location", "county_name", "latitude",
                    "longitude", "enrollment", "teachers_total_fte", "state_location") %in% names(d)))
  n <- d[d$leaid == "5604510", ]
  expect_equal(n$lea_name, "Natrona County School District #1")
  expect_equal(n$city_location, "Casper"); expect_equal(n$county_name, "Natrona County")
  expect_equal(n$latitude, 42.86049); expect_equal(n$longitude, -106.340171)
  expect_equal(n$enrollment, 12352); expect_equal(n$teachers_total_fte, 884.04)
  expect_equal(n$agency_type, 1L)
  s <- d[d$leaid == "5900141", ]
  expect_equal(s$state_location, "WY"); expect_equal(s$enrollment, 193); expect_equal(s$teachers_total_fte, 13)
  expect_equal(s$county_name, "Fremont County")
  # Only the "Teachers" total counts, not "Elementary Teachers" (in the extract).
  expect_equal(parse_ccd_teacher_fte(d, list(Natrona = "5604510"))$Teachers_Total_FTE, 884.04)
})

test_that("a district missing from EDGE keeps its CCD figures with no county or coordinates; no EDGE file at all, the same", {
  p <- setNames(fx("nces_ccd_2425", zips), names(zips))
  b <- read_nces_ccd_districts(p, "30")
  b <- b[b$leaid == "3003870", ]
  expect_equal(b$enrollment, 11169); expect_equal(b$teachers_total_fte, 696.63)
  expect_true(is.na(b$county_name) && is.na(b$latitude))
  p[["edge"]] <- NA
  expect_true(all(is.na(read_nces_ccd_districts(p, "56")$latitude)))
})

test_that("find_latest_ccd_directory_year takes the newest year listing all three files and keeps an extract", {
  rm(list = ls(.ccd_nces_cache), envir = .ccd_nces_cache)
  seen <- new.env()
  local_mocked_bindings(perform_with_retry = nces_double(seen))
  store <- withr::local_tempfile(fileext = ".csv")
  l <- find_latest_ccd_directory_year("56", start_year = 2025, years_back = 2, store = store)
  expect_equal(l$year, 2024L)                     # 2025-26 (id 40) listed no district files in the double
  expect_equal(nrow(l$data), 63)
  expect_true(file.exists(store))
  expect_equal(sum(grepl("\\.zip$", seen$urls)), 4)

  # Same files listed next run (new R process: no memo): the extract, no download.
  rm(list = ls(.ccd_nces_cache), envir = .ccd_nces_cache)
  seen$urls <- character(0)
  again <- find_latest_ccd_directory_year("56", start_year = 2025, years_back = 2, store = store)
  expect_equal(sum(grepl("\\.zip$", seen$urls)), 0)
  expect_equal(again$data$teachers_total_fte, l$data$teachers_total_fte)
  expect_equal(again$data$leaid, l$data$leaid)

  # An extract from other files (a new release) is rebuilt.
  k <- utils::read.csv(store, colClasses = c(leaid = "character")); k$CCD_Files <- "older files"
  utils::write.csv(k, store, row.names = FALSE)
  rm(list = ls(.ccd_nces_cache), envir = .ccd_nces_cache)
  seen$urls <- character(0)
  find_latest_ccd_directory_year("56", start_year = 2025, years_back = 2, store = store)
  expect_equal(sum(grepl("\\.zip$", seen$urls)), 4)
  expect_false(identical(unique(utils::read.csv(store)$CCD_Files), "older files"))
})

test_that("no year in range lists the files: NA year and no rows; a failed request stops", {
  rm(list = ls(.ccd_nces_cache), envir = .ccd_nces_cache)
  local_mocked_bindings(perform_with_retry = nces_double())
  l <- find_latest_ccd_directory_year("56", start_year = 2025, years_back = 0, store = NULL)
  expect_true(is.na(l$year)); expect_equal(nrow(l$data), 0)
  local_mocked_bindings(perform_with_retry = function(req, ...) stop("HTTP 503"))
  expect_error(find_latest_ccd_directory_year("56", store = NULL), "503")
})
