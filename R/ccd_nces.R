# ---------------------------------------------------------------------------
# NCES Common Core of Data: the district directory from NCES's own files
# ---------------------------------------------------------------------------
#
# Urban Institute's robots.txt disallows /api/ (2026-12-13), which every Urban call used. Mike 12-14: rebuild the
# reference data on the agencies' own files, for the best data. This is the district directory, as
# [find_latest_ccd_directory_year()] returns it (Urban's column names, so every caller is unchanged):
#   - NCES CCD district files (nces.ed.gov/ccd/files.asp; robots.txt allows /ccd/Data/ and /ccd/datatables/):
#     directory (ccd_lea_029), membership (052, long), staff (059, long);
#   - NCES EDGE district geocodes (nces.ed.gov/programs/edge) for county, latitude and longitude. EDGE comes out after
#     the CCD files (2025-26 CCD listed 12-14, its EDGE file not yet), so the newest EDGE year at or before the CCD
#     year is used; a district missing from it has no county or coordinates.
# Measured 12-14 on 2024-25 against the committed tables built from Urban's 2024 (claude-notes/2026-12-14_nces-ccd-
# district/): names, towns, counties, coordinates and enrollment identical in MT/WY/UT; Urban truncated teacher FTE to
# a whole number, NCES keeps the decimals (Mike 12-14: keep them); NCES gives MT's Cottonwood Elem its one school.
#
# The national files are large (membership 64 MB zipped, 650 MB unzipped) and change once a year, so a run asks for
# NCES's file list (2-3 small requests) and downloads only when the files listed differ from the ones behind the
# state's stored extract (`ccd_districts.csv` in the app folder, committed by the weekly run).

#' `NCES_CCD_FILES_API`
#' @keywords internal
NCES_CCD_FILES_API <- "https://nces.ed.gov/ccd/datatables/api"

#' `NCES_EDGE_LOCATIONS_PAGE`
#' @keywords internal
NCES_EDGE_LOCATIONS_PAGE <- "https://nces.ed.gov/programs/edge/Geographic/SchoolLocations"

#' `CCD_DISTRICT_FILE_CODES`
#'
#' NCES's numbers for the three district files: directory, membership, staff.
#' @keywords internal
CCD_DISTRICT_FILE_CODES <- c(directory = "029", membership = "052", staff = "059")

#' `CCD_DISTRICT_STORE_FILE`
#'
#' The state's extract of the district directory, in the app folder.
#' @keywords internal
CCD_DISTRICT_STORE_FILE <- "ccd_districts.csv"

# Files built once per R process, by state and file set: the crosswalk, the towns and the teacher FTE all ask.
.ccd_nces_cache <- new.env(parent = emptyenv())

#' The district files in an NCES file listing
#'
#' The directory, membership and staff zips in the JSON `ccd/datatables/api/File/...` returns; where a year lists
#' more than one version of a file, the highest (`2a` over `1a`).
#' @param json_text The listing's text.
#' @return Named character vector (`directory`, `membership`, `staff`), `NA` for a file not listed.
#' @keywords internal
parse_nces_ccd_district_files <- function(json_text) {
  urls <- unique(regmatches(json_text, gregexpr(
    "https://nces\\.ed\\.gov/ccd/Data/zip/ccd_lea_[0-9]{3}_[0-9]{4}_[a-z]_[0-9][a-z]_[0-9]+\\.zip", json_text))[[1]])
  vapply(CCD_DISTRICT_FILE_CODES, function(code) {
    u <- urls[grepl(paste0("/ccd_lea_", code, "_"), urls, fixed = TRUE)]
    if (!length(u)) return(NA_character_)
    u[order(sub("^.*_([0-9][a-z])_[0-9]+\\.zip$", "\\1", u), decreasing = TRUE)][1]
  }, character(1))
}

#' The newest school year NCES lists all three district files for
#'
#' Asks NCES's file list (the one `ccd/files.asp` shows): the school years, then each year's district files, newest
#' first, until one has the directory, membership and staff files. Years are named by the fall (2024 = 2024-25), as
#' Urban's were.
#' @inheritParams find_latest_ccd_directory_year
#' @return `list(year, urls)`; `year` is `NA` when no year in range lists all three.
#' @keywords internal
nces_ccd_district_files <- function(start_year = as.integer(format(Sys.Date(), "%Y")), years_back = 5) {
  get_text <- function(url) httr2::resp_body_string(perform_with_retry(edjobs_request(url)))
  years <- jsonlite::fromJSON(get_text(paste0(NCES_CCD_FILES_API, "/Lookup/")))$schoolYears
  years <- years[!is.na(years$schoolYearShort) & grepl("^[0-9]{4}$", years$schoolYearShort), , drop = FALSE]
  years$year <- as.integer(years$schoolYearShort)
  years <- years[years$year <= start_year & years$year >= start_year - years_back, , drop = FALSE]
  for (i in order(years$year, decreasing = TRUE)) {
    urls <- parse_nces_ccd_district_files(get_text(sprintf("%s/File/0/0/%d/7/0/0", NCES_CCD_FILES_API, years$id[i])))
    if (!anyNA(urls)) return(list(year = years$year[i], urls = urls))
  }
  list(year = NA_integer_, urls = setNames(rep(NA_character_, 3), names(CCD_DISTRICT_FILE_CODES)))
}

#' The newest EDGE district geocode file at or before a year
#'
#' From the links on NCES's EDGE school-locations page; links inside HTML comments (files announced, not yet out) don't
#' count.
#' @param html The page's HTML.
#' @param year The CCD year (fall).
#' @return The file's URL, or `NA` when none is listed at or before `year`.
#' @keywords internal
parse_nces_edge_lea_url <- function(html, year) {
  html <- gsub("<!--.*?-->", "", html, perl = TRUE)
  m <- unique(regmatches(html, gregexpr("/programs/edge/data/EDGE_GEOCODE_PUBLICLEA_[0-9]{4}\\.zip", html))[[1]])
  if (!length(m)) return(NA_character_)
  y <- 2000L + as.integer(substr(sub("^.*PUBLICLEA_", "", m), 1, 2))
  ok <- y <= year
  if (!any(ok)) return(NA_character_)
  paste0("https://nces.ed.gov", m[ok][which.max(y[ok])])
}

#' Download an NCES zip to a temporary file
#' @param url The zip's URL.
#' @param timeout Seconds allowed for the download.
#' @return The file's path.
#' @keywords internal
nces_download_zip <- function(url, timeout = 900) {
  path <- tempfile(fileext = ".zip")
  perform_with_retry(edjobs_request(url), path = path, timeout = timeout)
  path
}

# The rows of a CSV inside a zip whose line contains `keep` (fixed text), read in chunks so a 650 MB file is never
# held whole; all as text. The header always comes along.
read_zip_csv_lines <- function(zip, keep, chunk = 200000L) {
  member <- utils::unzip(zip, list = TRUE)$Name
  member <- member[grepl("\\.csv$", member, ignore.case = TRUE)][1]
  if (is.na(member)) stop("no CSV inside ", basename(zip))
  con <- unz(zip, member, open = "r", encoding = "UTF-8")
  on.exit(close(con))
  header <- readLines(con, n = 1L, warn = FALSE)
  kept <- character(0)
  repeat {
    lines <- readLines(con, n = chunk, warn = FALSE)
    if (!length(lines)) break
    kept <- c(kept, if (is.null(keep)) lines else lines[grepl(keep, lines, fixed = TRUE)])
  }
  utils::read.csv(text = c(header, kept), colClasses = "character", na.strings = "", check.names = FALSE,
                  encoding = "UTF-8")
}

#' Build a state's district directory from NCES's files
#'
#' Urban's column names, so [find_latest_ccd_directory_year()]'s callers are unchanged: `leaid`, `lea_name`, `fips`,
#' `state_location`, `agency_type` (LEA_TYPE), `number_of_schools` (OPERATIONAL_SCHOOLS), `city_location` (LCITY),
#' `county_name`, `latitude`, `longitude` (EDGE), `enrollment` (membership "Derived - Education Unit Total minus
#' Adult Education Count"), `teachers_total_fte` (staff "Teachers"). The state's rows plus the Bureau of Indian
#' Education's (FIPS 59) located in it, as [read_nces_ccd_schools()] does for schools.
#' @param paths Named zip paths: `directory`, `membership`, `staff`, and `edge` (or `NA`: no county or coordinates).
#' @param fips Two-digit state FIPS code.
#' @return Data frame, one row per district.
#' @keywords internal
read_nces_ccd_districts <- function(paths, fips) {
  fips <- sprintf("%02d", as.integer(fips))
  dir <- read_zip_csv_lines(paths[["directory"]], NULL)
  st <- names(sort(table(dir$ST[dir$FIPST == fips]), decreasing = TRUE))[1]
  if (is.na(st)) stop("NCES district directory has no rows for FIPS ", fips)
  dir <- dir[dir$FIPST == fips | (dir$FIPST == "59" & dir$LSTATE %in% st), , drop = FALSE]
  num <- function(x) suppressWarnings(as.numeric(x))

  mem <- read_zip_csv_lines(paths[["membership"]], "Derived - Education Unit Total minus Adult Education Count")
  mem <- mem[mem$TOTAL_INDICATOR == "Derived - Education Unit Total minus Adult Education Count", , drop = FALSE]
  stf <- read_zip_csv_lines(paths[["staff"]], ",Teachers,")
  stf <- stf[stf$STAFF == "Teachers", , drop = FALSE]

  out <- data.frame(leaid = dir$LEAID, lea_name = dir$LEA_NAME, fips = as.integer(dir$FIPST),
                    state_location = dir$LSTATE, agency_type = as.integer(dir$LEA_TYPE),
                    number_of_schools = num(dir$OPERATIONAL_SCHOOLS), city_location = dir$LCITY,
                    stringsAsFactors = FALSE)
  out$county_name <- NA_character_; out$latitude <- NA_real_; out$longitude <- NA_real_
  if (!is.na(paths[["edge"]])) {
    member <- utils::unzip(paths[["edge"]], list = TRUE)$Name
    member <- member[grepl("PUBLICLEA_[0-9]{4}\\.xlsx$", member, ignore.case = TRUE)][1]
    if (is.na(member)) stop("no EDGE xlsx inside ", basename(paths[["edge"]]))
    exdir <- tempfile("edge"); on.exit(unlink(exdir, recursive = TRUE), add = TRUE)
    utils::unzip(paths[["edge"]], files = member, exdir = exdir, junkpaths = TRUE)
    edge <- readxl::read_excel(file.path(exdir, basename(member)), col_types = "text")
    i <- match(out$leaid, edge$LEAID)
    out$county_name <- edge$NMCNTY[i]; out$latitude <- num(edge$LAT[i]); out$longitude <- num(edge$LON[i])
  }
  out$enrollment <- num(mem$STUDENT_COUNT[match(out$leaid, mem$LEAID)])
  out$teachers_total_fte <- num(stf$STAFF_COUNT[match(out$leaid, stf$LEAID)])
  out
}

#' Where a state's district extract is kept
#'
#' `ccd_districts.csv` in the state config's app folder; `NULL` (nothing kept) with no config or no such folder.
#' @return A path, or `NULL`.
#' @keywords internal
ccd_district_store <- function() {
  config <- current_state_config()
  if (is.null(config) || !dir.exists(config$app_dir)) return(NULL)
  file.path(config$app_dir, CCD_DISTRICT_STORE_FILE)
}

#' The district directory for the newest NCES year, downloading only when NCES lists new files
#'
#' Asks NCES's file lists ([nces_ccd_district_files()], [parse_nces_edge_lea_url()]). When `store` holds an extract
#' built from the same files (its `CCD_Files` column), that is returned with no download; otherwise the files are
#' downloaded, the state's rows built ([read_nces_ccd_districts()]) and written to `store`. Built rows are kept for the
#' rest of the R process. A failed request stops with its error, as Urban's did (the caller's safe_scrape() or
#' tryCatch() keeps last run's values).
#' @inheritParams find_latest_ccd_directory_year
#' @param store The extract's path ([ccd_district_store()]), or `NULL` to keep none.
#' @return `list(year, data)`, `data` with a `CCD_Files` column; `list(year = NA, data = data.frame())` when no year in
#'   range lists all three files.
#' @keywords internal
nces_ccd_districts <- function(fips, start_year = as.integer(format(Sys.Date(), "%Y")), years_back = 5,
                               store = ccd_district_store()) {
  files <- nces_ccd_district_files(start_year, years_back)
  if (is.na(files$year)) return(list(year = NA_integer_, data = data.frame()))
  edge_html <- httr2::resp_body_string(perform_with_retry(edjobs_request(NCES_EDGE_LOCATIONS_PAGE)))
  edge <- parse_nces_edge_lea_url(edge_html, files$year)
  key <- paste(basename(c(files$urls, if (!is.na(edge)) edge)), collapse = " ")
  memo <- paste(sprintf("%02d", as.integer(fips)), key)
  if (!is.null(.ccd_nces_cache[[memo]])) return(list(year = files$year, data = .ccd_nces_cache[[memo]]))
  data <- NULL
  if (!is.null(store) && file.exists(store)) {
    kept <- utils::read.csv(store, colClasses = c(leaid = "character"), stringsAsFactors = FALSE, encoding = "UTF-8")
    if (nrow(kept) && identical(unique(kept$CCD_Files), key)) data <- kept
  }
  if (is.null(data)) {
    zips <- lapply(files$urls, nces_download_zip)
    on.exit(unlink(unlist(zips)), add = TRUE)
    paths <- c(unlist(zips), edge = NA_character_)
    if (!is.na(edge)) { paths[["edge"]] <- nces_download_zip(edge); on.exit(unlink(paths[["edge"]]), add = TRUE) }
    data <- read_nces_ccd_districts(paths, fips)
    data$CCD_Year <- files$year
    data$CCD_Files <- key
    if (!is.null(store)) utils::write.csv(data, store, row.names = FALSE, fileEncoding = "UTF-8")
  }
  .ccd_nces_cache[[memo]] <- data
  list(year = files$year, data = data)
}
