# ---------------------------------------------------------------------------
# NCES Common Core of Data: the school directory from NCES's own files
# ---------------------------------------------------------------------------
#
# Step 2 of the rebuild on the agencies' own files (Urban Institute's robots.txt disallows /api/; Mike 2026-12-14).
# [fetch_ccd_school_directory()] keeps Urban's column names, so its callers (the lunch share, the district towns and
# Wyoming's school-level staffing) are unchanged:
#   - directory (ccd_sch_029): `ncessch` (NCESSCH), `leaid` (LEAID), `school_name` (SCH_NAME), `state_location`
#     (LSTATE), `city_location` (LCITY);
#   - membership (052, long): `enrollment`, the "Derived - Education Unit Total minus Adult Education Count" row (the
#     one the district reader uses);
#   - staff (059): `teachers_fte` (TEACHERS);
#   - lunch program eligibility (033, long): `free_or_reduced_price_lunch`, the "Free and Reduced-price Lunch Table" /
#     "No Category Codes" row.
# Measured 12-14 on 2024-25 against the committed tables built from Urban's 2024 school directory
# (claude-notes/2026-12-14_nces-ccd-school/): lunch shares MT 195/195, WY 43/43, UT 118/118 and school towns
# 484/63/161 identical; Wyoming's school-level enrollment identical, teacher FTE with NCES's decimals where Urban
# truncated (as for districts, Mike 12-14).
#
# The membership CSV is 2.3 GB unzipped, which R's unz() cannot read (it returns no lines), so the school files are
# streamed through the `unzip` program and filtered by `awk` before R parses them. A run asks NCES's file list (small
# requests) for each year it needs and downloads that year's files (about 225 MB) only when they differ from the ones
# behind the state's extract (`ccd_schools.csv` in the app folder, committed by the weekly run), which keeps one
# block of rows per year read.

#' `CCD_SCHOOL_FILE_CODES`
#'
#' NCES's numbers for the four school files: directory, membership, staff, lunch program eligibility.
#' @keywords internal
CCD_SCHOOL_FILE_CODES <- c(directory = "029", membership = "052", staff = "059", lunch = "033")

#' `CCD_SCHOOL_STORE_FILE`
#'
#' The state's extract of the school directory, in the app folder.
#' @keywords internal
CCD_SCHOOL_STORE_FILE <- "ccd_schools.csv"

#' `CCD_SCHOOL_STORE_YEARS`
#'
#' Years of school rows the extract keeps, counting back from the newest one in it (the lunch share searches 4 back).
#' @keywords internal
CCD_SCHOOL_STORE_YEARS <- 6L

#' The school files in an NCES file listing
#'
#' The directory, membership, staff and lunch zips in the JSON `ccd/datatables/api/File/0/0/<year id>/0/0/0` returns
#' (level 0: every level); where a year lists more than one version of a file, the highest (`2a` over `1a`).
#' @param json_text The listing's text.
#' @return Named character vector (`directory`, `membership`, `staff`, `lunch`), `NA` for a file not listed.
#' @keywords internal
parse_nces_ccd_school_files <- function(json_text) {
  urls <- unique(regmatches(json_text, gregexpr(
    "https://nces\\.ed\\.gov/ccd/Data/zip/ccd_sch_[0-9]{3}_[0-9]{4}_[a-z]_[0-9][a-z]_[0-9]+\\.zip", json_text))[[1]])
  vapply(CCD_SCHOOL_FILE_CODES, function(code) {
    u <- urls[grepl(paste0("/ccd_sch_", code, "_"), urls, fixed = TRUE)]
    if (!length(u)) return(NA_character_)
    u[order(sub("^.*_([0-9][a-z])_[0-9]+\\.zip$", "\\1", u), decreasing = TRUE)][1]
  }, character(1))
}

#' NCES's school files for one school year
#'
#' Looks the year up in NCES's file-list lookup (years named by the fall, 2024 = 2024-25, as Urban's were) and asks
#' for that year's listing.
#' @param year School year (fall).
#' @return Named character vector as [parse_nces_ccd_school_files()]; all `NA` when NCES lists no such year.
#' @keywords internal
nces_ccd_school_files <- function(year) {
  get_text <- function(url) httr2::resp_body_string(perform_with_retry(edjobs_request(url)))
  years <- jsonlite::fromJSON(get_text(paste0(NCES_CCD_FILES_API, "/Lookup/")))$schoolYears
  id <- years$id[!is.na(years$schoolYearShort) & years$schoolYearShort == as.character(year)]
  if (!length(id)) return(setNames(rep(NA_character_, length(CCD_SCHOOL_FILE_CODES)), names(CCD_SCHOOL_FILE_CODES)))
  parse_nces_ccd_school_files(get_text(sprintf("%s/File/0/0/%d/0/0/0", NCES_CCD_FILES_API, id[1])))
}

# The header and the rows of a zipped CSV that contain `keep` (fixed text; NULL keeps every row), all as text.
# Streamed through `unzip -p` and `awk`, since unz() reads nothing from NCES's 2.3 GB school membership CSV.
read_zip_csv_unzip <- function(zip, keep = NULL) {
  if (!nzchar(Sys.which("unzip")) || !nzchar(Sys.which("awk")))
    stop("reading NCES's school files needs the `unzip` and `awk` programs")
  member <- utils::unzip(zip, list = TRUE)$Name
  member <- member[grepl("\\.csv$", member, ignore.case = TRUE)][1]
  if (is.na(member)) stop("no CSV inside ", basename(zip))
  filter <- if (is.null(keep)) "" else sprintf(" | awk -v s=%s 'NR==1 || index($0, s)'", shQuote(keep))
  utils::read.csv(pipe(sprintf("unzip -p %s %s%s", shQuote(zip), shQuote(member), filter)), colClasses = "character",
                  na.strings = "", check.names = FALSE, encoding = "UTF-8")
}

#' Build a state's school directory from NCES's files
#'
#' Urban's column names (see the file's header): the state's schools plus the Bureau of Indian Education's (FIPS 59)
#' located in it, as [read_nces_ccd_districts()] does for districts.
#' @param paths Named zip paths: `directory`, `membership`, `staff`, `lunch`.
#' @param fips Two-digit state FIPS code.
#' @return Data frame, one row per school.
#' @keywords internal
read_nces_ccd_schools <- function(paths, fips) {
  fips <- sprintf("%02d", as.integer(fips))
  dir <- read_zip_csv_unzip(paths[["directory"]])
  st <- names(sort(table(dir$ST[dir$FIPST == fips]), decreasing = TRUE))[1]
  if (is.na(st)) stop("NCES school directory has no rows for FIPS ", fips)
  dir <- dir[dir$FIPST == fips | (dir$FIPST == "59" & dir$LSTATE %in% st), , drop = FALSE]
  num <- function(x) suppressWarnings(as.numeric(x))

  mem_row <- "Derived - Education Unit Total minus Adult Education Count"
  mem <- read_zip_csv_unzip(paths[["membership"]], mem_row)
  mem <- mem[mem$TOTAL_INDICATOR == mem_row, , drop = FALSE]
  stf <- read_zip_csv_unzip(paths[["staff"]])
  lun <- read_zip_csv_unzip(paths[["lunch"]], "No Category Codes")
  lun <- lun[lun$DATA_GROUP == "Free and Reduced-price Lunch Table" & lun$LUNCH_PROGRAM == "No Category Codes", ,
             drop = FALSE]

  data.frame(ncessch = dir$NCESSCH, leaid = dir$LEAID, school_name = dir$SCH_NAME, fips = as.integer(dir$FIPST),
             state_location = dir$LSTATE, city_location = dir$LCITY,
             enrollment = num(mem$STUDENT_COUNT[match(dir$NCESSCH, mem$NCESSCH)]),
             teachers_fte = num(stf$TEACHERS[match(dir$NCESSCH, stf$NCESSCH)]),
             free_or_reduced_price_lunch = num(lun$STUDENT_COUNT[match(dir$NCESSCH, lun$NCESSCH)]),
             stringsAsFactors = FALSE)
}

#' Where a state's school extract is kept
#'
#' `ccd_schools.csv` in the state config's app folder; `NULL` (nothing kept) with no config or no such folder.
#' @return A path, or `NULL`.
#' @keywords internal
ccd_school_store <- function() {
  config <- current_state_config()
  if (is.null(config) || !dir.exists(config$app_dir)) return(NULL)
  file.path(config$app_dir, CCD_SCHOOL_STORE_FILE)
}

#' The school directory for one year, downloading only when NCES lists new files
#'
#' Asks NCES's file list for the year ([nces_ccd_school_files()]). When `store` holds rows for that year built from the
#' same files (its `CCD_Files` column), those are returned with no download; otherwise the four files are downloaded,
#' the state's rows built ([read_nces_ccd_schools()]) and written into `store` in place of that year's old rows. Built
#' rows are kept for the rest of the R process. A failed request stops with its error.
#' @param fips State FIPS code.
#' @param year School year (fall).
#' @param store The extract's path ([ccd_school_store()]), or `NULL` to keep none.
#' @return Data frame with `CCD_Year` and `CCD_Files` columns; no rows when NCES doesn't list all four files that year.
#' @keywords internal
nces_ccd_schools <- function(fips, year, store = ccd_school_store()) {
  files <- nces_ccd_school_files(year)
  if (anyNA(files)) return(data.frame())
  key <- paste(basename(files), collapse = " ")
  memo <- paste("schools", sprintf("%02d", as.integer(fips)), key)
  if (!is.null(.ccd_nces_cache[[memo]])) return(.ccd_nces_cache[[memo]])
  kept <- NULL
  if (!is.null(store) && file.exists(store)) {
    kept <- utils::read.csv(store, colClasses = c(ncessch = "character", leaid = "character"),
                            stringsAsFactors = FALSE, encoding = "UTF-8")
  }
  data <- if (!is.null(kept)) kept[kept$CCD_Year %in% year & kept$CCD_Files %in% key, , drop = FALSE]
  if (is.null(data) || !nrow(data)) {
    # NCES served the 192 MB school membership zip in about 10 minutes on 12-14 and slower that night (86 MB in 30).
    zips <- lapply(files, nces_download_zip, timeout = 1800)
    on.exit(unlink(unlist(zips)), add = TRUE)
    data <- read_nces_ccd_schools(unlist(zips), fips)
    data$CCD_Year <- rep(as.integer(year), nrow(data))
    data$CCD_Files <- rep(key, nrow(data))
    if (!is.null(store)) {
      out <- dplyr::bind_rows(if (!is.null(kept)) kept[!kept$CCD_Year %in% year, , drop = FALSE], data)
      out <- out[out$CCD_Year > max(out$CCD_Year) - CCD_SCHOOL_STORE_YEARS, , drop = FALSE]
      out <- out[order(-out$CCD_Year, out$ncessch), , drop = FALSE]
      utils::write.csv(out, store, row.names = FALSE, fileEncoding = "UTF-8")
    }
  }
  rownames(data) <- NULL
  .ccd_nces_cache[[memo]] <- data
  data
}
