# The tables every state's app.R read with the same code (app data-loading move, slice 2a, 2026-12-03). Each block
# below is the apps' code as it was in Montana's, Wyoming's and Utah's app.R (identical in all three), with the
# calls namespaced. The state's own tables (its postings, maps and summaries) stay in its app.R.

# read.csv() of one of the app's files, padded and noted through `on_missing` when columns are missing, with
# Archive_Date as a Date and the last run of each week kept.
read_weekly_app_file <- function(path, file, required, on_missing) {
  utils::read.csv(path, fileEncoding = "UTF-8", stringsAsFactors = FALSE) %>%
    validate_and_pad_schema(required, file, on_missing = on_missing) %>%
    dplyr::mutate(Archive_Date = as.Date(Archive_Date)) %>%
    latest_snapshot_per_week()
}

#' Read the dashboard tables every state shares
#'
#' Reads the app files whose loading code is the same in every state's `app.R` and returns them by the names
#' the apps and [dashboard_server_shared()] use. Call it in `app.R` before the state's own tables (the K-12
#' postings use `first_seen_table`), e.g. `list2env(read_dashboard_tables(on_missing = note_load_issue),
#' environment())`.
#'
#' @param app_dir The app's folder (the files are read from it).
#' @param on_missing Called with a message when a file lacks required columns (the app's `note_load_issue()`),
#'   as in [validate_and_pad_schema()].
#' @return A named list: `first_seen_table` (or `NULL`), `qcew_school_pay`, `he_institution_weekly_totals`,
#'   `k12_jobtype_weekly_totals`, `he_jobtype_weekly_totals`, `data_dictionary`, `he_job_duration_spells`,
#'   `listing_durations_k12` and `listing_durations_he` (`NULL` when the file isn't there),
#'   `henowsum_he`, `he_history` (faculty postings, with `Appointment`), `k12_recent` and `he_recent` (`NULL`
#'   unless the file holds at least two runs), `he_new_this_week`, `he_faculty_current_counts`, `source_dates`.
#' @export
read_dashboard_tables <- function(app_dir = ".", on_missing = NULL) {
  p <- function(f) file.path(app_dir, f)
  out <- list()

  out["first_seen_table"] <- list(tryCatch(
    utils::read.csv(p("posting_first_seen.csv"), colClasses = "character", fileEncoding = "UTF-8"),
    error = function(e) NULL, warning = function(w) NULL))

  out$qcew_school_pay <- if (file.exists(p("qcew_county_school_pay.csv"))) {
    utils::read.csv(p("qcew_county_school_pay.csv"), stringsAsFactors = FALSE, colClasses = c(Year = "character"))
  } else {
    data.frame(County = character(0), Avg_Annual_Pay = numeric(0), Year = character(0))
  }

  out$he_institution_weekly_totals <- utils::read.csv(p("he_institution_weekly_totals.csv"), fileEncoding = "UTF-8") %>%
    validate_and_pad_schema(c("Institution", "Archive_Date", "n", "n_not_marked"), "he_institution_weekly_totals.csv",
                            on_missing = on_missing) %>%
    dplyr::mutate(Archive_Date = as.Date(Archive_Date)) %>%
    latest_snapshot_per_week()

  for (f in c("k12_jobtype_weekly_totals", "he_jobtype_weekly_totals")) {
    out[[f]] <- read_weekly_app_file(p(paste0(f, ".csv")), paste0(f, ".csv"),
                                     c("Job_Type", "Archive_Date", "n", "n_not_marked"), on_missing)
  }

  out$data_dictionary <- if (file.exists(p("data_dictionary.csv"))) {
    utils::read.csv(p("data_dictionary.csv"), stringsAsFactors = FALSE)
  } else {
    data.frame(Dataset = character(0), File_Name = character(0), Column_Name = character(0),
               Data_Type = character(0), Primary_Authority = character(0), Definition = character(0))
  }

  out$he_job_duration_spells <- if (file.exists(p("he_job_duration_spells.csv"))) {
    relabel_spell_status(utils::read.csv(p("he_job_duration_spells.csv"), fileEncoding = "UTF-8", stringsAsFactors = FALSE))
  } else {
    data.frame()
  }

  # The Listing Duration tabs' posting rows (listing_duration_rows(); scripts/build_posting_spells.R writes them),
  # NULL when the state doesn't write them yet.
  for (seg in c("k12", "he")) {
    f <- p(paste0("listing_durations_", seg, ".csv"))
    out[paste0("listing_durations_", seg)] <- list(if (file.exists(f)) {
      x <- utils::read.csv(f, fileEncoding = "UTF-8", stringsAsFactors = FALSE,
                           colClasses = c(Start_Date = "character", End_Date = "character"))
      x$Event <- as.logical(x$Event); x$Standing <- as.logical(x$Standing); x$In_Durations <- as.logical(x$In_Durations)
      x
    } else NULL)
  }

  out$henowsum_he <- utils::read.csv(p("allnow_he.csv")) %>%
    validate_and_pad_schema(c("Category", "Job_Type", "Sum", "Institution"), "allnow_he.csv", on_missing = on_missing) %>%
    dplyr::filter(Category != "Uncategorized")

  out$he_history <- utils::read.csv(p("facultydata.csv"), fileEncoding = "UTF-8") %>%
    validate_and_pad_schema(c("Title", "Location", "Institution", "Link", "Archive_Date", "Job_Type", "Category"),
                            "facultydata.csv", on_missing = on_missing) %>%
    dplyr::mutate(Archive_Date = as.Date(Archive_Date)) %>%
    latest_snapshot_per_week() %>%
    dplyr::filter(Job_Type %in% c("Instructor/Teacher/Faculty", "Adjunct/Part-Time Faculty")) %>%
    dplyr::mutate(Appointment = dplyr::recode(
      Job_Type,
      "Instructor/Teacher/Faculty" = "Faculty/instructor (non-adjunct)",
      "Adjunct/Part-Time Faculty" = "Adjunct/part-time faculty"
    ))

  read_recent_postings <- function(f) {
    d <- tryCatch(utils::read.csv(f, colClasses = "character", fileEncoding = "UTF-8"), error = function(e) NULL)
    if (!is.null(d) && length(unique(d$Archive_Date)) >= 2) d else NULL
  }
  out["k12_recent"] <- list(read_recent_postings(p("k12_recent_postings.csv")))
  out["he_recent"] <- list(read_recent_postings(p("he_recent_postings.csv")))
  out$he_new_this_week <- find_he_new_postings(if (is.null(out$he_recent)) out$he_history else out$he_recent)

  out$he_faculty_current_counts <- out$he_history %>%
    dplyr::filter(Archive_Date == max(Archive_Date), Job_Type == "Instructor/Teacher/Faculty") %>%
    dplyr::count(Institution, name = "FacultyCurrentCount")

  # The boards not read, or read in part (boards_not_read.csv, 0.201.0); NULL when the file isn't there.
  out["boards_not_read"] <- list(tryCatch(
    utils::read.csv(p("boards_not_read.csv"), colClasses = "character", fileEncoding = "UTF-8"),
    error = function(e) NULL, warning = function(w) NULL))
  out$source_dates <- tryCatch(utils::read.csv(p("source_retrieved_dates.csv"), stringsAsFactors = FALSE, colClasses = "character"),
                               error = function(e) data.frame(Source = character(0), Retrieved = character(0)))
  out
}

# The frames every state's app.R derived from its own tables with the same code (slice 2b, 2026-12-03). Each
# function is the apps' code as it was in Montana's, Wyoming's and Utah's app.R (identical in all three), with the
# calls namespaced; the app keeps the objects under the same names (list2env() for the ones returning a list).

#' Frames every state's app derives the same way
#'
#' Helpers for the app objects whose code was the same in every state's `app.R`, each called at the point in
#' `app.R` where that code was:
#'
#' - `place_he_campuses(ccdata)`: names each college posting's map dot (`.Map_Name`, a branch campus when its town
#'   has coordinates, else the institution) and returns `ccdata`, `he_campus_points` (one row per placed campus)
#'   and `he_unplaced_n` (postings that name no in-state town).
#' - `he_salary_lookup_table(mapdata2_he)`: the IPEDS average salary per institution, with its display column.
#' - `trend_aggregates(k12sum, hesum_he)`: `last_refreshed_date` and the collapsed trend tables `k12sum_agg`,
#'   `hesum_he_agg`.
#' - `k12_map_counts(combineddata, k12_new_this_week)`, `he_map_counts(ccdata, he_new_this_week)`: the map's
#'   current counts, sample titles and new-this-week counts per district or map dot.
#' - `he_county_context_table(map_k12, map_he)`: one row of county context (ACS) per county.
#' - `add_he_campus_dots(map_he, map_he_campus)`: `he_other_site_counts` and `map_he` with the campus dots
#'   appended and the main dot's note on openings at other sites.
#' - `map_scales(map_k12, map_he)`: `combined_map_data`, `vacancy_rate_domain` and `vacancy_rate_palette`.
#' - `dashboard_theme()`: the apps' `bslib` theme.
#'
#' @param ccdata The current college postings.
#' @param mapdata2_he The college map table (`salarymap.csv`).
#' @param k12sum,hesum_he The weekly K-12 and college category totals.
#' @param combineddata The current K-12 postings.
#' @param k12_new_this_week,he_new_this_week The postings new in the latest run.
#' @param map_k12,map_he The K-12 and college map rows.
#' @param map_he_campus The branch-campus map rows.
#' @return A named list of the objects above, or for `he_salary_lookup_table()`, `he_county_context_table()` and
#'   `dashboard_theme()` the one object.
#' @name dashboard_derived_frames
NULL

#' @rdname dashboard_derived_frames
#' @export
place_he_campuses <- function(ccdata) {
  ccdata$.Map_Name <- he_map_name(ccdata$Institution, ccdata$Campus_Town)
  he_campus_points <- ccdata %>%
    dplyr::filter(!is.na(Campus_Town), !is.na(Campus_Latitude), !is.na(Campus_Longitude)) %>%
    dplyr::distinct(.Map_Name, Institution, Campus_Town, Campus_County, Campus_Latitude, Campus_Longitude)
  ccdata$.Map_Name <- ifelse(ccdata$.Map_Name %in% he_campus_points$.Map_Name, ccdata$.Map_Name, ccdata$Institution)
  list(ccdata = ccdata, he_campus_points = he_campus_points,
       he_unplaced_n = sum(ccdata$Place_Basis %in% c("no_town", "out_of_state")))
}

#' @rdname dashboard_derived_frames
#' @export
he_salary_lookup_table <- function(mapdata2_he) {
  mapdata2_he %>%
    dplyr::select(Name, Faculty_Avg_Salary) %>%
    dplyr::mutate(
      `Avg. Salary, Full-Time Instructional Staff (IPEDS)` = ifelse(
        is.na(Faculty_Avg_Salary),
        "\u2014",
        scales::dollar(Faculty_Avg_Salary, accuracy = 1)
      )
    )
}

#' @rdname dashboard_derived_frames
#' @export
trend_aggregates <- function(k12sum, hesum_he) {
  list(
    last_refreshed_date = format(max(k12sum$Archive_Date, hesum_he$Archive_Date, na.rm = TRUE), "%B %d, %Y"),
    k12sum_agg = k12sum %>%
      dplyr::mutate(Broad_Category = dplyr::recode(Broad_Category, !!!k12_collapse_map)) %>%
      dplyr::group_by(Broad_Category, Archive_Date, District) %>%
      dplyr::summarize(sum = sum(sum), .groups = "drop"),
    hesum_he_agg = hesum_he %>%
      dplyr::mutate(Category = dplyr::recode(as.character(Category), !!!he_collapse_map)) %>%
      dplyr::group_by(Category, Archive_Date, Institution, Job_Type) %>%
      dplyr::summarize(sum = sum(sum), .groups = "drop")
  )
}

#' @rdname dashboard_derived_frames
#' @export
k12_map_counts <- function(combineddata, k12_new_this_week) {
  list(
    k12_current_counts = combineddata %>% dplyr::count(District, name = "CurrentCount"),
    k12_sample_titles = combineddata %>%
      dplyr::group_by(District) %>%
      dplyr::summarize(SampleTitles = paste(utils::head(Title, 3), collapse = "; "), .groups = "drop"),
    k12_weekly_new = k12_new_this_week %>% dplyr::count(District, name = "WeeklyNew")
  )
}

#' @rdname dashboard_derived_frames
#' @export
he_map_counts <- function(ccdata, he_new_this_week) {
  list(
    he_current_counts = ccdata %>% dplyr::count(Institution = .Map_Name, name = "CurrentCount"),
    he_sample_titles = ccdata %>%
      dplyr::group_by(Institution = .Map_Name) %>%
      dplyr::summarize(SampleTitles = paste(utils::head(Title, 3), collapse = "; "), .groups = "drop"),
    he_weekly_new = he_new_this_week %>%
      dplyr::left_join(ccdata %>% dplyr::distinct(Institution, Title, Location, .Map_Name) %>%
                         dplyr::distinct(Institution, Title, Location, .keep_all = TRUE),
                       by = c("Institution", "Title", "Location")) %>%
      dplyr::count(Institution = dplyr::coalesce(.Map_Name, Institution), name = "WeeklyNew")
  )
}

#' @rdname dashboard_derived_frames
#' @export
he_county_context_table <- function(map_k12, map_he) {
  dplyr::bind_rows(map_k12, map_he) %>%
    dplyr::filter(!is.na(County), !is.na(Median_Household_Income)) %>%
    dplyr::distinct(County, .keep_all = TRUE) %>%
    dplyr::select(County, Median_Household_Income, Median_Gross_Rent, Mining_Employment_Share, Population_Change_Pct,
                  ACS_Year, Median_Household_Income_MOE, Median_Gross_Rent_MOE, Mining_Employment_Share_MOE)
}

#' @rdname dashboard_derived_frames
#' @export
add_he_campus_dots <- function(map_he, map_he_campus) {
  he_other_site_counts <- map_he_campus %>%
    dplyr::group_by(Campus_Of) %>%
    dplyr::summarize(n = sum(CurrentCount), .groups = "drop")
  map_he <- map_he %>%
    dplyr::mutate(Campus_Of = NA_character_,
                  Campus_Note = {
                    n <- he_other_site_counts$n[match(Name, he_other_site_counts$Campus_Of)]
                    ifelse(!is.na(n) & n > 0, paste0("Plus ", n, " opening", ifelse(n == 1, "", "s"),
                                                     " at other campuses or sites (their own dots)."), NA_character_)
                  }) %>%
    dplyr::bind_rows(map_he_campus)
  list(he_other_site_counts = he_other_site_counts, map_he = map_he)
}

#' @rdname dashboard_derived_frames
#' @export
map_scales <- function(map_k12, map_he) {
  if (!requireNamespace("leaflet", quietly = TRUE)) stop("map_scales() needs the leaflet package.", call. = FALSE)
  combined_map_data <- dplyr::bind_rows(map_k12, map_he)
  vacancy_rate_domain <- compute_vacancy_rate_domain(combined_map_data$Vacancy_Rate)
  list(combined_map_data = combined_map_data, vacancy_rate_domain = vacancy_rate_domain,
       vacancy_rate_palette = leaflet::colorNumeric(palette = "YlOrRd", domain = vacancy_rate_domain,
                                                    na.color = "#9e9e9e"))
}

#' @rdname dashboard_derived_frames
#' @export
dashboard_theme <- function() {
  if (!requireNamespace("bslib", quietly = TRUE)) stop("dashboard_theme() needs the bslib package.", call. = FALSE)
  bslib::bs_theme(
    version = 5,
    preset = "shiny",
    primary = "#2a78d6",
    base_font = bslib::font_collection(bslib::font_google("Inter", local = FALSE), "system-ui", "-apple-system",
                                       "Segoe UI", "Roboto", "sans-serif"),
    "font-size-base" = "0.925rem"
  )
}
