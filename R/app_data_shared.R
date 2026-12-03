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

  out$source_dates <- tryCatch(utils::read.csv(p("source_retrieved_dates.csv"), stringsAsFactors = FALSE, colClasses = "character"),
                               error = function(e) data.frame(Source = character(0), Retrieved = character(0)))
  out
}
