# The map rows every state's app.R built with the same joins and the same shared columns (app data-loading move,
# slice 4, 2026-12-03; measured in the workspace's claude-notes/2026-12-03_slice4-what-is-still-state-specific.md).
# A state's own pay and finance columns are `columns`; Wyoming's pooled Sheridan/Gillette vacancy rate and each
# state's college coverage label are arguments. The other segment's columns are not filled in here: map_scales()
# and the other bind_rows() calls fill them with NA of the right type, as the hand-written NA columns did.

# Columns both segments carry, after Name ... Link and the state's own columns.
MAP_SHARED_COLUMNS <- c(
  "Salary_Year", "Salary_Source",
  "Faculty_Avg_Salary", "Faculty_Avg_Salary_Professor", "Faculty_Count", "Faculty_Avg_Salary_Y1Ago",
  "Faculty_Avg_Salary_Y2Ago",
  "Vacancy_Rate", "Vacancy_Numerator", "Vacancy_Denominator", "Vacancy_Rate_Shared", "County", "Data_Coverage",
  "Enrollment", "Students_Per_Teacher", "Students_Per_Teacher_Note", "Enrollment_Change_Pct", "Pell_Recipient_Share",
  "Pell_Year",
  "Median_Household_Income", "Median_Gross_Rent", "Mining_Employment_Share", "Population_Change_Pct", "ACS_Year",
  "Median_Household_Income_MOE", "Median_Gross_Rent_MOE", "Mining_Employment_Share_MOE",
  "Child_Poverty_Rate", "Child_Poverty_Low", "Child_Poverty_High", "SAIPE_Year", "Child_Poverty_Basis",
  "Free_Reduced_Lunch_Share", "FRL_Year"
)

map_frame_select <- function(df, columns, vacancy_rate_shared) {
  shared <- if (vacancy_rate_shared) MAP_SHARED_COLUMNS else setdiff(MAP_SHARED_COLUMNS, "Vacancy_Rate_Shared")
  head <- c("Name", "Longitude", "Latitude", "Type", "CurrentCount", "WeeklyNew", "SampleTitles", "Link")
  dplyr::select(df, dplyr::all_of(unique(c(head, columns, shared))))
}

#' Map rows for districts and colleges
#'
#' One row per district or college on the map, with its current openings, new-this-week count, sample titles,
#' teacher or faculty vacancy rate, students per teacher, and the columns the map popups, the Districts and
#' Colleges tabs and the compare plots read. The columns the other segment has (a college's faculty pay on a
#' district row, a district's child poverty on a college row) are `NA`.
#'
#' - `k12_map_rows()`: the district map table (`salarymap2.csv`) with the counts from [k12_map_counts()] and
#'   `k12_teacher_current_counts` ([k12_history_tables()]). Vacancy rate is current teaching postings over teacher
#'   FTE where FTE is at least `VACANCY_RATE_MIN_FTE`.
#' - `he_map_rows()`: the college map table (`salarymap.csv`) with the counts from [he_map_counts()] and
#'   `he_faculty_current_counts` ([read_dashboard_tables()]). Vacancy rate is current faculty postings over the
#'   IPEDS instructional staff count. With `share_rate_by_salary_note = TRUE`, the colleges with a `Salary_Note`
#'   (Wyoming: Sheridan and Gillette, which IPEDS reports as one) all show their pooled postings over the one shared
#'   count, flagged `Vacancy_Rate_Shared`.
#'
#' @param mapdata2_k12,mapdata2_he The state's district or college map table.
#' @param k12_current_counts,k12_sample_titles,k12_weekly_new,he_current_counts,he_sample_titles,he_weekly_new
#'   Current counts, sample titles and new-this-week counts per map dot.
#' @param k12_teacher_current_counts,he_faculty_current_counts Current teaching (faculty) postings per district
#'   (college): `District` (`Institution`) and `TeacherCurrentCount` (`FacultyCurrentCount`).
#' @param columns The state's own columns of the map table to keep (pay, finance, `Salary_Note`), placed after
#'   `Link`. On district rows, whole-number columns among them are made doubles.
#' @param vacancy_rate_shared `TRUE` to carry a `Vacancy_Rate_Shared` column (`FALSE` on districts); Montana's map
#'   has none.
#' @param data_coverage The colleges' `Data_Coverage` where the map table gives none: `"Full"` where every college is
#'   read from a job-board platform, `NA` where some are read by page scrapers (Montana).
#' @param share_rate_by_salary_note `TRUE` to pool the vacancy rate of colleges with a `Salary_Note`.
#' @param ratio_notes Districts whose students per teacher isn't comparable with the others': a named character
#'   vector, district name = the reason (Wyoming: Weston County SD 7, whose enrollment counts a statewide online
#'   program whose teachers aren't in its teacher FTE). Their `Students_Per_Teacher` is `NA` and the reason is in
#'   `Students_Per_Teacher_Note`, which the popup, the district card and the Districts footnote show. A name not on
#'   the map is an error, so a renamed district can't drop its note silently.
#' @return A data frame.
#' @name dashboard_map_rows
NULL

#' @rdname dashboard_map_rows
#' @export
k12_map_rows <- function(mapdata2_k12, k12_current_counts, k12_sample_titles, k12_weekly_new,
                         k12_teacher_current_counts, columns = character(0), vacancy_rate_shared = TRUE,
                         ratio_notes = NULL) {
  if (!is.null(ratio_notes)) {
    if (!is.character(ratio_notes) || is.null(names(ratio_notes)) || any(!nzchar(names(ratio_notes)))) {
      stop("ratio_notes must be a character vector named by district")
    }
    missing <- setdiff(names(ratio_notes), mapdata2_k12$Name)
    if (length(missing) > 0) stop("ratio_notes names districts not on the map: ", paste(missing, collapse = ", "))
  }
  out <- mapdata2_k12 %>%
    dplyr::left_join(k12_current_counts, by = c("Name" = "District")) %>%
    dplyr::left_join(k12_sample_titles, by = c("Name" = "District")) %>%
    dplyr::left_join(k12_weekly_new, by = c("Name" = "District")) %>%
    dplyr::left_join(k12_teacher_current_counts, by = c("Name" = "District")) %>%
    dplyr::mutate(
      CurrentCount = dplyr::coalesce(CurrentCount, 0L),
      WeeklyNew = dplyr::coalesce(WeeklyNew, 0L),
      SampleTitles = dplyr::coalesce(SampleTitles, ""),
      Type = "K-12 District",
      # Read back as numbers in some states; the college rows carry text.
      FRL_Year = as.character(FRL_Year), Salary_Year = as.character(Salary_Year),
      Salary_Source = as.character(Salary_Source),
      TeacherCurrentCount = dplyr::coalesce(TeacherCurrentCount, 0L),
      Vacancy_Rate = ifelse(!is.na(Teachers_Total_FTE) & Teachers_Total_FTE >= VACANCY_RATE_MIN_FTE,
                            TeacherCurrentCount / Teachers_Total_FTE, NA_real_),
      Vacancy_Numerator = TeacherCurrentCount, Vacancy_Denominator = Teachers_Total_FTE,
      Vacancy_Rate_Shared = FALSE,
      Faculty_Avg_Salary = NA_real_, Faculty_Avg_Salary_Professor = NA_real_, Faculty_Count = NA_real_,
      Faculty_Avg_Salary_Y1Ago = NA_real_, Faculty_Avg_Salary_Y2Ago = NA_real_,
      Students_Per_Teacher = ifelse(!is.na(Teachers_Total_FTE) & Teachers_Total_FTE > 0,
                                    Enrollment / Teachers_Total_FTE, NA_real_),
      Students_Per_Teacher_Note = if (is.null(ratio_notes)) NA_character_ else unname(ratio_notes[Name]),
      Students_Per_Teacher = ifelse(is.na(Students_Per_Teacher_Note), Students_Per_Teacher, NA_real_),
      # District enrollment trend and Pell share have no K-12 source (CCD's history isn't read; Pell is a college
      # program).
      Enrollment_Change_Pct = NA_real_,
      Pell_Recipient_Share = NA_real_, Pell_Year = NA_character_,
      Link = Job_Link
    ) %>%
    # The state's whole-number pay columns stay doubles, as when the college rows' NA_real_ fillers set their type.
    dplyr::mutate(dplyr::across(dplyr::all_of(columns) & dplyr::where(is.integer), as.double))
  map_frame_select(out, columns, vacancy_rate_shared)
}

#' @rdname dashboard_map_rows
#' @export
he_map_rows <- function(mapdata2_he, he_current_counts, he_sample_titles, he_weekly_new, he_faculty_current_counts,
                        columns = character(0), vacancy_rate_shared = TRUE, data_coverage = "Full",
                        share_rate_by_salary_note = FALSE) {
  if (!"Data_Coverage" %in% names(mapdata2_he)) mapdata2_he$Data_Coverage <- NA_character_
  if (!"Salary_Note" %in% names(mapdata2_he)) mapdata2_he$Salary_Note <- NA_character_
  out <- mapdata2_he %>%
    dplyr::left_join(he_current_counts, by = c("Name" = "Institution")) %>%
    dplyr::left_join(he_sample_titles, by = c("Name" = "Institution")) %>%
    dplyr::left_join(he_weekly_new, by = c("Name" = "Institution")) %>%
    dplyr::left_join(he_faculty_current_counts, by = c("Name" = "Institution")) %>%
    dplyr::mutate(
      CurrentCount = dplyr::coalesce(CurrentCount, 0L),
      WeeklyNew = dplyr::coalesce(WeeklyNew, 0L),
      SampleTitles = dplyr::coalesce(SampleTitles, ""),
      Type = "Higher Ed Institution",
      Salary_Source = as.character(Salary_Source),
      FacultyCurrentCount = dplyr::coalesce(FacultyCurrentCount, 0L),
      # Colleges IPEDS reports as one (a Salary_Note) all show their pooled postings over the shared count: a real
      # rate for the combined college, not splittable by campus. Once IPEDS reports them apart, their counts differ
      # and the note is dropped upstream, so each shows its own rate again.
      Vacancy_Rate_Shared = share_rate_by_salary_note & !is.na(Salary_Note) & nzchar(trimws(Salary_Note)),
      Vacancy_Numerator = ifelse(Vacancy_Rate_Shared, sum(FacultyCurrentCount[Vacancy_Rate_Shared]),
                                 FacultyCurrentCount),
      Vacancy_Rate = ifelse(!is.na(Faculty_Count) & Faculty_Count >= VACANCY_RATE_MIN_FTE,
                            Vacancy_Numerator / Faculty_Count, NA_real_),
      Vacancy_Denominator = Faculty_Count,
      Data_Coverage = dplyr::coalesce(as.character(Data_Coverage), as.character(data_coverage)),
      Students_Per_Teacher = ifelse(!is.na(Faculty_Count) & Faculty_Count > 0,
                                    Enrollment / Faculty_Count, NA_real_),
      Students_Per_Teacher_Note = NA_character_,
      # SAIPE child poverty and free/reduced lunch are K-12 measures; Pell share is the college analogue.
      Child_Poverty_Rate = NA_real_, Child_Poverty_Low = NA_real_, Child_Poverty_High = NA_real_,
      SAIPE_Year = NA_integer_, Child_Poverty_Basis = NA_character_, Free_Reduced_Lunch_Share = NA_real_,
      FRL_Year = NA_character_
    )
  map_frame_select(out, columns, vacancy_rate_shared)
}
