# read_dashboard_tables(): the tables every state's app.R read with the same code (slice 2a, 2026-12-03).

write_app_files <- function(dir, two_runs = TRUE) {
  wk <- function(key, keyval) {
    d <- data.frame(x = keyval, Archive_Date = c("2026-11-24", "2026-12-01"), n = c(3L, 4L), n_not_marked = c(2L, 3L))
    names(d)[1] <- key
    d
  }
  write.csv(wk("Institution", "College A"), file.path(dir, "he_institution_weekly_totals.csv"), row.names = FALSE)
  write.csv(wk("Job_Type", "Teacher"), file.path(dir, "k12_jobtype_weekly_totals.csv"), row.names = FALSE)
  write.csv(wk("Job_Type", "Staff"), file.path(dir, "he_jobtype_weekly_totals.csv"), row.names = FALSE)
  write.csv(data.frame(Category = c("Science", "Uncategorized"), Job_Type = "Staff", Sum = 1:2, Institution = "College A"),
            file.path(dir, "allnow_he.csv"), row.names = FALSE)
  fac <- data.frame(Title = c("Biology Faculty", "Adjunct Math", "Biology Faculty", "Custodian"),
                    Location = "Town", Institution = "College A", Link = c("u1", "u2", "u1", "u3"),
                    Archive_Date = c("2026-11-24", "2026-12-01", "2026-12-01", "2026-12-01"),
                    Job_Type = c("Instructor/Teacher/Faculty", "Adjunct/Part-Time Faculty", "Instructor/Teacher/Faculty", "Staff"),
                    Category = "Science")
  write.csv(fac, file.path(dir, "facultydata.csv"), row.names = FALSE)
  rec <- data.frame(Institution = "College A", Title = c("Biology Faculty", "Biology Faculty", "Chemistry Faculty"),
                    Location = "Town", Link = c("u1", "u1", "u4"),
                    Archive_Date = if (two_runs) c("2026-11-24", "2026-12-01", "2026-12-01") else "2026-12-01")
  write.csv(rec, file.path(dir, "he_recent_postings.csv"), row.names = FALSE)
}

test_that("read_dashboard_tables reads the shared app files under the apps' names", {
  dir <- withr::local_tempdir()
  write_app_files(dir)
  msgs <- character(0)
  t <- suppressWarnings(read_dashboard_tables(dir, on_missing = function(m) msgs <<- c(msgs, m)))  # absent optional files
  expect_named(t, c("first_seen_table", "qcew_school_pay", "he_institution_weekly_totals", "k12_jobtype_weekly_totals",
                    "he_jobtype_weekly_totals", "data_dictionary", "he_job_duration_spells", "listing_durations_k12",
                    "listing_durations_he", "henowsum_he", "he_history",
                    "k12_recent", "he_recent", "he_new_this_week", "he_faculty_current_counts", "boards_not_read",
                    "source_dates"))
  expect_length(msgs, 0)
  # Optional files absent: NULL or the apps' empty frames.
  expect_null(t$first_seen_table)
  expect_null(t$k12_recent)
  expect_null(t$listing_durations_k12)
  expect_null(t$listing_durations_he)
  expect_equal(nrow(t$qcew_school_pay), 0)
  expect_named(t$data_dictionary, c("Dataset", "File_Name", "Column_Name", "Data_Type", "Primary_Authority", "Definition"))
  expect_equal(t$he_job_duration_spells, data.frame())
  expect_named(t$source_dates, c("Source", "Retrieved"))

  expect_s3_class(t$k12_jobtype_weekly_totals$Archive_Date, "Date")
  expect_equal(t$henowsum_he$Category, "Science")
  expect_equal(sort(unique(t$he_history$Appointment)), c("Adjunct/part-time faculty", "Faculty/instructor (non-adjunct)"))
  expect_false("Custodian" %in% t$he_history$Title)
  expect_equal(t$he_faculty_current_counts, data.frame(Institution = "College A", FacultyCurrentCount = 1L))
  # he_recent holds two runs, so "new this week" comes from it: Chemistry is new.
  expect_equal(nrow(t$he_recent), 3)
  expect_equal(t$he_new_this_week$Title, "Chemistry Faculty")
})

test_that("read_dashboard_tables falls back to he_history for new postings and notes missing columns", {
  dir <- withr::local_tempdir()
  write_app_files(dir, two_runs = FALSE)
  write.csv(data.frame(Institution = "College A", Archive_Date = "2026-12-01"),
            file.path(dir, "he_institution_weekly_totals.csv"), row.names = FALSE)
  msgs <- character(0)
  t <- suppressWarnings(read_dashboard_tables(dir, on_missing = function(m) msgs <<- c(msgs, m)))  # absent optional files
  expect_null(t$he_recent)
  expect_equal(t$he_new_this_week, find_he_new_postings(t$he_history))
  expect_true(any(grepl("he_institution_weekly_totals.csv", msgs)))
  expect_true(all(c("n", "n_not_marked") %in% names(t$he_institution_weekly_totals)))
})

# Slice 2b: the frames every state's app.R derived with the same code (2026-12-03).

test_that("place_he_campuses puts a posting on its campus dot only when the campus has coordinates", {
  cc <- data.frame(Institution = c("U", "U", "U", "C"), Title = c("a", "b", "c", "d"),
                   Campus_Town = c("Hill", "Vale", NA, NA), Campus_County = c("X", "Y", NA, NA),
                   Campus_Latitude = c(45, NA, NA, NA), Campus_Longitude = c(-110, NA, NA, NA),
                   Place_Basis = c("town", "town", "no_town", "out_of_state"))
  r <- place_he_campuses(cc)
  expect_named(r, c("ccdata", "he_campus_points", "he_unplaced_n"))
  expect_equal(r$ccdata$.Map_Name, c("U (Hill)", "U", "U", "C"))
  expect_equal(r$he_campus_points$.Map_Name, "U (Hill)")
  expect_equal(r$he_unplaced_n, 2L)
})

test_that("he_salary_lookup_table shows a dash for a missing salary", {
  r <- he_salary_lookup_table(data.frame(Name = c("U", "C"), Faculty_Avg_Salary = c(81234.4, NA), Other = 1))
  expect_named(r, c("Name", "Faculty_Avg_Salary", "Avg. Salary, Full-Time Instructional Staff (IPEDS)"))
  expect_equal(r[[3]], c("$81,234", "—"))
})

test_that("trend_aggregates collapses categories and dates the refresh", {
  k <- data.frame(Broad_Category = c("Elementary Teacher", "Elementary Teacher"), District = "D",
                  Archive_Date = as.Date(c("2026-11-23", "2026-11-30")), sum = c(2, 3))
  h <- data.frame(Category = factor("Math"), Institution = "U", Job_Type = "Staff",
                  Archive_Date = as.Date("2026-12-01"), sum = 4)
  r <- trend_aggregates(k, h)
  expect_equal(r$last_refreshed_date, "December 01, 2026")
  expect_equal(nrow(r$k12sum_agg), 2)
  expect_equal(r$k12sum_agg$Broad_Category[1], unname(dplyr::recode("Elementary Teacher", !!!k12_collapse_map)))
  expect_equal(r$hesum_he_agg$Category, unname(dplyr::recode("Math", !!!he_collapse_map)))
})

test_that("k12_map_counts and he_map_counts count per district and per map dot", {
  cd <- data.frame(District = c("A", "A", "A", "A", "B"), Title = c("t1", "t2", "t3", "t4", "t5"))
  r <- k12_map_counts(cd, data.frame(District = c("A", "B", "B")))
  expect_equal(r$k12_current_counts, data.frame(District = c("A", "B"), CurrentCount = c(4L, 1L)))
  expect_equal(r$k12_sample_titles$SampleTitles, c("t1; t2; t3", "t5"))
  expect_equal(r$k12_weekly_new$WeeklyNew, c(1L, 2L))

  cc <- data.frame(Institution = c("U", "U", "C"), Title = c("a", "b", "c"), Location = "L",
                   .Map_Name = c("U (Hill)", "U", "C"))
  new <- data.frame(Institution = c("U", "X"), Title = c("a", "z"), Location = "L")
  h <- he_map_counts(cc, new)
  expect_equal(h$he_current_counts$Institution, c("C", "U", "U (Hill)"))
  # A new posting counts on its current posting's dot; one with no current posting on its institution.
  expect_equal(h$he_weekly_new, data.frame(Institution = c("U (Hill)", "X"), WeeklyNew = c(1L, 1L)))
})

test_that("he_county_context_table keeps one row per county with ACS figures", {
  acs <- c("Median_Household_Income", "Median_Gross_Rent", "Mining_Employment_Share", "Population_Change_Pct",
           "ACS_Year", "Median_Household_Income_MOE", "Median_Gross_Rent_MOE", "Mining_Employment_Share_MOE")
  mk <- function(county, inc) { d <- data.frame(County = county, Name = "n"); for (a in acs) d[[a]] <- 1; d$Median_Household_Income <- inc; d }
  r <- he_county_context_table(mk(c("X", "X", "Y"), c(50000, 50000, NA)), mk("Z", 60000))
  expect_equal(r$County, c("X", "Z"))
  expect_named(r, c("County", acs))
})

test_that("add_he_campus_dots notes other-site openings on the main dot and appends the campus dots", {
  mh <- data.frame(Name = c("U", "C"), CurrentCount = c(3L, 1L))
  camp <- data.frame(Name = c("U (Hill)", "U (Vale)"), Campus_Of = "U", CurrentCount = c(2L, 1L))
  r <- add_he_campus_dots(mh, camp)
  expect_equal(as.data.frame(r$he_other_site_counts), data.frame(Campus_Of = "U", n = 3L))
  expect_equal(r$map_he$Name, c("U", "C", "U (Hill)", "U (Vale)"))
  expect_equal(r$map_he$Campus_Note[1:2], c("Plus 3 openings at other campuses or sites (their own dots).", NA))
})

test_that("map_scales and dashboard_theme build the map data, its vacancy scale and the theme", {
  skip_if_not_installed("leaflet")
  skip_if_not_installed("bslib")
  r <- map_scales(data.frame(Name = "D", Vacancy_Rate = 0.05), data.frame(Name = "U", Vacancy_Rate = NA_real_))
  expect_equal(r$combined_map_data$Name, c("D", "U"))
  expect_equal(r$vacancy_rate_domain, compute_vacancy_rate_domain(c(0.05, NA)))
  expect_true(is.function(r$vacancy_rate_palette))
  expect_s3_class(dashboard_theme(), "bs_theme")
})

test_that("the slice 2b constants are exported with the apps' values", {
  expect_equal(WINDOW_WEEKS, 52)
  expect_equal(VACANCY_RATE_MIN_FTE, 10)
  expect_equal(IPEDS_SALARY_SOURCE_URL, "https://educationdata.urban.org")
  expect_true(all(c("WINDOW_WEEKS", "VACANCY_RATE_MIN_FTE", "IPEDS_SALARY_SOURCE_URL") %in% dashboard_constant_names()))
})

test_that("read_dashboard_tables reads listing_durations_*.csv back with logical flags and character dates", {
  dir <- withr::local_tempdir()
  write_app_files(dir)
  rows <- listing_duration_rows(utils::read.csv(test_path("fixtures", "posting_spells_mt_he_2026-12-03.csv"),
                                                stringsAsFactors = FALSE), "he")
  utils::write.csv(rows, file.path(dir, "listing_durations_he.csv"), row.names = FALSE, na = "")
  t <- suppressWarnings(read_dashboard_tables(dir))
  back <- t$listing_durations_he
  expect_null(t$listing_durations_k12)
  expect_type(back$Event, "logical"); expect_type(back$Standing, "logical"); expect_type(back$In_Durations, "logical")
  expect_type(back$Start_Date, "character")
  expect_equal(listing_duration_medians(back)$Median_Days, listing_duration_medians(rows)$Median_Days)
})
