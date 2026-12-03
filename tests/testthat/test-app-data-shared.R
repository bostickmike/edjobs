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
                    "he_jobtype_weekly_totals", "data_dictionary", "he_job_duration_spells", "henowsum_he", "he_history",
                    "k12_recent", "he_recent", "he_new_this_week", "he_faculty_current_counts", "source_dates"))
  expect_length(msgs, 0)
  # Optional files absent: NULL or the apps' empty frames.
  expect_null(t$first_seen_table)
  expect_null(t$k12_recent)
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
