# The Vacancy Spells files. Checked byte for byte against the states' old scripts on MT's and WY's committed data
# when moved (2026-12-09); these pin the rules.
k12_rows <- function() data.frame(
  District = c("Three Forks", "Three Forks", "Three Forks", "Three Forks", "Big Sky"),
  title = c("Math Teacher", "Math Teacher", "Math Teacher", "Bus Driver", "Para"),
  Category = c("Math", "Math", "Math", "", ""), Broad_Category = c("Math", "Math", "Math", "Other", "Other"),
  position = c("Teacher", "Teacher", "Teacher", "Transportation", "Paraprofessional"),
  Archive_Date = c("2026-09-01", "2026-09-04", "2026-11-03", "2026-11-03", "2026-09-01"), stringsAsFactors = FALSE)

test_that("a title gone more than 21 days starts a new spell; days open add half the gap to the next update", {
  s <- k12_job_duration_spells(k12_rows(), data.frame(District = "Three Forks Public Schools", NCES_LEAID = 3000001))
  m <- s[s$Title == "Math Teacher", ]
  expect_equal(nrow(m), 2)
  expect_equal(m$Estimated_Days_Open, c(3L + 30L, 0L))   # 09-01..09-04, next update 11-03 (half of 60 days)
  expect_equal(m$Status, c("Closed / Filled", "Still Active"))
  expect_equal(m$Weeks_Observed, c(1L, 1L))
  expect_equal(s$NCES_LEAID[s$District == "Three Forks"], rep(3000001, 3))   # name-prefix fallback
  expect_true(is.na(s$NCES_LEAID[s$District == "Big Sky"]))
  expect_equal(m$is_stem, c(1L, 1L))
  expect_equal(s$is_support_staff[s$Title == "Bus Driver"], 1L)
})

test_that("the previous file's ids win over the id table", {
  prior <- data.frame(District = "Big Sky", NCES_LEAID = 3000009)
  s <- k12_job_duration_spells(k12_rows(), data.frame(District = "Big Sky", NCES_LEAID = 3000002), prior)
  expect_equal(s$NCES_LEAID[s$District == "Big Sky"], 3000009)
})

test_that("he_job_duration_spells() flags and ids", {
  fac <- data.frame(Institution = c("A College", "A College"), Title = c("Adjunct Nursing", "Adjunct Nursing"),
                    Category = "Nursing", Job_Type = "Adjunct/Part-Time Faculty",
                    Archive_Date = c("2026-09-01", "2026-09-04"), stringsAsFactors = FALSE)
  s <- he_job_duration_spells(fac, data.frame(Name = "A College", IPEDS_UNITID = 123))
  expect_equal(s$IPEDS_UNITID, 123)
  expect_equal(c(s$is_health, s$is_adjunct, s$is_faculty), c(1L, 1L, 0L))
  expect_equal(s$Status, "Still Active")
})

test_that("write_job_duration_spells() writes both files in the app folder", {
  app <- withr::local_tempdir()
  utils::write.csv(k12_rows(), file.path(app, "k12jobanalysis.csv"), row.names = FALSE)
  utils::write.csv(data.frame(Institution = "A", Title = "T", Category = "", Job_Type = "Staff", Archive_Date = "2026-09-01"),
                   file.path(app, "facultydata.csv"), row.names = FALSE)
  utils::write.csv(data.frame(Name = "A", IPEDS_UNITID = 1), file.path(app, "salarymap.csv"), row.names = FALSE)
  utils::write.csv(data.frame(District = "Big Sky", NCES_LEAID = 2), file.path(app, "ids.csv"), row.names = FALSE)
  suppressMessages(w <- write_job_duration_spells(app, file.path(app, "ids.csv")))
  expect_equal(basename(w), c("job_duration_spells.csv", "he_job_duration_spells.csv"))
  expect_equal(nrow(utils::read.csv(w[1])), 4)
})
