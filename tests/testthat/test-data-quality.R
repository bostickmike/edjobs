# Unit tests for the shared Tier-2 data-quality sweep (data_quality.R).

local_dq_fixture <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  app <- file.path(root, "Test_Ed_Jobs")
  dir.create(app)
  old_cfg <- current_state_config()
  withr::defer(set_state_config(old_cfg), envir = env)
  set_state_config(state_config("Testland", "99", "Test_Ed_Jobs", timezone = "UTC"))

  write.csv(data.frame(District = "Alpha SD", Platform = "Direct", stringsAsFactors = FALSE),
            file.path(root, "k12_district_registry.csv"), row.names = FALSE)

  write.csv(data.frame(
    title = c("Math Teacher", "Custodian"),
    Archive_Date = c("2026-11-24", "2026-11-24"),
    position = c("Teacher", "Custodial/Maintenance"),
    location = c("Alpha", "Alpha"),
    url = c("https://example.org/1", "https://example.org/2"),
    District = c("Alpha SD", "Alpha SD"),
    Posting_Source = c("Direct", "Direct"),
    Posting_Identity_Method = c("Stable per-posting ID", "Stable per-posting ID"),
    Posting_ID = c("id1", "id2"),
    Pay_Min = c(50000, NA_real_),
    Pay_Max = c(60000, NA_real_),
    Pay_Unit = c("year", NA_character_),
    Pay_Text = c("$50,000 - $60,000/yr", NA_character_),
    Est_Pay = c(52000, 18),
    Est_Pay_Unit = c("year", "hour"),
    Est_Occupation = c("Secondary School Teachers", "Janitors"),
    Est_Area = c("Testland", "Testland"),
    Est_Year = c(2024L, 2024L),
    stringsAsFactors = FALSE
  ), file.path(app, "combinedclean.csv"), row.names = FALSE)

  write.csv(data.frame(
    title = "Math Teacher",
    Archive_Date = "2026-11-24",
    position = "Teacher",
    location = "Alpha",
    District = "Alpha SD",
    Posting_Identity_Method = "Stable per-posting ID",
    Posting_ID = "id1",
    Category = classify_k12_subject("Math Teacher"),
    Broad_Category = classify_k12_broad_category(classify_k12_subject("Math Teacher")),
    stringsAsFactors = FALSE
  ), file.path(app, "k12jobanalysis.csv"), row.names = FALSE)

  write.csv(data.frame(
    Title = c("Assistant Professor of Biology", "Adjunct Instructor, History"),
    Location = c("Alpha", "Alpha"),
    Posted_Date = c("2026-11-20", "2026-11-20"),
    Institution = c("State University", "State University"),
    Link = c("https://u.edu/1", "https://u.edu/2"),
    Archive_Date = c("2026-11-24", "2026-11-24"),
    Job_Type = c("Instructor/Teacher/Faculty", "Adjunct/Part-Time Faculty"),
    Category = c("Science", "History"),
    stringsAsFactors = FALSE
  ), file.path(app, "facultydata.csv"), row.names = FALSE)

  writexl::write_xlsx(data.frame(
    Title = c("Assistant Professor of Biology", "Adjunct Instructor, History"),
    Location = c("Alpha", "Alpha"),
    Institution = c("State University", "State University"),
    Pay_Min = c(65000, NA_real_),
    Pay_Max = c(75000, NA_real_),
    Pay_Unit = c("year", NA_character_),
    Pay_Text = c("$65k-$75k", NA_character_),
    stringsAsFactors = FALSE
  ), file.path(app, "hedata.xlsx"))

  write.csv(data.frame(District = "Alpha SD", Archive_Date = c("2026-11-17", "2026-11-24"),
                       n = c(2L, 2L), n_not_marked = c(2L, 2L)),
            file.path(app, "k12_district_weekly_totals.csv"), row.names = FALSE)
  write.csv(data.frame(Institution = "State University", Archive_Date = c("2026-11-17", "2026-11-24"),
                       n = c(2L, 2L), n_not_marked = c(1L, 1L)),
            file.path(app, "he_institution_weekly_totals.csv"), row.names = FALSE)
  write.csv(data.frame(Broad_Category = "Math", Archive_Date = "2026-11-24", District = "Alpha SD", sum = 1L),
            file.path(app, "allsum.csv"), row.names = FALSE)
  write.csv(data.frame(Broad_Category = "Math", Sum = 1L, District = "Alpha SD"),
            file.path(app, "allnow.csv"), row.names = FALSE)
  write.csv(data.frame(Category = "Science", Archive_Date = "2026-11-24", Institution = "State University",
                       Job_Type = "Instructor/Teacher/Faculty", sum = 1L),
            file.path(app, "allsum_he.csv"), row.names = FALSE)
  write.csv(data.frame(Category = "Science", Job_Type = "Instructor/Teacher/Faculty", Sum = 1L,
                       Institution = "State University"),
            file.path(app, "allnow_he.csv"), row.names = FALSE)

  write.csv(data.frame(
    District = "Alpha SD", County = "Alpha County", Latitude = 42.0, Longitude = -110.0,
    Teacher_Avg_Salary = 55000, Salary_Source = "State DOE",
    Teachers_Total_FTE = 100, Enrollment = 1500,
    Median_Household_Income = 65000, Median_Gross_Rent = 1100, Population = 25000,
    Mining_Employment_Share = 0.05, Child_Poverty_Rate = 0.12,
    Child_Poverty_Low = 0.10, Child_Poverty_High = 0.14,
    Median_Household_Income_MOE = 2000, Median_Gross_Rent_MOE = 80,
    Mining_Employment_Share_MOE = 0.01, Population_Change_Pct = 0.04,
    Data_Coverage = "Full", stringsAsFactors = FALSE
  ), file.path(app, "salarymap2.csv"), row.names = FALSE)

  write.csv(data.frame(
    Name = "State University", County = "Alpha County", Latitude = 42.0, Longitude = -110.0,
    Faculty_Avg_Salary = 78000, Faculty_Avg_Salary_Professor = 105000,
    Salary_Source = "IPEDS", Faculty_Count = 200, Enrollment = 4000,
    Mining_Employment_Share = 0.05, Pell_Recipient_Share = 0.25,
    Enrollment_Change_Pct = 0.05, Population_Change_Pct = 0.04,
    Data_Coverage = "Full", stringsAsFactors = FALSE
  ), file.path(app, "salarymap.csv"), row.names = FALSE)

  list(root = root, app = app)
}

test_that("check_data_quality passes on a clean dataset and skips absent optional files", {
  d <- local_dq_fixture()
  spec <- data_quality_spec(bbox = c(40, 44, -112, -108), allowed_data_coverage = "Full", check_app = FALSE)
  res <- check_data_quality(spec, root_dir = d$root, app_dir = d$app, stop_on_failure = TRUE)

  expect_equal(sum(res$status == "fail"), 0)
  expect_true(all(res$status %in% c("pass", "skip")))
  skip_checks <- res$check[res$status == "skip"]
  expect_true("duration-spell dummies agree with the position / job type they encode" %in% skip_checks)
  expect_true("posting spells carry the bucket the current classifier gives their title" %in% skip_checks)
})

test_that("check_data_quality catches NaN/Inf, duplicate IDs, bad bounds, bbox, classifier drift and pay errors", {
  d <- local_dq_fixture()
  spec <- data_quality_spec(bbox = c(40, 44, -112, -108), allowed_data_coverage = "Full", check_app = FALSE)

  # Break salarymap2: out-of-bbox lat, >1 child poverty, Salary_Source without salary, bad Data_Coverage
  sm2 <- read.csv(file.path(d$app, "salarymap2.csv"), stringsAsFactors = FALSE)
  sm2$Latitude <- 10.0
  sm2$Child_Poverty_Rate <- 12.0
  sm2$Teacher_Avg_Salary <- NA_real_
  sm2$Data_Coverage <- "MysteryTier"
  write.csv(sm2, file.path(d$app, "salarymap2.csv"), row.names = FALSE)

  # Break combinedclean: duplicate Posting_ID, implausible pay, classifier mismatch
  cc <- read.csv(file.path(d$app, "combinedclean.csv"), stringsAsFactors = FALSE)
  cc$Posting_ID[2] <- cc$Posting_ID[1]
  cc$position[1] <- "Coach"
  cc$Pay_Min[1] <- 2
  write.csv(cc, file.path(d$app, "combinedclean.csv"), row.names = FALSE)

  res <- check_data_quality(spec, root_dir = d$root, app_dir = d$app, stop_on_failure = FALSE)
  failed <- res$check[res$status == "fail"]
  expect_true("salary source is named only where that source gave a salary" %in% failed)
  expect_true("percentage / rate columns are stored as proportions in [0, 1]" %in% failed)
  expect_true("Latitude / Longitude put every mapped entity inside the state's bounding box" %in% failed)
  expect_true("combinedclean.csv has no duplicate rows and Posting_ID is unique" %in% failed)
  expect_true("Data_Coverage is one of the documented values" %in% failed)
  expect_true("committed K-12 position / Category / Broad_Category equal the current classifier" %in% failed)
  expect_true("no posted pay outside PAY_PLAUSIBLE_RANGE ships" %in% failed)

  expect_error(check_data_quality(spec, root_dir = d$root, app_dir = d$app, stop_on_failure = TRUE),
               "Data quality check failed")
})

test_that("check_data_quality checks optional duration-spell dummies and single-week skip cleanly", {
  d <- local_dq_fixture()
  spec <- data_quality_spec(bbox = c(40, 44, -112, -108), allowed_data_coverage = "Full", check_app = FALSE)

  # Drop prior week so only 1 week exists
  wt <- read.csv(file.path(d$app, "k12_district_weekly_totals.csv"), stringsAsFactors = FALSE)
  write.csv(wt[wt$Archive_Date == "2026-11-24", , drop = FALSE],
            file.path(d$app, "k12_district_weekly_totals.csv"), row.names = FALSE)

  write.csv(data.frame(Position = c("Transportation", "Administration"),
                       is_support_staff = c(0L, 0L), is_admin = c(0L, 1L), stringsAsFactors = FALSE),
            file.path(d$app, "job_duration_spells.csv"), row.names = FALSE)
  res <- check_data_quality(spec, root_dir = d$root, app_dir = d$app)
  expect_equal(res$status[res$check == "newest week is not below half the prior week"], "skip")
  expect_equal(res$status[res$check == "duration-spell dummies agree with the position / job type they encode"], "fail")
})

test_that("the app-category check reads the edjobs palettes and fails on an app.R copy of a shared constant", {
  app <- withr::local_tempdir()
  base <- c('k12sum <- data.frame(Broad_Category = c("Math", NA))',
            'k12sum_agg <- data.frame(Broad_Category = "Core Academic")',
            'hesum_he <- data.frame(Category = "Science")',
            'hesum_he_agg <- data.frame(Category = "STEM")')
  writeLines(base, file.path(app, "app.R"))
  spec <- data_quality_spec(bbox = c(40, 44, -112, -108))
  res <- dplyr::bind_rows(dq_check_app_categories(app, spec))
  expect_equal(res$status, c("pass", "pass"))

  writeLines(c(base, 'BASE8 <- "red"', 'k12sum$Broad_Category[2] <- "Robotics"'), file.path(app, "app.R"))
  res <- dplyr::bind_rows(dq_check_app_categories(app, spec))
  expect_equal(res$status, c("fail", "fail"))
  expect_match(res$detail[1], "K-12 detail: Robotics")
  expect_equal(res$detail[2], "BASE8")

  expect_true(all(names(k12_collapse_map) %in% names(K12_CATEGORY_COLORS_DETAIL)))
  expect_true(all(unname(k12_collapse_map) %in% names(K12_CATEGORY_COLORS_AGG)))
  expect_true(all(names(he_collapse_map) %in% names(HE_CATEGORY_COLORS_DETAIL)))
  expect_true(all(unname(he_collapse_map) %in% names(HE_CATEGORY_COLORS_AGG)))
  expect_setequal(dashboard_constant_names(), getNamespaceExports("edjobs")[getNamespaceExports("edjobs") %in% dashboard_constant_names()])
})
