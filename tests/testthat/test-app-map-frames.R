# The map rows and page frame every state's app.R wrote out (slice 4, 2026-12-03). The replay on the three states'
# committed data is in the workspace's claude-notes/2026-12-03_slice4/; these tests pin the rules.

k12_table <- function() {
  data.frame(Name = c("Big SD", "Small SD"), Longitude = c(-107, -108), Latitude = c(43, 44),
             Job_Link = c("https://big/jobs", "https://small/jobs"), Teachers_Total_FTE = c(100, 4),
             Enrollment = c(1500, 40), Teacher_Avg_Salary = c(60000L, NA), Finance_FY = c("2025", NA),
             Salary_Year = c("2024-25", NA), Salary_Source = c("State", NA), County = c("A County", "B County"),
             Data_Coverage = c("Full", "Partial"),
             Median_Household_Income = c(70000, 50000), Median_Gross_Rent = c(900, 700),
             Mining_Employment_Share = c(0.1, 0.2), Population_Change_Pct = c(1, -2), ACS_Year = c(2023, 2023),
             Median_Household_Income_MOE = 1, Median_Gross_Rent_MOE = 1, Mining_Employment_Share_MOE = 1,
             Child_Poverty_Rate = c(0.1, 0.2), Child_Poverty_Low = 0.05, Child_Poverty_High = 0.3,
             SAIPE_Year = 2023L, Child_Poverty_Basis = "district", Free_Reduced_Lunch_Share = 0.4, FRL_Year = 2024L)
}

he_table <- function(note = c(NA, "Shared", "Shared")) {
  data.frame(Name = c("State U", "North College", "South College"), Longitude = -107, Latitude = 43,
             Link = "https://u/jobs", Faculty_Avg_Salary = c(80000, 60000, 60000), Faculty_Avg_Salary_Professor = 90000,
             Faculty_Count = c(500, 40, 40), Faculty_Avg_Salary_Y1Ago = 79000, Faculty_Avg_Salary_Y2Ago = 78000,
             Salary_Year = "2024", Salary_Source = "IPEDS", County = "A County", Enrollment = c(10000, 800, 800),
             Enrollment_Change_Pct = 2, Pell_Recipient_Share = 0.3, Pell_Year = "2023",
             Median_Household_Income = 70000, Median_Gross_Rent = 900, Mining_Employment_Share = 0.1,
             Population_Change_Pct = 1, ACS_Year = 2023, Median_Household_Income_MOE = 1, Median_Gross_Rent_MOE = 1,
             Mining_Employment_Share_MOE = 1, Salary_Note = note)
}

counts <- function(key, names, n) {
  out <- data.frame(names, n)
  names(out) <- c(key, "CurrentCount")
  out
}

test_that("k12_map_rows joins the counts, computes the rates, and keeps the state's columns as doubles", {
  got <- k12_map_rows(k12_table(), counts("District", "Big SD", 7L),
                      data.frame(District = "Big SD", SampleTitles = "Math Teacher"),
                      data.frame(District = "Big SD", WeeklyNew = 2L),
                      data.frame(District = c("Big SD", "Small SD"), TeacherCurrentCount = c(5L, 1L)),
                      columns = c("Teacher_Avg_Salary", "Finance_FY"))
  expect_equal(names(got)[1:10], c("Name", "Longitude", "Latitude", "Type", "CurrentCount", "WeeklyNew",
                                   "SampleTitles", "Link", "Teacher_Avg_Salary", "Finance_FY"))
  expect_equal(got$CurrentCount, c(7L, 0L))
  expect_equal(got$WeeklyNew, c(2L, 0L))
  expect_equal(got$SampleTitles, c("Math Teacher", ""))
  expect_equal(got$Vacancy_Rate, c(0.05, NA))  # 4 FTE is under VACANCY_RATE_MIN_FTE
  expect_equal(got$Students_Per_Teacher, c(15, 10))
  expect_type(got$Teacher_Avg_Salary, "double")
  expect_type(got$FRL_Year, "character")
  expect_false(any(got$Vacancy_Rate_Shared))
  expect_true(all(is.na(got$Faculty_Avg_Salary)))
  expect_false("Vacancy_Rate_Shared" %in% names(k12_map_rows(k12_table(), counts("District", "Big SD", 7L),
    data.frame(District = character(0), SampleTitles = character(0)), data.frame(District = character(0), WeeklyNew = integer(0)),
    data.frame(District = character(0), TeacherCurrentCount = integer(0)), vacancy_rate_shared = FALSE)))
  expect_error(k12_map_rows(k12_table(), counts("District", "Big SD", 7L),
    data.frame(District = character(0), SampleTitles = character(0)), data.frame(District = character(0), WeeklyNew = integer(0)),
    data.frame(District = character(0), TeacherCurrentCount = integer(0)), columns = "Not_A_Column"))
})

test_that("k12_map_rows ratio_notes blank a district's students per teacher and keep the reason", {
  none <- list(data.frame(District = character(0), SampleTitles = character(0)),
               data.frame(District = character(0), WeeklyNew = integer(0)),
               data.frame(District = character(0), TeacherCurrentCount = integer(0)))
  got <- do.call(k12_map_rows, c(list(k12_table(), counts("District", "Big SD", 7L)), none,
                                 list(ratio_notes = c("Small SD" = "online program"))))
  expect_equal(got$Students_Per_Teacher, c(15, NA))
  expect_equal(got$Students_Per_Teacher_Note, c(NA, "online program"))
  expect_equal(got$Enrollment, c(1500, 40))
  plain <- do.call(k12_map_rows, c(list(k12_table(), counts("District", "Big SD", 7L)), none))
  expect_true(all(is.na(plain$Students_Per_Teacher_Note)))
  # A name not on the map (a renamed district) is an error, not a note that silently drops.
  expect_error(do.call(k12_map_rows, c(list(k12_table(), counts("District", "Big SD", 7L)), none,
                                       list(ratio_notes = c("Gone SD" = "x")))), "not on the map: Gone SD")
  expect_error(do.call(k12_map_rows, c(list(k12_table(), counts("District", "Big SD", 7L)), none,
                                       list(ratio_notes = "x"))), "named by district")
})

test_that("he_map_rows pools the vacancy rate of colleges with a Salary_Note only when asked", {
  args <- list(counts("Institution", c("State U", "North College", "South College"), c(30L, 3L, 2L)),
               data.frame(Institution = "State U", SampleTitles = "Professor"),
               data.frame(Institution = "State U", WeeklyNew = 4L),
               data.frame(Institution = c("State U", "North College", "South College"), FacultyCurrentCount = c(10L, 2L, 2L)))
  own <- do.call(he_map_rows, c(list(he_table()), args, list(columns = "Salary_Note")))
  expect_equal(own$Vacancy_Rate, c(10 / 500, 2 / 40, 2 / 40))
  expect_false(any(own$Vacancy_Rate_Shared))
  pooled <- do.call(he_map_rows, c(list(he_table()), args, list(share_rate_by_salary_note = TRUE)))
  expect_equal(pooled$Vacancy_Rate_Shared, c(FALSE, TRUE, TRUE))
  expect_equal(pooled$Vacancy_Numerator, c(10L, 4L, 4L))
  expect_equal(pooled$Vacancy_Rate, c(10 / 500, 4 / 40, 4 / 40))
  expect_equal(pooled$Students_Per_Teacher, c(20, 20, 20))
  expect_true(all(is.na(pooled$Child_Poverty_Rate)))
  # Coverage: the table's own value wins, else the state's setting.
  expect_equal(pooled$Data_Coverage, rep("Full", 3))
  t <- he_table(); t$Data_Coverage <- c("Postings not read yet", NA, NA)
  expect_equal(do.call(he_map_rows, c(list(t), args))$Data_Coverage, c("Postings not read yet", "Full", "Full"))
  mt <- do.call(he_map_rows, c(list(he_table(note = NA)), args, list(vacancy_rate_shared = FALSE, data_coverage = NA_character_)))
  expect_false("Vacancy_Rate_Shared" %in% names(mt))
  expect_equal(mt$Data_Coverage, rep(NA_character_, 3))
})

test_that("sources_footer names the Census Geocoder only when the state has its retrieval date", {
  dates <- data.frame(Source = c("Census ACS", "BLS OEWS"), Retrieved = c("2026-11-30", "2026-11-29"))
  html <- as.character(sources_footer("each employer's own job board.", dates, htmltools::tags$p("State source.")))
  expect_match(html, "Job postings: each employer's own job board.", fixed = TRUE)
  expect_match(html, "5-Year Estimates (retrieved 2026-11-30); Small Area Income and Poverty Estimates.", fixed = TRUE)
  expect_no_match(html, "Geocoder")
  expect_lt(regexpr("Urban Institute", html), regexpr("State source.", html))
  expect_lt(regexpr("State source.", html), regexpr("not endorsed or certified", html))
  geo <- as.character(sources_footer("x.", rbind(dates, data.frame(Source = "Census Geocoder", Retrieved = "2026-11-28"))))
  expect_match(geo, "; Census Geocoder (retrieved 2026-11-28).", fixed = TRUE)
})

test_that("county_choices labels counties without the state's name", {
  got <- county_choices(data.frame(County = c("Natrona County, Wyoming", NA, "Albany County, Wyoming",
                                              "Natrona County, Wyoming")), "Wyoming")
  expect_equal(got, c("All Counties" = "all", "Albany County" = "Albany County, Wyoming",
                      "Natrona County" = "Natrona County, Wyoming"))
})

test_that("dashboard_page builds the navbar page with the state's title and the shared head", {
  skip_if_not_installed("bslib")
  skip_if_not_installed("shiny")
  page <- dashboard_page("Toy", bslib::nav_panel("Home", "hi", value = "home"), footer = htmltools::tags$footer("f"))
  rt <- htmltools::renderTags(page)
  expect_match(rt$html, "Toy Education Jobs", fixed = TRUE)
  expect_match(rt$html, "id=\"sidebar_tabs\"", fixed = TRUE)
  expect_match(rt$head, ".data-sources-footer {", fixed = TRUE)
  expect_match(rt$head, "columns.adjust()", fixed = TRUE)
})
