# The app frames with a state setting (slice 3, 2026-12-03): Wyoming's and Utah's app.R code, with Montana's
# differences as arguments.

test_that("relative_posted_label dates relative text back from the run and leaves other dates alone", {
  run <- as.Date("2026-12-01")
  got <- relative_posted_label(c("Posted 3 weeks ago", "posted today", "2 days ago", "Posted more than 30 days ago",
                                 "Posted more than 30 days ago", "2026-11-20", NA),
                               run, first_seen = c(NA, NA, NA, "2026-10-01", "2026-11-15", NA, NA))
  expect_equal(got, c("About 2026-11-10", "About 2026-12-01", "About 2026-11-29", "Before 2026-10-01",
                      "Before 2026-11-01", "2026-11-20", NA))
})

test_that("first_seen_date looks a posting up in its segment, and is NA without the table", {
  key <- first_seen_key("College A", "Biology Faculty", "https://x/1")
  lookup <- data.frame(Segment = c("HE", "K-12"), Key = key, First_Seen = c("2026-10-06", "2026-09-01"))
  expect_equal(first_seen_date("College A", c("Biology Faculty", "Chemistry"), c("https://x/1", "https://x/2"), "HE", lookup),
               c("2026-10-06", NA))
  expect_equal(first_seen_date("College A", "Biology Faculty", "https://x/1", "HE", NULL), NA_character_)
})

test_that("format_he_estimate names a salary book's median, and otherwise the college's IPEDS average", {
  got <- format_he_estimate(c(52000, 61000, NA), "year", c("Business Manager", "management", "office"),
                            c("University of Wyoming", "Casper College", "Casper College"),
                            c("FY2026", NA, NA), c("UW salary book", "IPEDS", NA), c(FALSE, FALSE, FALSE))
  expect_match(got[1], "Median FY2026 salary of UW staff titled Business Manager, UW salary book", fixed = TRUE)
  expect_match(got[2], "IPEDS average for full-time management staff, Casper College", fixed = TRUE)
  expect_equal(got, format_pay_estimate(c(52000, 61000, NA), "year",
                                        c("Median FY2026 salary of UW staff titled Business Manager, UW salary book",
                                          "IPEDS average for full-time management staff, Casper College",
                                          "IPEDS average for full-time office staff, Casper College"),
                                        c(FALSE, FALSE, FALSE)))
})

write_k12_files <- function(dir) {
  write.csv(data.frame(District = c("Tribal Elem", "Tribal HS", "Town SD", "Tribal Elem"),
                       Archive_Date = c("2026-12-01", "2026-12-01", "2026-12-01", "2026-11-24"),
                       n = c(2L, 3L, 4L, 1L), n_not_marked = c(1L, 1L, 2L, 0L)),
            file.path(dir, "k12_district_weekly_totals.csv"), row.names = FALSE)
  write.csv(data.frame(Broad_Category = c("Math", "Math", "Secondary Social Studies", "Other"),
                       Sum = c(1L, 2L, 3L, 4L), District = c("Tribal Elem", "Tribal HS", "Town SD", "Town SD")),
            file.path(dir, "allnow.csv"), row.names = FALSE)
  write.csv(data.frame(title = c("Math Teacher", "Math Teacher", "English Teacher", "Science Teacher"),
                       Archive_Date = "2026-12-01", location = "Town",
                       District = c("Tribal Elem", "Tribal Elem", "Tribal HS", "Town SD"),
                       Posting_ID = c("p1", "p1", "p2", "p3")),
            file.path(dir, "k12jobanalysis.csv"), row.names = FALSE)
  write.csv(data.frame(Broad_Category = c("Math", "Math", "Secondary Social Studies", "Other", "Math"),
                       Archive_Date = c("2026-11-24", "2026-11-24", "2026-11-24", "2026-12-01", "2026-12-01"),
                       District = c("Tribal Elem", "Tribal HS", "Town SD", "Town SD", "Town SD"), sum = c(1L, 2L, 3L, 4L, 5L)),
            file.path(dir, "allsum.csv"), row.names = FALSE)
}

test_that("k12_history_tables reads the K-12 history as written, or merged under relabel", {
  dir <- withr::local_tempdir()
  write_k12_files(dir)
  t <- k12_history_tables(dir)
  expect_named(t, c("k12_district_weekly_totals", "job_duration_spells", "k12nowsum", "k12_history",
                    "k12_teacher_current_counts", "k12sum"))
  # The trend lines: short labels, no "Other", every category x week x district (missing ones 0).
  s <- t$k12sum
  expect_setequal(s$Broad_Category, c("Math", "Soc. St."))
  expect_equal(nrow(s), 2 * 2 * 3)
  expect_equal(s$sum[s$Broad_Category == "Math" & s$District == "Tribal Elem" & s$Archive_Date == as.Date("2026-12-01")], 0)
  expect_equal(t$job_duration_spells, data.frame())
  expect_setequal(t$k12nowsum$Broad_Category, c("Math", "Soc. St."))
  expect_equal(nrow(t$k12_district_weekly_totals), 4)
  # One per Posting_ID: the repeated p1 row counts once.
  expect_equal(t$k12_teacher_current_counts$TeacherCurrentCount[t$k12_teacher_current_counts$District == "Tribal Elem"], 1L)

  merged <- k12_history_tables(dir, relabel = function(d) ifelse(grepl("^Tribal", d), "Tribal School", d))
  w <- merged$k12_district_weekly_totals
  expect_equal(w$n[w$District == "Tribal School" & w$Archive_Date == as.Date("2026-12-01")], 5L)
  expect_equal(w$n_not_marked[w$District == "Tribal School" & w$Archive_Date == as.Date("2026-12-01")], 2L)
  expect_equal(merged$k12nowsum$Sum[merged$k12nowsum$District == "Tribal School"], 3L)
  ms <- merged$k12sum
  expect_equal(ms$sum[ms$District == "Tribal School" & ms$Broad_Category == "Math" & ms$Archive_Date == as.Date("2026-11-24")], 3L)
  expect_equal(merged$k12_teacher_current_counts$TeacherCurrentCount[merged$k12_teacher_current_counts$District == "Tribal School"], 2L)
})

test_that("he_campus_map_rows builds the campus dots with the state's coverage value", {
  pts <- data.frame(.Map_Name = "College A (Branch)", Institution = "College A", Campus_Town = "Branch",
                    Campus_County = "Big County", Campus_Latitude = 45, Campus_Longitude = -110)
  map2 <- data.frame(Name = "College A", Link = "https://a.edu/jobs")
  counts <- data.frame(Institution = "College A (Branch)", CurrentCount = 2L)
  titles <- data.frame(Institution = "College A (Branch)", SampleTitles = "Nurse")
  new <- data.frame(Institution = character(0), WeeklyNew = integer(0))
  ctx <- data.frame(County = "Big County", Median_Household_Income = 60000)
  wy <- he_campus_map_rows(pts, map2, counts, titles, new, ctx)
  expect_equal(wy$Data_Coverage, "Full")
  expect_false(wy$Vacancy_Rate_Shared)
  expect_equal(wy$WeeklyNew, 0L)
  expect_equal(wy$Link, "https://a.edu/jobs")
  expect_match(wy$Campus_Note, "A campus or site of College A", fixed = TRUE)
  mt <- he_campus_map_rows(pts, map2, counts, titles, new, ctx, data_coverage = NA_character_, vacancy_rate_shared = FALSE)
  expect_identical(mt$Data_Coverage, NA_character_)
  expect_false("Vacancy_Rate_Shared" %in% names(mt))
})

test_that("he_jobs_table builds the college Jobs table with the estimate, first-seen and relative dates", {
  skip_if_not_installed("writexl")
  dir <- withr::local_tempdir()
  hd <- data.frame(Institution = c("College B", "College A", "College A"),
                   Title = c("Custodian", "Biology Faculty", "Business Manager"),
                   Location = "Town", Posted_Date = c("Posted 2 weeks ago", NA, "2026-11-20"),
                   Link = c("https://b/1", "https://a/1", "https://a/2"),
                   Archive_Date = "2026-12-01", Pay_Min = c(NA, 60000, NA), Pay_Max = NA,
                   Pay_Unit = c(NA, "year", NA), Est_Pay = c(NA, NA, 52000), Est_Pay_Unit = c(NA, NA, "year"),
                   Est_Occupation = c(NA, NA, "management"), Est_Area = c(NA, NA, "College A"))
  writexl::write_xlsx(hd, file.path(dir, "hedata.xlsx"))
  fs <- data.frame(Segment = "HE", Key = first_seen_key("College A", "Biology Faculty", "https://a/1"),
                   First_Seen = "2026-10-06", Left_Censored = "FALSE")
  t <- he_jobs_table(dir, first_seen_table = fs)
  expect_equal(t$Institution, c("College A", "College A", "College B"))  # sorted by college and title
  expect_true(all(c("Posted Pay", "Typical pay (est.)", "Appointment", ".Job_Type", ".Not_Marked", "Posted / listed",
                    "Campus_Town", "Place_Basis") %in% names(t)))
  expect_equal(t$`Posted / listed`[t$Institution == "College B"], "About 2026-11-17")
  expect_equal(t$`Typical pay (est.)`[t$Title == "Business Manager"],
               format_he_estimate(52000, "year", "management", "College A", NA, NA, FALSE))
  expect_equal(t$`Posted / listed`[t$Title == "Biology Faculty"], "First seen 2026-10-06")
  expect_equal(t$Link[1], '<a href="https://a/1" target="_blank">https://a/1</a>')
})
