# Readers added for the private colleges (0.182.0, Mike 2026-12-09). Every fixture is a real capture from 2026-12-09
# (claude-notes/2026-12-09_private-colleges/), except Montana's two older ones, which moved with their readers.
pc_fx <- function(name) paste(readLines(test_path("fixtures", name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")

test_that("Workday: BYU's faculty list, one job's record, Ensign's list", {
  d <- parse_workday_jobs(pc_fx("workday_byu_faculty-careers_2026-12-09.json"),
                          "https://byu.wd1.myworkdayjobs.com/faculty-careers")
  expect_equal(nrow(d), 11)
  expect_equal(anyDuplicated(d$Posting_ID), 0)
  expect_equal(d$Title[1], "Ultrasound Educator - School of Medicine - Part-time Faculty")
  expect_equal(d$Location[1], "Provo, UT")
  expect_equal(d$Posting_ID[1], "workday:byu:JR-14542")
  expect_equal(d$Link[1], paste0("https://byu.wd1.myworkdayjobs.com/faculty-careers/job/Provo-UT/",
                                 "Ultrasound-Educator---School-of-Medicine---Part-time-Faculty_JR-14542"))
  j <- parse_workday_job(pc_fx("workday_byu_job_JR-14542_2026-12-09.json"))
  expect_equal(j$Posted_Date, "2026-12-09")
  expect_equal(j$Close_Date, "2026-12-23")
  expect_equal(j$Time_Type, "Part time")
  e <- parse_workday_jobs(pc_fx("workday_ensigncollege_2026-12-09.json"),
                          "https://ensigncollege.wd501.myworkdayjobs.com/en-US/ensigncollege")
  expect_equal(nrow(e), 13)
  expect_match(e$Posting_ID[1], "^workday:ensigncollege:R[0-9]+$")
  expect_match(e$Link[1], "^https://ensigncollege\\.wd501\\.myworkdayjobs\\.com/ensigncollege/job/")
  expect_error(workday_site("https://example.com/jobs"), "not a job site")
})

test_that("fetch_workday_postings() pages the list and fills each job from its record", {
  list_json <- pc_fx("workday_byu_faculty-careers_2026-12-09.json")
  job_json <- pc_fx("workday_byu_job_JR-14542_2026-12-09.json")
  seen <- character(0)
  httr2::local_mocked_responses(function(req) {
    seen <<- c(seen, req$url)
    body <- if (grepl("/jobs$", req$url)) list_json else if (grepl("JR-14542$", req$url)) job_json else "{}"
    httr2::response(200, headers = list("Content-Type" = "application/json"), body = charToRaw(body))
  })
  d <- fetch_workday_postings("https://byu.wd1.myworkdayjobs.com/faculty-careers", pause = 0, detail_pause = 0,
                              today = as.Date("2026-12-09"))
  expect_equal(sum(grepl("/wday/cxs/byu/faculty-careers/jobs$", seen)), 1)   # total 11: one page
  expect_equal(nrow(d), 11)
  expect_false(any(c("Path", "Api") %in% names(d)))
  first <- d[d$Posting_ID == "workday:byu:JR-14542", ]
  expect_equal(c(first$Posted_Date, first$Close_Date), c("2026-12-09", "2026-12-23"))
  # A job whose record is empty keeps its list row and the list's date ("Posted Yesterday").
  expect_equal(d$Posted_Date[d$Posting_ID == "workday:byu:JR-14504"], "2026-12-08")
})

test_that("Workday: the list's relative dates, and a refused record stops the records but keeps the list", {
  expect_equal(workday_posted_on(c("Posted Today", "Posted Yesterday", "Posted 7 Days Ago", "Posted 30+ Days Ago", NA),
                                 as.Date("2026-12-09")),
               c("2026-12-09", "2026-12-08", "2026-12-02", NA, NA))
  list_json <- pc_fx("workday_byu_faculty-careers_2026-12-09.json")
  records <- 0
  httr2::local_mocked_responses(function(req) {
    if (grepl("/jobs$", req$url)) return(httr2::response(200, headers = list("Content-Type" = "application/json"),
                                                          body = charToRaw(list_json)))
    records <<- records + 1
    httr2::response(429)
  })
  expect_message(d <- fetch_workday_postings("https://byu.wd1.myworkdayjobs.com/faculty-careers", pause = 0,
                                             detail_pause = 0, today = as.Date("2026-12-09")), "HTTP 429 at new record 1 of 11")
  expect_equal(records, 1)
  expect_equal(nrow(d), 11)
  expect_equal(d$Posted_Date[1], "2026-12-09")
})

test_that("Workday: a record read in an earlier run is carried forward; only new postings are requested", {
  list_json <- pc_fx("workday_byu_faculty-careers_2026-12-09.json")
  job_json <- pc_fx("workday_byu_job_JR-14542_2026-12-09.json")
  path <- withr::local_tempfile(fileext = ".csv")
  records <- character(0)
  httr2::local_mocked_responses(function(req) {
    if (!grepl("/jobs$", req$url)) records <<- c(records, req$url)
    body <- if (grepl("/jobs$", req$url)) list_json else if (grepl("JR-14542$", req$url)) job_json else "{}"
    httr2::response(200, headers = list("Content-Type" = "application/json"), body = charToRaw(body))
  })
  # A saved record of another board, and one of this board no longer listed.
  write.csv(data.frame(Posting_ID = c("workday:ensigncollege:R1", "workday:byu:JR-1"), Read_Date = "2026-12-01",
                       Location = "Provo, UT", Posted_Date = "2026-11-01", Close_Date = NA, Time_Type = NA,
                       Pay_Min = NA, Pay_Max = NA, Pay_Unit = NA, Pay_Text = NA),
            path, row.names = FALSE, na = "")
  d1 <- fetch_workday_postings("https://byu.wd1.myworkdayjobs.com/faculty-careers", pause = 0, detail_pause = 0,
                               today = as.Date("2026-12-09"), records = path)
  expect_length(records, 11)
  saved <- read_posting_records(path)
  expect_setequal(saved$Posting_ID, c("workday:ensigncollege:R1", d1$Posting_ID))
  expect_equal(saved$Close_Date[saved$Posting_ID == "workday:byu:JR-14542"], "2026-12-23")
  # Next run: nothing new, so no record is requested, and the rows match the first run's.
  records <- character(0)
  d2 <- fetch_workday_postings("https://byu.wd1.myworkdayjobs.com/faculty-careers", pause = 0, detail_pause = 0,
                               today = as.Date("2026-12-09"), records = path)
  expect_length(records, 0)
  expect_equal(d2, d1)
  # No path: nothing read or saved, every record requested.
  records <- character(0)
  d3 <- fetch_workday_postings("https://byu.wd1.myworkdayjobs.com/faculty-careers", pause = 0, detail_pause = 0,
                               today = as.Date("2026-12-09"), records = NA_character_)
  expect_length(records, 11)
  expect_equal(d3, d1)
})

test_that("Workday: after a 429, saved records still fill their rows and the unread ones stay unsaved", {
  list_json <- pc_fx("workday_byu_faculty-careers_2026-12-09.json")
  path <- withr::local_tempfile(fileext = ".csv")
  ids <- parse_workday_jobs(list_json, "https://byu.wd1.myworkdayjobs.com/faculty-careers")$Posting_ID
  write.csv(data.frame(Posting_ID = ids[2], Read_Date = "2026-12-01", Location = "Provo, UT",
                       Posted_Date = "2026-11-02", Close_Date = "2026-12-31", Time_Type = "Full time",
                       Pay_Min = 50000, Pay_Max = 60000, Pay_Unit = "year", Pay_Text = "$50,000 - $60,000"),
            path, row.names = FALSE, na = "")
  httr2::local_mocked_responses(function(req) {
    if (grepl("/jobs$", req$url)) return(httr2::response(200, headers = list("Content-Type" = "application/json"),
                                                          body = charToRaw(list_json)))
    httr2::response(429)
  })
  expect_message(d <- fetch_workday_postings("https://byu.wd1.myworkdayjobs.com/faculty-careers", pause = 0,
                                             detail_pause = 0, today = as.Date("2026-12-09"), records = path),
                 "HTTP 429 at new record 1 of 10")
  row <- d[d$Posting_ID == ids[2], ]
  expect_equal(c(row$Posted_Date, row$Close_Date, row$Pay_Text), c("2026-11-02", "2026-12-31", "$50,000 - $60,000"))
  expect_equal(read_posting_records(path)$Posting_ID, ids[2])
})

test_that("ADP Workforce Now: Providence (moved from Montana), Westminster, Rocky Mountain University", {
  cid <- "7b7a7621-2d08-46ed-a694-79735466f015"
  d <- parse_adp_workforcenow_postings(pc_fx("adp_uprovidence_jobs.json"), cid, "19000101_000001")
  expect_equal(nrow(d), 4)
  expect_equal(d$Title[1], "Adjunct Instructor of Biology")
  expect_equal(d$Location[1], "Great Falls")
  expect_equal(d$Posted_Date[1], "2026-07-31")
  expect_equal(d$Link[1], paste0("https://workforcenow.adp.com/mascsr/default/mdf/recruitment/recruitment.html?cid=",
                                 cid, "&ccId=19000101_000001&type=JS&lang=en_US&jobId=566249"))
  expect_equal(names(parse_adp_workforcenow_postings('{"jobRequisitions":[]}', cid, "x")),
               c("Title", "Location", "Posted_Date", "Link"))
  w <- parse_adp_workforcenow_postings(pc_fx("adp_westminster_2026-12-09.json"), "8b104a38", "19000101_000001")
  expect_equal(nrow(w), 7)
  expect_equal(w$Title[1], "Athletic Trainer")
  r <- parse_adp_workforcenow_postings(pc_fx("adp_rmuohp_2026-12-09.json"), "71ced8b0", "9200946555009_3")
  expect_equal(nrow(r), 15)
  expect_equal(r$Location[1], "Provo")
  httr2::local_mocked_responses(list(httr2::response(200, headers = list("Content-Type" = "application/json"),
                                                     body = charToRaw(pc_fx("adp_uprovidence_jobs.json")))))
  expect_equal(nrow(fetch_adp_workforcenow_postings(cid, "19000101_000001", "University of Providence")), 4)
})

test_that("JazzHR: Montana Tech's board with Highlands College split out (moved from Montana); Noorda", {
  m <- parse_jazzhr_postings(pc_fx("jazzhr_montanatech.html"), "Montana Tech", "Highlands College")
  expect_equal(nrow(m), 15)
  expect_equal(m$Location[1:3], c("All Departments", "All Departments", "Admissions"))
  expect_true(all(m$Institution[m$Location == "Highlands College"] == "Highlands College"))
  expect_true(any(m$Location == "Highlands College"))
  expect_true(all(m$Institution[m$Location != "Highlands College"] == "Montana Tech"))
  expect_equal(m$Link[3], "https://montanatechuniversity.applytojob.com/apply/KObLHITePi/Admissions-Representative-II")
  expect_true(all(is.na(m$Posted_Date)))
  # Without the department list every posting is the board's institution.
  expect_true(all(parse_jazzhr_postings(pc_fx("jazzhr_montanatech.html"), "Montana Tech")$Institution == "Montana Tech"))
  n <- parse_jazzhr_postings(pc_fx("jazzhr_noorda_2026-12-09.html"), "Noorda College of Osteopathic Medicine")
  expect_equal(nrow(n), 4)
  expect_true("Faculty Clerkship Director for Pediatrics" %in% n$Title)
  expect_equal(nrow(parse_jazzhr_postings("<html><body></body></html>", "X")), 0)
})

test_that("Paylocity: Joyce's and WyoTech's boards, kept to their state", {
  j <- parse_paylocity_jobs(pc_fx("paylocity_joyce_2026-12-09.html"))
  expect_equal(nrow(j), 29)
  expect_equal(anyDuplicated(j$Posting_ID), 0)
  ut <- keep_location_postings(j, "UT$")
  expect_equal(nrow(ut), 8)
  expect_true(all(ut$Location == "Draper, UT"))
  expect_true("Professor of Nursing Simulation (Full-Time, On-Campus)" %in% ut$Title)
  w <- keep_location_postings(parse_paylocity_jobs(pc_fx("paylocity_wyotech_2026-12-09.html")), "WY$")
  expect_equal(nrow(w), 11)
  expect_true(all(w$Location == "Laramie, WY"))
  expect_match(w$Link[1], "^https://recruiting\\.paylocity\\.com/Recruiting/Jobs/Details/[0-9]+$")
  expect_match(w$Posted_Date[1], "^2026-[0-9]{2}-[0-9]{2}$")
  expect_equal(nrow(parse_paylocity_jobs("<html></html>")), 0)
})

test_that("SmartRecruiters: Unitek's location groups and a group's remaining jobs", {
  g <- parse_smartrecruiters_groups(pc_fx("smartrecruiters_unitek_groups1_2026-12-09.html"), "UnitekLearning")
  expect_equal(g$Group_Count[match(c("Layton, UT", "Murray, UT"), g$Location)], c(5L, 14L))
  expect_equal(sum(g$Location == "Murray, UT"), 9)
  expect_match(g$Posting_ID[1], "^smartrecruiters:UnitekLearning:[0-9]+$")
  main <- pc_fx("smartrecruiters_unitek_2026-12-09.html")
  groups1 <- pc_fx("smartrecruiters_unitek_groups1_2026-12-09.html")
  more <- pc_fx("smartrecruiters_unitek_more_murray_2026-12-09.html")
  httr2::local_mocked_responses(function(req) {
    u <- utils::URLdecode(req$url)
    body <- if (grepl("/api/groups\\?page=1$", u)) groups1 else if (grepl("/api/more.*Murray, UT, US.*page=1$", u)) more else
      if (grepl("/api/", u)) "<html></html>" else main
    httr2::response(200, headers = list("Content-Type" = "text/html"), body = charToRaw(body))
  })
  d <- fetch_smartrecruiters_postings("UnitekLearning", pause = 0)
  expect_equal(sum(d$Location == "Murray, UT"), 14)
  expect_equal(sum(d$Location == "Layton, UT"), 5)
  expect_equal(anyDuplicated(d$Posting_ID), 0)
  expect_false("Group_Count" %in% names(d))
  expect_equal(nrow(keep_location_postings(d, "^(Layton|Murray), UT$")), 19)
})

test_that("a registry row's Location_Pattern filters its postings, except on SharesBoard rows", {
  df <- data.frame(Title = c("a", "b", "c"), Location = c("Laramie, WY", "Detroit, MI", NA))
  expect_equal(keep_location_postings(df, "WY$")$Title, "a")
  expect_equal(nrow(keep_location_postings(df, NA)), 3)
  expect_equal(nrow(keep_location_postings(df, "")), 3)
  expect_error(keep_location_postings(data.frame(Title = "a"), "WY$"), "no Location column")
  reg <- data.frame(Institution = c("WyoTech", "Helena College", "Casper College"),
                    Platform = c("Paylocity", "SharesBoard", "Neogov"),
                    Feed_URL = c("https://recruiting.paylocity.com/x", "ummissoula", "caspercollege"),
                    Location_Pattern = c("WY$", "^Helena College", ""), stringsAsFactors = FALSE)
  src <- scraper_registry(reg, "Institution", "he_institution_registry.csv", specs = default_scraper_specs())
  expect_equal(resolve_scraper_call("WyoTech", list(src))$keep_location, "WY$")
  expect_true(is.na(resolve_scraper_call("Casper College", list(src))$keep_location))
  sb <- scraper_call_for_row(src, reg[2, ])
  expect_true(is.null(sb) || is.na(sb$keep_location))
  call <- list(fn = "fake_board", args = list(), session = FALSE, map = FALSE, keep_location = "WY$")
  fake_board <- function() df
  expect_equal(run_scraper_call(call)$Title, "a")
  specs <- default_scraper_specs()
  expect_equal(c(specs$Workday$fn, specs$AdpWorkforceNow$fn, specs$JazzHR$fn, specs$Paylocity$fn,
                 specs$SmartRecruiters$fn),
               c("fetch_workday_postings", "fetch_adp_workforcenow_postings", "fetch_jazzhr_postings",
                 "fetch_paylocity_postings", "fetch_smartrecruiters_postings"))
})
