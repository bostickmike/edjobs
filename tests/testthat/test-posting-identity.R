test_that("a posting's own link is its ID; a job number keeps it under two titles, another shared link doesn't", {
  # A SchoolSpring job number under two wordings in one run (WY 11-24: the board's title and WSBA's copy with
  # "Closes 1/24" added) is one posting: one ID, which collapse_duplicate_posting_ids() then counts once.
  rows <- data.frame(District = "Natrona School District 1", date_posted = "2026-11-24",
                     title = c("Kelly Walsh High School Principal to begin 27-28 SY", "Kelly Walsh High School Principal to begin 27-28 SY  Closes 1/24", "Cook"),
                     url = c("https://natronaschools.schoolspring.com/jobs/5997010", "https://natronaschools.schoolspring.com/?jobid=5997010",
                             "https://natronaschools.schoolspring.com/jobs/101"))
  out <- k12_posting_identity(rows)
  expect_equal(out$Posting_ID, c("schoolspring:5997010", "schoolspring:5997010", "schoolspring:101"))
  expect_equal(unique(out$Posting_Identity_Method), "Stable per-posting ID")
  # A link that is no job number (a state's own link ID, e.g. a PDF) held by two titles is a board page: fallback.
  pdf <- data.frame(District = "A SD", date_posted = "2026-11-02", title = c("Para", "Cook"),
                    url = "https://4.files.edl.io/ab/jobs.pdf")
  shared <- k12_posting_identity(pdf, link_id = rep("url:https://4.files.edl.io/ab/jobs.pdf", 2))
  expect_equal(shared$Posting_Identity_Method, rep("Source fallback: district + board + title + posted date", 2))
  expect_false(shared$Posting_ID[1] == shared$Posting_ID[2])
  # The same such link in two runs, one title each: an ID in both.
  two <- k12_posting_identity(pdf, run = c("2026-11-02", "2026-11-09"), link_id = rep("url:https://4.files.edl.io/ab/jobs.pdf", 2))
  expect_equal(two$Posting_ID, rep("url:https://4.files.edl.io/ab/jobs.pdf", 2))
})

test_that("the fetcher's posting_id is used when the link isn't a posting's", {
  rows <- data.frame(District = "A SD", title = "Para", url = "https://a.example/jobs", date_posted = "",
                     posting_id = c("SchoolSpring:para-aide-5569023"))
  expect_equal(k12_posting_identity(rows)$Posting_ID, "schoolspring:5569023")
  expect_true(is.na(k12_source_posting_id(c("fallback|x", "", NA))[1]))
  expect_true(all(is.na(k12_source_posting_id(c("fallback|x", "", NA, "fb | a sd | a.example | para | #1")))))
})

test_that("the fallback ignores location and source label, keeps the posted date, and numbers alike rows", {
  base <- data.frame(District = "Park County SD", title = "Para", url = "https://parkcounty.example/employment",
                     date_posted = "2026-11-02", location = "park high school", Posting_Source = "Edlio")
  moved <- transform(base, location = "livingston", Posting_Source = "Edlio (district site)")
  expect_equal(k12_posting_identity(base)$Posting_ID, k12_posting_identity(moved)$Posting_ID)
  redated <- transform(base, date_posted = "2026-11-09")
  expect_false(k12_posting_identity(base)$Posting_ID == k12_posting_identity(redated)$Posting_ID)
  # Case and spacing in district and title don't matter; a Date posted date gives the same ID as its text.
  respaced <- transform(base, District = "park  county sd", title = " PARA ", date_posted = as.Date("2026-11-02"))
  expect_equal(k12_posting_identity(respaced)$Posting_ID, k12_posting_identity(base)$Posting_ID)
  # Two alike rows in one run: #1 and #2, both kept; the numbering restarts in each run.
  twice <- k12_posting_identity(rbind(base, base, base), run = c("r1", "r1", "r2"))
  expect_equal(sub("^.*#", "", twice$Posting_ID), c("1", "2", "1"))
  expect_equal(twice$Posting_ID[1], twice$Posting_ID[3])
  # A different board (host) is a different posting.
  other <- transform(base, url = "https://parkcountyschools.example/employment")
  expect_false(k12_posting_identity(base)$Posting_ID == k12_posting_identity(other)$Posting_ID)
})

test_that("k12_posting_board(): host, AppliTrack tenant, no link, a named feed page", {
  expect_equal(k12_posting_board(c("https://www.applitrack.com/bgh2/onlineapp/default.aspx?AppliTrackJobId=337",
                                   "https://www.Example-SD.org/jobs?x=1", "", NA, "mailto:x@y.org",
                                   "https://www.wsba-wy.org/vacancies")),
               c("applitrack.com/bgh2", "example-sd.org", "no link", "no link", "no link", "wsba-wy.org"))
  expect_equal(k12_posting_board("https://www.wsba-wy.org/vacancies",
                                 feeds = c("WSBA statewide feed" = "https://www.wsba-wy.org/vacancies")),
               "WSBA statewide feed")
})

test_that("k12_posting_identity() checks its columns and handles no rows", {
  expect_error(k12_posting_identity(data.frame(District = "A", title = "B")), "url, date_posted")
  empty <- k12_posting_identity(data.frame(District = character(0), title = character(0), url = character(0),
                                           date_posted = character(0)))
  expect_named(empty, c("District", "title", "url", "date_posted", "Posting_ID", "Posting_Identity_Method"))
})

test_that("a fallback ID is printable and a rebuild passing it back in gives it again", {
  rows <- data.frame(District = "A SD", title = c("Para", "Para"), url = "https://a.example/jobs", date_posted = "2026-11-02")
  first <- k12_posting_identity(rows)
  expect_equal(first$Posting_ID, c("fb | a sd | a.example | para | 2026-11-02#1", "fb | a sd | a.example | para | 2026-11-02#2"))
  expect_false(any(grepl("[[:cntrl:]]", first$Posting_ID)))
  again <- k12_posting_identity(transform(rows, posting_id = first$Posting_ID))
  expect_equal(again$Posting_ID, first$Posting_ID)
  expect_equal(again$Posting_Identity_Method, first$Posting_Identity_Method)
})

test_that("a posting's own page or file is its ID; shared by two titles it is a board page (decision 2, 0.118.0)", {
  # Real links from MT's 2026-11-26 archive (St. Labre's Trakstar, an Edlio PDF) and OPI's listing page.
  expect_equal(k12_page_posting_id(c("https://stlabre.hire.trakstar.com/jobs/fk0pace/", "https://4.files.edl.io/AB12/Para.pdf",
                                     "https://apps.opi.mt.gov/mtjobsforteachers/frmJobListingPublic.aspx",
                                     "https://www.example-sd.org/employment", NA)),
               c("url:https://stlabre.hire.trakstar.com/jobs/fk0pace/", "url:https://4.files.edl.io/ab12/para.pdf", NA, NA, NA))
  rows <- data.frame(District = "Park County SD", date_posted = c("2026-11-02", "2026-11-09"), title = "Para",
                     url = "https://4.files.edl.io/ab12/para.pdf")
  # The same PDF re-dated: one ID (the file didn't change), not a fallback that the new date would split.
  out <- k12_posting_identity(rows, run = c("r1", "r2"))
  expect_equal(out$Posting_ID, rep("url:https://4.files.edl.io/ab12/para.pdf", 2))
  # One PDF listing two titles in a run: a board page, fallback for both.
  both <- k12_posting_identity(transform(rows, title = c("Para", "Cook"), date_posted = "2026-11-02"))
  expect_equal(both$Posting_Identity_Method, rep("Source fallback: district + board + title + posted date", 2))
  # A job number still comes first.
  expect_equal(k12_posting_identity(data.frame(District = "A", title = "T", date_posted = "",
                                               url = "https://a.schoolspring.com/jobs/5"))$Posting_ID, "schoolspring:5")
})
