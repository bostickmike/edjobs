test_that("boards_not_read() lists unread and part-read boards with reason and link", {
  k12 <- data.frame(District = c("Broadview Public Schools", "Billings", "Bozeman", "Whitewater"),
                    Platform = c("RobotsTxt", "AppliTrack", "Paused", "Paused"),
                    Job_Link = c("https://www.broadviewschools.org/apps/jobs/", "https://x", "", NA),
                    stringsAsFactors = FALSE)
  he <- data.frame(Institution = c("Sheridan College", "Casper College", "Bridgerland Technical College"),
                   Platform = c("PeopleAdmin", "Neogov", "RobotsTxt"),
                   Job_Link = c("https://jobs.sheridan.edu", "https://y", "https://secure7.saashr.com/ta/6211822.careers"),
                   stringsAsFactors = FALSE)
  b <- boards_not_read(k12, he)
  expect_equal(b$Name, c("Bozeman", "Broadview Public Schools", "Whitewater", "Bridgerland Technical College",
                         "Sheridan College"))
  expect_equal(b$Sector, c(rep("K-12", 3), rep("Higher education", 2)))
  expect_equal(b$Reason[2], BOARD_NOT_READ_REASONS[["RobotsTxt"]])
  expect_match(b$Reason[5], "^Read in part")
  expect_true(is.na(b$Link[1]) && is.na(b$Link[3]))
  # A state may drop a reason (Montana reads PeopleAdmin's feed too, and may not list it).
  expect_false("Sheridan College" %in% boards_not_read(NULL, he, BOARD_NOT_READ_REASONS[c("RobotsTxt", "Paused")])$Name)
  expect_named(boards_not_read(NULL, NULL), c("Name", "Sector", "Reason", "Link"))

  dir <- withr::local_tempdir()
  write_boards_not_read(k12, he, app_dir = dir)
  back <- read.csv(file.path(dir, "boards_not_read.csv"), colClasses = "character")
  expect_equal(nrow(back), 5)

  card <- as.character(boards_not_read_card(b))
  expect_match(card, '<a href="https://www.broadviewschools.org/apps/jobs/" target="_blank" rel="noopener">Broadview Public Schools</a>',
               fixed = TRUE)
  expect_match(card, "<td>Bozeman</td>", fixed = TRUE)
  expect_null(boards_not_read_card(NULL))
  expect_null(boards_not_read_card(b[0, ]))
})

test_that("a robots.txt tier hides posting figures like a not-read one", {
  df <- data.frame(District = c("a", "b", "c"), Data_Coverage = c(ROBOTS_COVERAGE, NOT_READ_COVERAGE, "Full"),
                   CurrentCount = c(0, 0, 4), WeeklyNew = c(0, 0, 1), stringsAsFactors = FALSE)
  m <- mask_not_read_counts(df)
  expect_equal(m$CurrentCount, c(NA, NA, 4))
})
