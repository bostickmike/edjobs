# Job boards that blocked an update's request (blocked_boards.R, edjobs 0.160.0). Log rows follow the real
# scrape_log entries of Montana's 2026-12-03 update: every Finalsite board and Whitewater "HTTP 403 Forbidden."
# (a Cloudflare challenge), Sheridan's moved page "HTTP 404 Not Found.".

bb_log <- function(dir, rows) {
  log <- data.frame(timestamp = rows[, 1], source = rows[, 2], status = rows[, 3], n_rows = rows[, 4],
                    error_message = rows[, 5], stringsAsFactors = FALSE)
  log$error_message[log$error_message == ""] <- NA
  path <- file.path(dir, "scrape_log.csv")
  utils::write.csv(log, path, row.names = FALSE)
  path
}

bb_rows <- rbind(
  c("2026-12-03 16:53:50", "Manhattan School District", "error", "0", "HTTP 403 Forbidden."),
  c("2026-12-03 16:53:50", "Shepherd School District #37", "error", "0", "HTTP 403 Forbidden."),
  c("2026-12-03 16:54:10", "Sheridan Public Schools", "error", "0", "HTTP 404 Not Found."),
  c("2026-12-03 16:55:00", "Apptegy/chromote: Hamilton School District 3", "error", "0", "HTTP 403 Forbidden."),
  c("2026-12-03 16:56:00", "Missoula County Public Schools", "ok", "22", ""),
  c("2026-12-03 16:57:00", "Custer Public Schools", "error", "0", "HTTP 403 Forbidden."),
  c("2026-12-03 17:20:00", "Custer Public Schools", "ok", "5", ""),            # a later attempt that day worked
  c("2026-12-01 16:53:50", "Baker Public Schools", "error", "0", "HTTP 403 Forbidden."),  # an earlier update
  c("2026-12-03 16:58:00", "Reference: BLS OEWS role wages", "error", "0", "HTTP 403 Forbidden on api.bls.gov"))

test_that("blocked_board_sources: this update's 403s only, latest attempt, Apptegy prefix dropped", {
  dir <- withr::local_tempdir()
  path <- bb_log(dir, bb_rows)
  expect_identical(blocked_board_sources(path, as.Date("2026-12-03")),
                   c("Hamilton School District 3", "Manhattan School District", "Reference: BLS OEWS role wages",
                     "Shepherd School District #37"))
  expect_identical(blocked_board_sources(path, "2026-12-01"), "Baker Public Schools")
  expect_identical(blocked_board_sources(path, "2026-12-07"), character(0))
  expect_identical(blocked_board_sources(file.path(dir, "none.csv")), character(0))
})

test_that("refresh_data_coverage gives a blocked board BLOCKED_COVERAGE over its tier, this update only", {
  dir <- withr::local_tempdir(); app <- file.path(dir, "app"); dir.create(app)
  utils::write.csv(data.frame(District = c("Manhattan School District", "Sheridan Public Schools", "Missoula County Public Schools"),
                              Data_Coverage = "Full"), file.path(app, "salarymap2.csv"), row.names = FALSE)
  config <- state_config("MT", "30", app_dir = app)
  tiers <- data.frame(District = c("Manhattan School District", "Sheridan Public Schools"), Data_Coverage = "Partial")
  bb_log(dir, bb_rows)
  withr::with_dir(dir, {
    refresh_data_coverage(tiers, config = config, blocked = blocked_board_sources(run_date = "2026-12-03"))
  })
  back <- utils::read.csv(file.path(app, "salarymap2.csv"))
  expect_identical(back$Data_Coverage, c(BLOCKED_COVERAGE, "Partial", "Full"))
  # The default reads the working directory's log for today: yesterday's 403 is no longer this update's.
  today <- bb_rows[1:3, , drop = FALSE]; today[, 1] <- paste(format(Sys.Date()), "16:53:50")
  bb_log(dir, today)
  withr::with_dir(dir, refresh_data_coverage(tiers, config = config))
  expect_identical(utils::read.csv(file.path(app, "salarymap2.csv"))$Data_Coverage, c(BLOCKED_COVERAGE, "Partial", "Full"))
  today[, 1] <- paste(format(Sys.Date() - 1), "16:53:50")
  bb_log(dir, today)
  withr::with_dir(dir, refresh_data_coverage(tiers, config = config))
  expect_identical(utils::read.csv(file.path(app, "salarymap2.csv"))$Data_Coverage, c("Partial", "Partial", "Full"))
})

test_that("blocked_boards_note names the blocked districts, or says nothing", {
  counted <- "only postings on OPI's statewide board are counted for %s"
  p <- data.frame(District = c("Shepherd School District #37", "Baker Public Schools", "Billings Public Schools"),
                  Data_Coverage = c(BLOCKED_COVERAGE, BLOCKED_COVERAGE, "Full"))
  expect_identical(blocked_boards_note(p, counted), paste0(
    "The job boards of Baker Public Schools and Shepherd School District #37 refused automated ",
    "requests (marked \u201c", BLOCKED_COVERAGE, "\u201d), so only postings on OPI's statewide board are counted for ",
    "these districts; their own pages may list more openings."))
  expect_match(blocked_boards_note(p[-2, ], counted), "^The job board of Shepherd School District #37 .* for this district; its own page", perl = TRUE)
  expect_identical(blocked_boards_note(p[3, ], counted), "")
  expect_identical(blocked_boards_note(p["District"], counted), "")
  # A profile file published before edjobs 0.192.0 still carries the earlier value until the next update rewrites it
  p$Data_Coverage[1] <- "Board blocked automated requests in the latest update"
  expect_match(blocked_boards_note(p, counted), "Baker Public Schools and Shepherd School District #37 refused", fixed = TRUE)
})
