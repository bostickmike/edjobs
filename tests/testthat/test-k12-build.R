# build_k12() (gap 3 slice 4): the weekly K-12 build as one call, state differences as k12_config() data and hooks.

k12_build_test_registry <- function() {
  data.frame(District = c("Alpha SD", "Beta SD"), NCES_LEAID = c("9900001", "9900002"),
             City = c("Alphaville", "Betatown"), County = c("North County", "South County"),
             Latitude = c(45, 46), Longitude = c(-110, -111), Platform = c("AppliTrack", "TedK12"),
             Platform_Key = c("alpha", ""), Job_Link = c("https://alpha.example", "https://beta.example"),
             List_Start = "", List_Stop = "", List_Skip = "", stringsAsFactors = FALSE)
}

k12_build_test_oews <- function() {
  data.frame(Area_Code = c("9900000", "9900001"), Area_Name = c("Toyland", "North County"),
             SOC = c("252021", "252021"), Occupation = c("Elementary school teachers", "Elementary school teachers"),
             Annual_Median = c(50000, 52000), Hourly_Median = c(NA_real_, NA_real_), Year = c("2025", "2025"),
             stringsAsFactors = FALSE)
}

test_that("build_k12() runs feed_step, text_cols, fill_locations, identity, after_identity, archive, combinedclean and history", {
  dir <- withr::local_tempdir(); withr::local_dir(dir)
  withr::defer(set_state_config(NULL))
  areas <- system.file("toystate", "oews_areas.csv", package = "edjobs")
  reg <- k12_build_test_registry()
  towns <- data.frame(NCES_LEAID = c("9900001", "9900002"), Office_Town = c("Alphaville", "Betatown"),
                      School_Towns = c("Alphaville", "Betatown"), CCD_Year = c("2025", "2025"), stringsAsFactors = FALSE)
  feed_label <- "Statewide Feed"
  feed_url <- "https://feed.example/list"

  seen_feed_stale <- NULL
  seen_after_extras <- NULL
  k12 <- k12_config(
    feed_step = function(frames, run_date, registry) {
      # Board rows are already flagged; feed rows are not flagged by date.
      seen_feed_stale <<- frames$feed$Stale_Reason
      board <- frames$board
      feed <- frames$feed
      board$Also_On_Feed <- c(TRUE, FALSE, FALSE)
      feed$Also_On_Feed <- FALSE
      list(rows = dplyr::bind_rows(board, feed), extras = list(feed_checks = data.frame(n = nrow(feed))))
    },
    text_cols = c("title", "location"),
    fill_locations = TRUE,
    correct_feed_locations = TRUE,
    identity = function(df) k12_posting_identity(df),
    after_identity = function(df, run_date, registry, feed_extras) {
      seen_after_extras <<- feed_extras
      df$Extra_Col <- paste0("checked:", nrow(feed_extras$feed_checks))
      df
    },
    refresh_endings = FALSE,
    history_id_col = "Posting_ID"
  )
  set_state_config(state_config("Toyland", "99", "app", oews_areas = areas,
                                feed = list(short_name = "FEED", label = feed_label, url = feed_url, discrepancy_file = "d.csv"),
                                k12 = k12))

  board_df <- data.frame(
    title = c("Elementary Teacher - Open Until Filled", "Old Principal", "Sample Certified Position"),
    date_posted = c("11/01/2026", "2024-01-01", "2026-11-02"),
    position = NA_character_,
    location = c("Line1\nLine2", "", ""),
    url = c("https://alpha.example/1", "https://alpha.example/2", "https://alpha.example/3"),
    District = c("Alpha SD", "Alpha SD", "Alpha SD"),
    Posting_Source = "AppliTrack (direct district board)",
    stringsAsFactors = FALSE
  )
  feed_df <- data.frame(
    title = "Elementary Teacher",
    date_posted = "2026-11-02",
    position = NA_character_,
    location = "Wrongtown",
    url = feed_url,
    District = "Beta SD",
    Posting_Source = feed_label,
    stringsAsFactors = FALSE
  )

  res <- suppressMessages(build_k12(list(board = board_df, feed = feed_df), registry = reg,
                                    run_date = as.Date("2026-11-02"), district_towns = towns,
                                    oews_wages = k12_build_test_oews()))
  expect_true(is.na(seen_feed_stale))
  expect_equal(seen_after_extras$feed_checks$n, 1L)
  expect_equal(res$feed_extras$feed_checks$n, 1L)

  arch <- utils::read.csv("Archivek12_Data/combined_2026-11-02.csv", stringsAsFactors = FALSE)
  expect_equal(nrow(arch), 4L)                                              # archive keeps stale + placeholder rows
  expect_equal(arch$title[1], "Elementary Teacher")                         # move_title_detail() stripped suffix
  expect_equal(arch$location[1], "Line1 Line2")                             # text_cols repaired newline in location
  expect_equal(arch$location[4], "Betatown")                                # correct_feed_locations fixed Wrongtown
  expect_equal(arch$Stale_Reason[2], STALE_POSTED_REASON)                   # stale board ad flagged
  expect_true(all(arch$Extra_Col == "checked:1"))

  cc <- utils::read.csv("app/combinedclean.csv", stringsAsFactors = FALSE)
  expect_equal(nrow(cc), 2L)                                                # stale & placeholder excluded
  expect_named(cc, K12_POSTING_COLUMNS)
  expect_equal(cc$Est_Pay[1], 52000)                                        # North County OEWS estimate attached
  expect_true(file.exists("app/k12jobanalysis.csv"))
  expect_true(file.exists("app/k12_district_weekly_totals.csv"))
})

test_that("build_k12() handles empty frames and validates k12_config() / config", {
  dir <- withr::local_tempdir(); withr::local_dir(dir)
  withr::defer(set_state_config(NULL))
  areas <- system.file("toystate", "oews_areas.csv", package = "edjobs")
  reg <- k12_build_test_registry()
  empty <- data.frame(title = character(0), date_posted = character(0), position = character(0),
                      location = character(0), url = character(0), District = character(0),
                      Posting_Source = character(0), stringsAsFactors = FALSE)
  set_state_config(state_config("Toyland", "99", "app", oews_areas = areas,
                                k12 = k12_config(fill_locations = FALSE, refresh_endings = FALSE)))
  res <- suppressMessages(build_k12(list(empty), registry = reg, run_date = as.Date("2026-11-02"),
                                    oews_wages = k12_build_test_oews()))
  expect_equal(nrow(res$archived), 0L)
  expect_equal(nrow(res$combinedclean), 0L)
  expect_true(file.exists("Archivek12_Data/combined_2026-11-02.csv"))
  expect_true(file.exists("app/combinedclean.csv"))

  expect_error(k12_config(feed_step = "nope"), "is.function")
  expect_error(k12_config(fill_locations = "yes"), "is.logical")
  expect_error(k12_config(archive_dir = ""), "nzchar")
  set_state_config(NULL)
  expect_error(build_k12(list(empty), registry = reg), "set_state_config")
})
