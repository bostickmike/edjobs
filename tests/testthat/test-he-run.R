# run_he() (gap 3 slice 1a, 0.119.0): the college run as one call, the state's differences as he_config() data and
# hooks (Mike's option A, 2026-11-28). Toy colleges in a temp folder; the stages themselves have their own tests.
he_run_registry <- function() {
  data.frame(Institution = c("Alpha College", "Beta U"), Platform = c("JobBoard", "JobBoard"),
             Feed_URL = c("https://alpha.example/feed", "https://beta.example/feed"),
             Job_Link = c("https://alpha.example", "https://beta.example"), Town = c("Alphaville", "Betatown"),
             County = c("North", "South"), Latitude = c(45, 46), Longitude = c(-110, -111), stringsAsFactors = FALSE)
}

test_that("scrape_he() + run_he() scrape, archive as scraped, writes the dashboard rows and the history, with the state's hooks", {
  skip_if_not_installed("writexl")
  dir <- withr::local_tempdir(); withr::local_dir(dir)
  withr::defer(set_state_config(NULL))
  utils::write.csv(data.frame(Town = c("Alphaville", "Betatown"), County = c("North", "South"), Latitude = c(45, 46),
                              Longitude = c(-110, -111)), "places.csv", row.names = FALSE)
  fetch_board_postings <- function(url) data.frame(Title = c("Professor of Biology", "Sample Certified Position"), Location = "",
                                                   Posted_Date = "2026-11-01", Link = paste0(url, "/1"))
  reg <- he_run_registry()
  src <- scraper_registry(reg, "Institution", "he run toy", specs = list(JobBoard = scraper_spec("fetch_board_postings", "Feed_URL")))
  extra <- list(gamma = function(registry, scrape) data.frame(Title = "Instructor", Location = "", Posted_Date = "2026-11-02",
                                                      Link = "https://gamma.example/9", Institution = "Alpha Colege"))
  he <- he_config(platforms = list(boards = "JobBoard"), extra_sources = extra, frame_order = c("gamma", "boards"),
                  canonicalize = function(x) ifelse(x == "Alpha Colege", "Alpha College", x),
                  after_finish = function(d) { d$Est_Note <- "after"; d })
  set_state_config(state_config("Montana", "30", "app", he = he))
  frames <- scrape_he(registry = reg, source = src, envir = environment())
  expect_equal(names(frames), c("gamma", "boards"))
  out <- run_he(frames, registry = reg, run_date = as.Date("2026-11-02"))
  # The archive is the scrape as bound, in frame_order, before anything is dropped or renamed.
  arch <- as.data.frame(readxl::read_excel("Archived_HE_Data/hedata_2026-11-02.xlsx"))
  expect_equal(arch$Title, c("Instructor", "Professor of Biology", "Sample Certified Position", "Professor of Biology", "Sample Certified Position"))
  expect_equal(arch$Institution[1], "Alpha Colege")
  # The dashboard rows: placeholder out, the state's after_finish run, canonical names in the history only.
  app <- as.data.frame(readxl::read_excel("app/hedata.xlsx"))
  expect_false("Sample Certified Position" %in% app$Title)
  expect_true(all(app$Est_Note == "after"))
  expect_equal(out$hedata$Institution[1], "Alpha College")
  expect_true(file.exists("app/facultydata.csv"))
  expect_equal(nrow(out$archived), 5)
})

test_that("he_config() checks its hooks and frame names", {
  expect_error(he_config(extra_sources = list(function(r, s) NULL)), "named list")
  expect_error(he_config(platforms = list(a = "X"), frame_order = c("a", "nope")), "nope")
  expect_error(state_config("Montana", "30", "app", he = list()), "he_config")
  expect_s3_class(he_config(), "edjobs_he_config")
})

test_that("he_salarymap_rows(): the registry is the list; fixed columns from it; names a college with no IPEDS unit ID", {
  reg <- he_run_registry()
  old <- data.frame(Name = c("Gone College", "Beta U", "Alpha College"), IPEDS_UNITID = c(1L, 2L, 3L),
                    County = c("X", "stale", "stale"), Longitude = 0, Latitude = 0, Link = "old", Enrollment = c(9, 8, 7))
  expect_message(out <- he_salarymap_rows(old, reg), "removed.*Gone College")
  expect_equal(out$Name, c("Beta U", "Alpha College"))            # kept rows in the file's order, the gone one out
  expect_equal(names(out), names(old))                            # columns as the file had them
  expect_equal(out$County, c("South", "North")); expect_equal(out$Link, c("https://beta.example", "https://alpha.example"))
  expect_equal(out$Enrollment, c(8, 7))                           # every other column kept
  new_reg <- rbind(reg, transform(reg[1, ], Institution = "Gamma Colege"))
  expect_message(out2 <- he_salarymap_rows(out, new_reg, data.frame(Name = c("Alpha College", "Beta U"), unitid = 1:2)),
                 "no IPEDS unitid for Gamma Colege")
  expect_equal(out2$Name[3], "Gamma Colege"); expect_true(is.na(out2$Enrollment[3]))
  expect_silent(he_salarymap_rows(out, reg, data.frame(Name = c("Alpha College", "Beta U"), unitid = 1:2)))
  expect_silent(he_salarymap_rows(out, reg, data.frame(Name = "Alpha College", unitid = 1L), ipeds_gaps = "Beta U"))
  fresh <- he_salarymap_rows(NULL, reg)
  expect_equal(names(fresh), c("Name", "County", "Longitude", "Latitude", "Link"))
})

test_that("k12_salarymap2_rows(): registry + extra entities are the list; fixed columns from it; NCES_LEAID an integer", {
  reg <- data.frame(District = c("A SD", "B SD"), NCES_LEAID = c("3000001", "3000002"), County = c("North", "South"),
                    Latitude = c(45, 46), Longitude = c(-110, -111), Job_Link = c("https://a", "https://b"))
  feed_only <- data.frame(District = "Boys School", NCES_LEAID = NA, County = "West", Latitude = 44, Longitude = -108,
                          Job_Link = "https://c")
  old <- data.frame(District = c("Gone SD", "B SD", "Boys School"), NCES_LEAID = c(1L, 3000002L, NA), CCD_Link = "x",
                    County = "stale", Latitude = 0, Longitude = 0, Job_Link = "old", Teachers = c(1, 2, 3))
  expect_message(expect_message(out <- k12_salarymap2_rows(old, reg, feed_only), "added.*A SD"), "removed.*Gone SD")
  expect_equal(out$District, c("B SD", "Boys School", "A SD"))
  expect_equal(names(out), names(old))
  expect_type(out$NCES_LEAID, "integer"); expect_equal(out$NCES_LEAID, c(3000002L, NA, 3000001L))
  expect_equal(out$County, c("South", "West", "North")); expect_equal(out$Teachers, c(2, 3, NA))
  expect_error(k12_salarymap2_rows(old, reg, transform(feed_only, District = "A SD")), "listed twice")
})
