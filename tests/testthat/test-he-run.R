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
