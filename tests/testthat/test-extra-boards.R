# Extra boards (0.176.0, Mike 2026-12-08: a district with a second board, Utah's Wasatch School District). The toy
# state's mocked boards stand in: Birch Valley's SchoolSpring board is filed as Alder Creek's extra board.

write_extra <- function(dir, rows) {
  path <- file.path(dir, "k12_extra_boards.csv")
  utils::write.csv(rows, path, row.names = FALSE)
  path
}

test_that("read_k12_extra_boards(): no file, none; each row becomes its district's registry row on the board", {
  env <- toy_state_env(); withr::defer(set_state_config(NULL))
  registry <- read_k12_registry(env$toy_registry_csv)
  dir <- withr::local_tempdir()
  none <- read_k12_extra_boards(file.path(dir, "nope.csv"), registry)
  expect_equal(nrow(none), 0)
  expect_true(all(c(K12_EXTRA_BOARD_COLUMNS, "Posting_Source") %in% names(none)))
  expect_equal(nrow(read_k12_extra_boards(file.path(dir, "nope.csv"), stop("registry read"))), 0)   # not read

  path <- write_extra(dir, data.frame(Board = "Alder Creek School District (SchoolSpring)", District = "Alder Creek School District",
                                      Platform = "SchoolSpring", Platform_Key = "birchvalley.schoolspring.com",
                                      Job_Link = "https://birchvalley.schoolspring.com/"))
  x <- read_k12_extra_boards(path, registry)
  alder <- registry[registry$District == "Alder Creek School District", ]
  expect_equal(x$Board, "Alder Creek School District (SchoolSpring)")
  expect_equal(x$District, "Alder Creek School District")
  expect_equal(x$Platform, "SchoolSpring")
  expect_equal(x$Platform_Key, "birchvalley.schoolspring.com")
  expect_equal(x$Posting_Source, x$Board)
  expect_equal(x$City, alder$City)                        # the district's own columns come along
  expect_equal(x$NCES_LEAID, alder$NCES_LEAID)
})

test_that("read_k12_extra_boards() checks the file", {
  env <- toy_state_env(); withr::defer(set_state_config(NULL))
  registry <- read_k12_registry(env$toy_registry_csv)
  dir <- withr::local_tempdir()
  row <- function(board, district) data.frame(Board = board, District = district, Platform = "SchoolSpring",
                                              Platform_Key = "birchvalley.schoolspring.com", Job_Link = "https://x/")
  expect_error(read_k12_extra_boards(write_extra(dir, row("B", "No Such District")), registry), "not in the registry")
  expect_error(read_k12_extra_boards(write_extra(dir, rbind(row("B", "Alder Creek School District"),
                                                            row("B", "Cedar Flats School District"))), registry), "unique")
  expect_error(read_k12_extra_boards(write_extra(dir, row("Cedar Flats School District", "Alder Creek School District")),
                                     registry), "is a registry district")
})

test_that("scrape_k12() reads an extra board under its own name and files its postings under its district", {
  env <- toy_state_env(); withr::defer(set_state_config(NULL))
  httr2::local_mocked_responses(toy_http(1))
  registry <- read_k12_registry(env$toy_registry_csv)
  dir <- withr::local_tempdir()
  board <- "Alder Creek School District (SchoolSpring)"
  extra <- read_k12_extra_boards(write_extra(dir, data.frame(Board = board, District = "Alder Creek School District",
                                                             Platform = "SchoolSpring", Platform_Key = "birchvalley.schoolspring.com",
                                                             Job_Link = "https://birchvalley.schoolspring.com/")), registry)
  withr::local_dir(dir)
  cfg <- current_state_config()
  cfg$k12 <- k12_config(platforms = list(applitrack = "AppliTrack", spring = "SchoolSpring"),
                        expected_cols = list(AppliTrack = "title", SchoolSpring = "title"))
  without <- suppressMessages(scrape_k12(cfg, registry, envir = asNamespace("edjobs"), extra_boards = NULL))
  with <- suppressMessages(scrape_k12(cfg, registry, envir = asNamespace("edjobs"), extra_boards = extra))
  birch <- without$spring[without$spring$District == "Birch Valley Public Schools", ]
  added <- with$spring[with$spring$District == "Alder Creek School District", ]
  expect_gt(nrow(birch), 0)
  expect_equal(nrow(added), nrow(birch))                  # the same board's postings, now also under Alder Creek
  expect_equal(sort(added$title), sort(birch$title))
  expect_true(all(added$Posting_Source == board))
  expect_equal(with$applitrack, without$applitrack)       # the district's own board is untouched
  log <- utils::read.csv("scrape_log.csv")
  expect_true(board %in% log$source)
  # A subset registry without the board's district: the board isn't read.
  sub <- suppressMessages(scrape_k12(cfg, registry[registry$District != "Alder Creek School District", ],
                                     envir = asNamespace("edjobs"), extra_boards = extra))
  expect_false(any(sub$spring$District == "Alder Creek School District"))

  # scrape_registry_platforms() reads it the same way when given the boards.
  set_state_config(cfg)
  srp <- suppressMessages(scrape_registry_platforms(registry, list(spring = "SchoolSpring"), extra_boards = extra,
                                                    envir = asNamespace("edjobs")))
  expect_true(all(srp$spring$Posting_Source[srp$spring$District == "Alder Creek School District"] == board))
})

test_that("drift source names: an extra board's archived rows take its name; others keep their district", {
  extra <- data.frame(Board = "W (TT)", District = "W", stringsAsFactors = FALSE)
  df <- data.frame(District = c("W", "W", "X"), Posting_Source = c("ERPLinq (direct district board)", "W (TT)", "W (TT)"))
  expect_equal(k12_source_names_with_extra_boards(df, extra), c("W", "W (TT)", "X"))
  expect_equal(k12_source_names_with_extra_boards(df, NULL), c("W", "W", "X"))
})

test_that("k12_extra_boards_source() resolves a board's scraper call by its Board name", {
  env <- toy_state_env(); withr::defer(set_state_config(NULL))
  dir <- withr::local_tempdir()
  path <- write_extra(dir, data.frame(Board = "Alder Creek School District (SchoolSpring)", District = "Alder Creek School District",
                                      Platform = "SchoolSpring", Platform_Key = "birchvalley.schoolspring.com",
                                      Job_Link = "https://birchvalley.schoolspring.com/"))
  src <- k12_extra_boards_source(default_scraper_specs(), path, function() read_k12_registry(env$toy_registry_csv))
  call <- resolve_scraper_call("Alder Creek School District (SchoolSpring)", list(src))
  direct <- resolve_scraper_call("Birch Valley Public Schools")
  expect_equal(call$fn, direct$fn)
  expect_equal(call$args, direct$args)
})
