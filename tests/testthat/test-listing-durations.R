# Listing Duration tabs on the posting spells (0.163.0). Fixtures: Montana's committed posting_spells_he.csv and
# posting_durations_he.csv from its 2026-12-03 update (commit ea6eeeb), real pipeline output.

spells_fx <- function() utils::read.csv(test_path("fixtures", "posting_spells_mt_he_2026-12-03.csv"), stringsAsFactors = FALSE)
durations_fx <- function() utils::read.csv(test_path("fixtures", "posting_durations_mt_he_2026-12-03.csv"), stringsAsFactors = FALSE)

test_that("listing_duration_rows() keeps one row per posting with the app's columns", {
  sp <- spells_fx()
  r <- listing_duration_rows(sp, "he")
  expect_identical(names(r), LISTING_DURATION_COLUMNS)
  expect_equal(nrow(r), nrow(sp))
  expect_equal(sum(r$In_Durations), sum(as.logical(sp$In_Durations)))
  expect_equal(sum(r$Standing), sum(as.logical(sp$Evergreen) | as.logical(sp$Pool)))
  # An ended posting has an end date; one still listed or not followed to the end has none.
  expect_true(all(!is.na(r$End_Date[r$Event])))
  expect_true(all(is.na(r$End_Date[!r$Event])))
  expect_false(any(grepl("^censored", r$Listing)))
  expect_equal(sum(r$Listing == "Still listed"), sum(sp$Ending == "still listed"))
})

test_that("the app's medians are the committed posting_durations medians", {
  r <- listing_duration_rows(spells_fx(), "he")
  committed <- durations_fx()
  all_row <- listing_duration_medians(r)
  expect_equal(all_row$Median_Days, committed$Median_Days[committed$Group == "All"])
  expect_equal(all_row$Postings, committed$Postings[committed$Group == "All"])
  by_pos <- merge(listing_duration_medians(r, "Position"), committed, by = "Group")
  expect_gt(nrow(by_pos), 10)
  expect_equal(by_pos$Median_Days.x, by_pos$Median_Days.y)
  expect_equal(by_pos$Endings.x, by_pos$Endings.y)
})

test_that("medians and the curve need 20 endings and handle an empty filter", {
  r <- listing_duration_rows(spells_fx(), "he")
  expect_equal(nrow(listing_duration_medians(r[0, ])), 0)
  few <- r[r$In_Durations & r$Event, ][1:5, ]
  expect_true(is.na(listing_duration_medians(few)$Median_Days))
  expect_equal(nrow(listing_duration_curve(few)), 0)
  cv <- listing_duration_curve(r)
  expect_equal(cv$Still_Listed[1], 1)
  expect_true(all(diff(cv$Still_Listed) <= 0))
  expect_true(all(cv$Days <= 180))
})

test_that("the live Listing Duration panels build with their ids, and the default stays as it was", {
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib"); skip_if_not_installed("shinycssloaders")
  live <- as.character(htmltools::tagList(bslib::page_navbar(k12_spells_panel(durations_live = TRUE),
                                                             he_spells_panel(durations_live = TRUE))))
  for (p in c("k12", "he")) for (x in c("status", "position", "field", "unit", "standing", "median_box", "group_plot",
                                         "curve_plot", "table"))
    expect_match(live, paste0('id="', p, "_dur_", x, '"'), fixed = TRUE)
  off <- as.character(htmltools::tagList(bslib::page_navbar(k12_spells_panel(), he_spells_panel())))
  expect_false(grepl("_dur_", off, fixed = TRUE))
  expect_match(off, 'id="k12_spell_table"', fixed = TRUE)
})

test_that("listing_durations_server() renders medians, charts and the table", {
  skip_if_not_installed("shiny"); skip_if_not_installed("DT"); skip_if_not_installed("plotly")
  r <- listing_duration_rows(spells_fx(), "he")
  srv <- function(input, output, session) listing_durations_server(input, output, session, r, "he", "Institution")
  shiny::testServer(srv, {
    session$setInputs(he_dur_status = "all", he_dur_position = "all", he_dur_field = "all", he_dur_unit = "all",
                      he_dur_standing = FALSE)
    expect_match(output$he_dur_median_box$html, "37.5 days", fixed = TRUE)
    expect_true(nzchar(output$he_dur_group_plot))
    expect_true(nzchar(output$he_dur_curve_plot))
    expect_true(nzchar(output$he_dur_table))
    # The status filter narrows the table, not the median.
    session$setInputs(he_dur_status = "listed")
    expect_match(output$he_dur_median_box$html, "37.5 days", fixed = TRUE)
    # A filter with too few endings says so instead of a median.
    session$setInputs(he_dur_unit = "Miles Community College")
    expect_match(output$he_dur_median_box$html, "Too few endings", fixed = TRUE)
  })
})
