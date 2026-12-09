# k12_postings_table(): checked identical to the three apps' own code on their committed data when it moved
# (2026-12-09); these pin its options.
cc <- function(...) data.frame(
  District = c(" Big  Sky ", "Alder"), title = c("Math Teacher", "Bus Driver"), position = c("Teacher", "Transportation"),
  location = c("Big Sky", "Alder"), date_posted = c("2026-08-03", NA), url = c("https://a.org/job/1", "https://b.org/jobs"),
  Posting_ID = c("p1", "p2"), Archive_Date = "2026-12-07", Posting_Source = c("OPI Jobs for Teachers (statewide)", "Alder board"),
  Posting_Identity_Method = c("Source job ID", "Source fallback"), Pay_Min = c(50000, NA), Pay_Max = c(60000, NA),
  Pay_Unit = c("year", NA), ..., stringsAsFactors = FALSE)

test_that("the base table: columns, order, link HTML, squished district", {
  t <- k12_postings_table(cc(), first_seen = NULL)
  expect_equal(names(t)[1:8], c("District", "Title", "Position", "Location", "Posted Pay", "Typical pay (BLS est.)",
                                "Posted / listed", "Link"))
  expect_equal(t$District, c("Alder", "Big Sky"))
  expect_equal(t$Link[1], '<a href="https://b.org/jobs" target="_blank">https://b.org/jobs</a>')
  expect_false("Source" %in% names(t))
  expect_equal(t$.Run_Date, rep("2026-12-07", 2))
})

test_that("keep_source: the board and identity columns, the feed note, one row per posting, old feed postings labelled", {
  x <- rbind(cc(Also_On_Feed = c(FALSE, TRUE)), cc(Also_On_Feed = c(FALSE, TRUE))[1, ])
  old <- function(source, posted, run) !is.na(posted) & posted < "2026-09-01"
  t <- k12_postings_table(x, NULL, keep_source = TRUE, feed_name = "OPI", old_feed = old, old_feed_label = " (old)")
  expect_equal(nrow(t), 2)
  expect_equal(t$Source, c("Alder board · also on OPI", "OPI Jobs for Teachers (statewide)"))
  expect_true(endsWith(t$`Posted / listed`[2], " (old)"))
  expect_equal(t$.old_opi, c(FALSE, TRUE))
  expect_true(all(c("Archive_Date", "Identity method") %in% names(t)))
})

test_that("a missing required column is reported; link keys by URL or by Posting_ID", {
  heard <- character(0)
  k12_postings_table(cc()[setdiff(names(cc()), "location")], NULL, on_missing = function(m) heard <<- c(heard, m))
  expect_true(any(grepl("location", heard)))
  by_url <- k12_postings_table(cc(), NULL)$.Link_Key
  by_id <- k12_postings_table(cc(), NULL, link_key = "posting_id")$.Link_Key
  expect_equal(by_url, k12_link_posting_id(c("https://b.org/jobs", "https://a.org/job/1")))
  expect_equal(by_id, posting_presence_key(c("p2", "p1"), c("Source fallback", "Source job ID")))
})
