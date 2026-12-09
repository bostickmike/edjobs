# probe_page() on real saved pages (fixtures captured for the platform readers); probe_district() only adds the fetch.
read_fixture <- function(f) paste(readLines(test_path("fixtures", f), warn = FALSE), collapse = "\n")

test_that("probe_page() names the site builder and suggests a scaffold CMS", {
  p <- probe_page(read_fixture("edlio_livingston_employment.html"), 200L, "https://www.livingston.k12.mt.us/apps/pages/jobs")
  expect_true(p$parsed)
  expect_true("Edlio (CMS)" %in% p$platforms)
  expect_equal(p$cms, "edlio")
  expect_equal(p$slug, "livingston")
  expect_equal(p$gate, "")
  expect_true(all(c("text", "href") %in% names(p$links)))
  p <- probe_page(read_fixture("googlesites_cutbank_employment.html"), 200L, "https://sites.google.com/cutbankschools.net/jobs")
  expect_true("Google Sites (CMS)" %in% p$platforms)
})

test_that("probe_page() reports a bot gate and then suggests nothing", {
  p <- probe_page("<html><head><title>x</title></head><body>Fastly Client Challenge</body></html>", 200L, "https://a.org")
  expect_equal(p$gate, "Apptegy Fastly Client Challenge JS bot-gate")
  expect_true(is.na(p$cms))
  expect_equal(probe_page("<html></html>", 403L, "https://a.org")$gate, "HTTP 403 Forbidden")
  expect_equal(probe_page("<html>Cloudflare</html>", 200L, "https://a.org")$gate, "")
  expect_equal(probe_page("<html>Cloudflare</html>", 503L, "https://a.org")$gate, "Cloudflare Challenge")
  report <- format_probe(p, repo_root = withr::local_tempdir())
  expect_true(any(grepl("Bot-gate detected", report)))
  expect_false(any(grepl("Suggested Tool Commands", report)))
})

test_that("probe_page() reads an AppliTrack slug; the report shows only the state repo's own scaffold scripts", {
  p <- probe_page('<html><title>Jobs</title><a href="https://www.applitrack.com/boxelder/onlineapp/">Apply</a></html>',
                  200L, "https://www.boxelder.k12.mt.us/jobs")
  expect_true("AppliTrack (ATS slug: boxelder)" %in% p$platforms)
  root <- withr::local_tempdir()
  expect_false(any(grepl("Suggested Tool Commands", format_probe(p, repo_root = root))))
  dir.create(file.path(root, "scripts")); file.create(file.path(root, "scripts", "scaffold_district.R"))
  r <- format_probe(p, repo_root = root)
  expect_true(any(grepl("scaffold_district.R --district", r)))
  expect_false(any(grepl("capture_fixture.R", r)))
})

test_that("a page with no title still gets the full report", {
  r <- format_probe(probe_page(read_fixture("apptegy_deerlodge_pagedata.html"), 200L, "https://x.org"))
  expect_true("Page Title: NA" %in% r)
  expect_true(any(grepl("Relevant Links", r)))
})
