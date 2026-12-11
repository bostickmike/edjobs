# Oracle Taleo reader (0.190.0, Nevada). Every fixture is a real capture of Clark County School District's board from
# 2026-12-11 (claude-notes/2026-12-11_nevada-research/): section 2's search page, section 2's list pages 1 and 9
# (of 9; 210 listed, 202 served) and section 3's page 1.
taleo_fx <- function(name) paste(readLines(test_path("fixtures", name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ccsd_s2 <- "https://ccsd.taleo.net/careersection/2/jobsearch.ftl"

test_that("Taleo: a section page's portal id", {
  expect_equal(parse_taleo_portal_id(taleo_fx("taleo_ccsd_section2_2026-12-11.html")), "10100010147")
  expect_true(is.na(parse_taleo_portal_id("<html>no list here</html>")))
})

test_that("Taleo: list pages with a date column (section 2) and without one (section 3)", {
  d <- parse_taleo_jobs(taleo_fx("taleo_ccsd_s2_page1_2026-12-11.json"), ccsd_s2)
  expect_equal(nrow(d), 25)
  expect_equal(anyDuplicated(d$Posting_ID), 0)
  expect_equal(d$Title[1], "2026-2027 Early Childhood Inclusion - Park, John S. ES")
  expect_equal(d$Location[1], "931 FRANKLIN AVENUE, LAS VEGAS 89104")
  expect_equal(d$Posted_Date[1], "2026-12-10")
  expect_true(all(is.na(d$Close_Date)))
  expect_equal(d$Posting_ID[1], "taleo:ccsd:260005IZ")
  expect_equal(d$Link[1], "https://ccsd.taleo.net/careersection/2/jobdetail.ftl?job=260005IZ&lang=en")

  last <- parse_taleo_jobs(taleo_fx("taleo_ccsd_s2_page9_2026-12-11.json"), ccsd_s2)
  expect_equal(nrow(last), 2)
  expect_equal(last$Posted_Date[1], "2026-10-15")

  s3 <- "https://ccsd.taleo.net/careersection/3/jobsearch.ftl?lang=en"
  e <- parse_taleo_jobs(taleo_fx("taleo_ccsd_s3_page1_2026-12-11.json"), s3)
  expect_equal(nrow(e), 25)
  # Two spaces in the board's title collapse to one; the first location column is "CITY-SITE".
  expect_equal(e$Title[1], "Title I - Specialized Programs Teacher Assistant III - Garehime ES")
  expect_equal(e$Location[1], "LAS VEGAS-GAREHIME, EDITH ES")
  expect_true(all(is.na(e$Posted_Date)))
  expect_equal(e$Link[1], "https://ccsd.taleo.net/careersection/3/jobdetail.ftl?job=260005J6&lang=en")

  expect_equal(nrow(parse_taleo_jobs('{"requisitionList":[],"pagingData":{"totalCount":0,"pageSize":25}}', ccsd_s2)), 0)
  expect_equal(edjobs:::taleo_date(c("Dec 10, 2026")), "2026-12-10")
  expect_true(is.na(edjobs:::taleo_date("10/12/2026")))
})

test_that("fetch_taleo_postings() reads each section's portal id, then pages its list until the total", {
  page_html <- taleo_fx("taleo_ccsd_section2_2026-12-11.html")
  p1 <- taleo_fx("taleo_ccsd_s2_page1_2026-12-11.json")
  p9 <- taleo_fx("taleo_ccsd_s2_page9_2026-12-11.json")
  posts <- list()
  httr2::local_mocked_responses(function(req) {
    if (grepl("jobsearch\\.ftl", req$url)) {
      return(httr2::response(200, headers = list("Content-Type" = "text/html"), body = charToRaw(page_html)))
    }
    body <- req$body$data   # the list req_body_json() was given
    posts[[length(posts) + 1]] <<- list(url = req$url, page = body$pageNo, tz = req$headers$tz)
    httr2::response(200, headers = list("Content-Type" = "application/json"),
                    body = charToRaw(if (body$pageNo == 9) p9 else p1))
  })
  d <- fetch_taleo_postings(ccsd_s2, pause = 0)
  # totalCount 210 at 25 a page: pages 1..9, then stop. Pages 2-8 repeat page 1 here and are dropped as duplicates.
  expect_equal(vapply(posts, `[[`, numeric(1), "page"), 1:9)
  expect_true(all(grepl("portal=10100010147", vapply(posts, `[[`, "", "url"))))
  expect_true(all(vapply(posts, `[[`, "", "tz") == "GMT+00:00"))
  expect_equal(nrow(d), 27)
  expect_equal(anyDuplicated(d$Posting_ID), 0)

  posts <- list()
  d2 <- fetch_taleo_postings(ccsd_s2, sections = "2, 3", pause = 0, max_pages = 1)
  expect_equal(length(posts), 2)   # one page per section with max_pages = 1
  expect_error(fetch_taleo_postings("https://ccsd.taleo.net/jobs"), "careersection")
})

test_that("Taleo: the registry row's call and Posting_Source label", {
  row <- data.frame(District = "Clark County School District", Platform = "Taleo", Platform_Key = "2 3 4 5",
                    Job_Link = ccsd_s2, City = "Las Vegas", stringsAsFactors = FALSE)
  spec <- default_scraper_specs()$Taleo
  args <- lapply(spec$args, function(a) if (is.function(a)) a(row) else row[[a]])
  expect_equal(spec$fn, "fetch_taleo_postings")
  expect_equal(args, list(ccsd_s2, "2 3 4 5"))
  expect_equal(edjobs:::taleo_sections(args[[2]]), c("2", "3", "4", "5"))
  expect_equal(k12_posting_source_label("Taleo"), "Taleo (direct district board)")
  raw <- k12_raw_rows(parse_taleo_jobs(taleo_fx("taleo_ccsd_s2_page1_2026-12-11.json"), ccsd_s2), row)
  expect_equal(raw$posting_id[1], "taleo:ccsd:260005IZ")
  expect_equal(raw$date_posted[1], "2026-12-10")
  expect_equal(raw$Posting_Source[1], "Taleo (direct district board)")
})
