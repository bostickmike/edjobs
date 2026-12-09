# CSS boards (R/css_board.R). Real pages captured 2026-08-07: a college's Elementor loop (8 items, the first a
# template with no title), a Webflow list (1 item), a Drupal body table of PDF links (relative hrefs).

read_fixture <- function(name) paste(readLines(test_path("fixtures", name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
rule_of <- function(...) css_board_rule(css_board_rules(data.frame(Source = "Test board", ..., stringsAsFactors = FALSE)),
                                        "Test board")

test_that("items: title, its own link and an in-item location; a template item with no title is skipped", {
  rule <- rule_of(Item_CSS = "div.e-loop-item", Title_CSS = ".elementor-heading-title a", Link_CSS = "@title",
                  Location_CSS = ".elementor-post-info__terms-list-item")
  result <- parse_css_board(read_fixture("css_board_rocky_2026-08-07.html"), "https://rocky.edu/employment",
                            "Billings", rule)
  expect_equal(result$Title, c("Admissions Counselor", "Director of Flight Operations",
                               "Adjunct Faculty Position in Theater", "Head Bears Cheer Coach",
                               "Airframe & Powerplant Certified Mechanic with (I/ A) Inspection Authorization",
                               "Adjunct Instructor-Accounting", "Chief Flight Instructor"))
  expect_equal(result$Location, c("Admissions", "Aviation", "Academics", "Athletics", "Aviation", "Faculty", "Aviation"))
  expect_equal(result$Link[c(1, 7)], c("https://rocky.edu/employment/opportunities/admissions-counselor/",
                                       "https://rocky.edu/employment/opportunities/chief-flight-instructor/"))
  expect_true(all(is.na(result$Posted_Date)))
  expect_equal(names(result), c("Title", "Location", "Posted_Date", "Link"))
})

test_that("items: a link selector inside the item and a positional location field", {
  rule <- rule_of(Item_CSS = ".tile.w-dyn-item", Title_CSS = "h2.heading-h4", Link_CSS = "a.btn-secondary",
                  Location_CSS = ".row.can-grow > h3:nth-of-type(2)")
  result <- parse_css_board(read_fixture("css_board_fpcc_2026-08-07.html"), "https://www.fpcc.edu/about-fpcc/employment/",
                            "Main campus", rule)
  expect_equal(result$Title, "Agriculture Assistant")
  expect_equal(result$Location, "Poplar")
  expect_equal(result$Link, paste0("https://cdn.prod.website-files.com/68de85d9627927ed05698b64/",
                                   "69160b4cf0be390b6b317f44_Ag-Assistant-Job-Description.pdf"))
})

test_that("an item missing its location or link falls back to the registry place and the page", {
  html <- paste0('<div class="job"><h2>Cook</h2><span class="loc">Annex</span><a class="go" href="/cook.pdf">x</a></div>',
                 '<div class="job"><h2>Driver</h2></div>')
  rule <- rule_of(Item_CSS = "div.job", Title_CSS = "h2", Link_CSS = "a.go", Location_CSS = ".loc")
  result <- parse_css_board(html, "https://example.org/jobs/", "Main campus", rule)
  expect_equal(result$Title, c("Cook", "Driver"))
  expect_equal(result$Location, c("Annex", "Main campus"))
  expect_equal(result$Link, c("https://example.org/cook.pdf", "https://example.org/jobs/"))
})

test_that("no items: every title node is a row; @title links are made absolute against the page", {
  rule <- rule_of(Title_CSS = ".field--name-body table a[href$='.pdf']", Link_CSS = "@title")
  result <- parse_css_board(read_fixture("css_board_lbhc_2026-08-07.html"), "http://lbhc.edu/Job_opportunities",
                            "Crow Agency", rule)
  expect_equal(result$Title, c("Chief Finance Officer", "Math Instructor", "Ag Instructor", "Web IT specialist"))
  expect_equal(result$Location, rep("Crow Agency", 4))
  expect_equal(result$Link, paste0("http://lbhc.edu/sites/default/files/lbhc/humanresources/",
                                   c("2026_CFO_LBHC_final.pdf", "2026_Math_Instructor_Final.pdf", "Ag_Instructor.pdf",
                                     "Web_IT_Specialist.pdf")))
})

test_that("blank link: every row links to the page; titles are trimmed, blanks dropped, repeats kept", {
  html <- "<ul><li class='t'>  Para  </li><li class='t'> </li><li class='t'>Para</li></ul>"
  result <- parse_css_board(html, "https://example.org/jobs", "Town", rule_of(Title_CSS = "li.t"))
  expect_equal(result$Title, c("Para", "Para"))
  expect_equal(result$Link, rep("https://example.org/jobs", 2))
})

test_that("exclude, include and length rules filter titles, case-insensitively", {
  html <- paste0("<p class='t'>Teacher</p><p class='t'>Application form</p><p class='t'>Custodian</p>",
                 "<p class='t'>", strrep("A teacher who likes long sentences ", 4), "</p>")
  rule <- rule_of(Title_CSS = "p.t", Exclude_Regex = "application", Include_Regex = "teacher|custodian",
                  Max_Title_Chars = "60")
  expect_equal(parse_css_board(html, "https://example.org", "Town", rule)$Title, c("Teacher", "Custodian"))
})

test_that("an empty board gives zero rows with the columns; a missing board marker is an error", {
  rule <- rule_of(Title_CSS = "li.job", Board_CSS = "#openings")
  empty <- parse_css_board("<div id='openings'><p>No openings at this time</p></div>", "https://example.org", "Town", rule)
  expect_equal(nrow(empty), 0)
  expect_equal(names(empty), c("Title", "Location", "Posted_Date", "Link"))
  expect_error(parse_css_board("<div id='news'></div>", "https://example.org", "Town", rule), "board's marker")
})

test_that("css_board_rules() checks the file", {
  df <- function(...) data.frame(Source = "A", Title_CSS = "h2", ..., stringsAsFactors = FALSE)
  expect_equal(names(css_board_rules(df())), CSS_BOARD_RULE_COLUMNS)
  expect_error(css_board_rules(rbind(df(), df())), "listed twice")
  expect_error(css_board_rules(df(Location_CSS = ".loc")), "set Item_CSS")
  expect_error(css_board_rules(df(Link_CSS = "a")), "set Item_CSS")
  expect_silent(css_board_rules(df(Link_CSS = "@title")))
  expect_error(css_board_rules(df(Max_Tries = "six")), "whole number")
  expect_error(css_board_rules(df(Exclude_Regex = "(")), "not a valid regular expression")
  expect_error(css_board_rules(df(Selector = "x")), "unknown column")
  expect_error(css_board_rule(css_board_rules(df()), "B"), "no rule for 'B'")
})

test_that("fetch_css_board_postings() reads the page with as many tries as the rule says", {
  rule <- rule_of(Title_CSS = "li.t", Max_Tries = "6")
  tries <- NULL
  local_mocked_bindings(perform_with_retry = function(req, max_tries = 3, ...) {
    tries <<- max_tries
    httr2::response(200, headers = list("Content-Type" = "text/html"), body = charToRaw("<li class='t'>Cook</li>"))
  })
  expect_equal(fetch_css_board_postings("https://example.org/jobs", "Town", rule)$Title, "Cook")
  expect_equal(tries, 6L)
  fetch_css_board_postings("https://example.org/jobs", "Town", rule_of(Title_CSS = "li.t"))
  expect_equal(tries, 3L)
})

test_that("css_board_spec() resolves a registry row to the fetch call with its rule", {
  rules <- css_board_rules(data.frame(Source = "Test College", Title_CSS = "h2", stringsAsFactors = FALSE))
  sources <- list(scraper_registry(
    data.frame(Institution = "Test College", Platform = "CSSBoard", Feed_URL = "https://example.edu/jobs",
               Town = "Hometown", stringsAsFactors = FALSE),
    "Institution", "registry",
    specs = list(CSSBoard = css_board_spec(function() rules, "Feed_URL", "Town", "Institution"))))
  call <- resolve_scraper_call("Test College", sources)
  expect_equal(call$fn, "fetch_css_board_postings")
  expect_equal(call$args[[1]], "https://example.edu/jobs")
  expect_equal(call$args[[2]], "Hometown")
  expect_equal(call$args[[3]]$Title_CSS, "h2")
})

test_that("an href with spaces keeps the page's own text, made absolute (the same page, 2026-11-24)", {
  rule <- rule_of(Title_CSS = ".field--name-body table a[href$='.pdf']", Link_CSS = "@title")
  result <- parse_css_board(read_fixture("css_board_lbhc_2026-11-24.html"), "http://lbhc.edu/Job_opportunities",
                            "Crow Agency", rule)
  expect_equal(result$Title, c("Dean of Student Services", "Human Resources Director", "Computer Science Instructor",
                               "Ag Instructor"))
  expect_equal(result$Link, paste0("http://lbhc.edu/sites/default/files/lbhc/humanresources/", c(
    "Dean of Student Services App Packet.pdf", "Human Resources App Packet.pdf",
    "Computer_Science_Instructor_Position.pdf", "Ag_Instructor.pdf")))
  expect_false(anyNA(result$Link))
})

test_that("css_board_absolute(): relative, rooted, absolute, query-only and unjoinable hrefs", {
  expect_equal(css_board_absolute(c("a b.pdf", "/x y/z.pdf", "https://h.org/p q", "?q=1", "http://[bad"),
                                  "http://site.org/dir/page"),
               c("http://site.org/dir/a b.pdf", "http://site.org/x y/z.pdf", "https://h.org/p q",
                 "http://site.org/dir/page?q=1", "http://[bad"))
})

test_that("Strip_Regex is removed from the titles kept, and an item can be the link", {
  html <- paste0('<a href="/jobs/1"><span class="t">Hiring Bus Drivers</span></a><a href="/jobs/2"><span class="t">Lunch menu</span></a>',
                 '<a href="/"><b>Home</b></a><a href="/jobs/3"><span class="t">Hiring </span></a>')
  rule <- rule_of(Item_CSS = "a", Title_CSS = ".t", Link_CSS = "@item", Include_Regex = "^hiring", Strip_Regex = "^hiring\\s*")
  result <- parse_css_board(html, "https://x.org/", "X", rule)
  expect_equal(result$Title, "Bus Drivers")
  expect_equal(result$Link, "https://x.org/jobs/1")
  expect_error(css_board_rules(data.frame(Source = "A", Title_CSS = "h2", Strip_Regex = "(")), "Strip_Regex for A")
  expect_error(css_board_rules(data.frame(Source = "A", Title_CSS = "h2", Link_CSS = "@item")), "set Item_CSS for A")
})

test_that("a strip pattern's own spaces count", {
  rule <- rule_of(Title_CSS = "h2", Strip_Regex = " - .*$")
  expect_equal(parse_css_board("<h2>Cook - 6 hours</h2><h2>- Driver</h2>", "u", "X", rule)$Title, c("Cook", "- Driver"))
})

# Posted pay from a posting's own page (Pay_Page_CSS, 0.101.0). Pages captured 2026-11-26, the posting body kept and a
# footer with other dollar figures added: Charlo's card cuts the pay off ("$17.40 an ..."), Rocky's cards give none.
test_that("pay is read from the posting's own body, never the page's footer", {
  charlo <- css_board_page_pay(read_fixture("css_board_page_charlo_2026-11-26.html"), "article.articles")
  expect_equal(c(charlo$Pay_Min, charlo$Pay_Max), c(20.40, 20.40))
  expect_equal(charlo$Pay_Unit, "hour")
  rocky <- css_board_page_pay(read_fixture("css_board_page_rocky_2026-11-26.html"), "div.page-main-content")
  expect_equal(c(rocky$Pay_Min, rocky$Pay_Max), c(35000, 43800))
  expect_equal(rocky$Pay_Unit, "year")
  footer_only <- css_board_page_pay(read_fixture("css_board_page_rocky_2026-11-26.html"), "footer")
  expect_equal(footer_only$Pay_Min, 30)                 # the selector is what keeps the footer out
  none <- css_board_page_pay("<html><body><p>Apply today.</p></body></html>", "article")
  expect_true(is.na(none$Pay_Min))
})

test_that("only a posting's own web page is fetched for pay: not the board, not a file", {
  board <- "https://example.org/jobs/"
  links <- c("https://example.org/jobs/cook/", "https://example.org/jobs", "https://example.org/jobs/#top",
             "https://example.org/files/Cook.PDF", "https://example.org/a.docx?dl=1", "https://example.org/flyer.png", NA)
  expect_equal(edjobs:::css_board_own_page(links, board), c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE))
})

test_that("Pay_Page_CSS is a rules column, blank by default", {
  rules <- css_board_rules(data.frame(Source = "A", Title_CSS = "h2", stringsAsFactors = FALSE))
  expect_true("Pay_Page_CSS" %in% names(rules))
  expect_identical(rules$Pay_Page_CSS, "")
})

test_that("More_Pages: each page is read with the same rule and its own place; a blank place is the registry's", {
  rule <- rule_of(Title_CSS = "li.t",
                  More_Pages = "https://example.org/stgeorge | St. George; https://example.org/other |")
  seen <- character(0)
  local_mocked_bindings(perform_with_retry = function(req, max_tries = 3, ...) {
    seen <<- c(seen, req$url)
    body <- switch(sub(".*/", "", req$url), jobs = "<li class='t'>Cook</li>",
                   stgeorge = "<li class='t'>Aide</li><li class='t'>Teacher</li>", other = "<li class='t'>Nurse</li>")
    httr2::response(200, headers = list("Content-Type" = "text/html"), body = charToRaw(body))
  })
  local_mocked_bindings(Sys.sleep = function(...) NULL, .package = "base")
  out <- fetch_css_board_postings("https://example.org/jobs", "Provo", rule)
  expect_equal(seen, c("https://example.org/jobs", "https://example.org/stgeorge", "https://example.org/other"))
  expect_equal(out$Title, c("Cook", "Aide", "Teacher", "Nurse"))
  expect_equal(out$Location, c("Provo", "St. George", "St. George", "Provo"))
  expect_equal(out$Link, c("https://example.org/jobs", "https://example.org/stgeorge", "https://example.org/stgeorge",
                           "https://example.org/other"))
})

test_that("More_Pages: a page that fails fails the source, never half of it", {
  rule <- rule_of(Title_CSS = "li.t", More_Pages = "https://example.org/stgeorge | St. George")
  local_mocked_bindings(perform_with_retry = function(req, max_tries = 3, ...) {
    if (grepl("stgeorge", req$url)) stop("HTTP 500")
    httr2::response(200, headers = list("Content-Type" = "text/html"), body = charToRaw("<li class='t'>Cook</li>"))
  })
  local_mocked_bindings(Sys.sleep = function(...) NULL, .package = "base")
  expect_error(fetch_css_board_postings("https://example.org/jobs", "Provo", rule), "HTTP 500")
})

test_that("More_Pages is checked: url | place entries, blank by default", {
  df <- function(...) data.frame(Source = "A", Title_CSS = "h2", ..., stringsAsFactors = FALSE)
  expect_identical(css_board_rules(df())$More_Pages, "")
  expect_silent(css_board_rules(df(More_Pages = "https://a.org/x | Town; https://a.org/y")))
  expect_error(css_board_rules(df(More_Pages = "a.org/x | Town")), "More_Pages for A")
  expect_error(css_board_rules(df(More_Pages = " ; ")), "More_Pages for A")
  expect_error(css_board_rules(df(More_Pages = "| Town")), "More_Pages for A")
})

test_that("css_board_rules() and text_board_rules() read the state's file by default, from the repo root or below", {
  root <- withr::local_tempdir()
  utils::write.csv(data.frame(Source = "Board A", Title_CSS = "h3"), file.path(root, "css_board_rules.csv"), row.names = FALSE)
  utils::write.csv(data.frame(Source = "Board B", Title_Regex = "^Job: (.+)$"), file.path(root, "text_board_rules.csv"),
                   row.names = FALSE)
  sub <- file.path(root, "tests", "testthat"); dir.create(sub, recursive = TRUE)
  for (wd in c(root, sub)) {
    withr::with_dir(wd, {
      expect_equal(css_board_rules()$Source, "Board A")
      expect_equal(text_board_rules()$Source, "Board B")
    })
  }
  withr::with_dir(withr::local_tempdir(), expect_error(css_board_rules(), "no file at css_board_rules.csv"))
  # A spec can take the reader itself.
  spec <- withr::with_dir(root, css_board_spec(css_board_rules, "Job_Link", "City", "District"))
  expect_s3_class(spec, class(css_board_spec(function() NULL, "Job_Link", "City", "District")))
})
