# ERPLinq applicant portals (Utah), captured 2026-12-01: Carbon's feed and its 4 detail pages; Provo's feed (30 jobs,
# with a bare "&" in a description) and 3 of its detail pages.
erp_fx <- function(name, enc = "UTF-8") paste(readLines(test_path("fixtures", name), warn = FALSE, encoding = enc),
                                              collapse = "\n")

test_that("the portal's base address comes from any of its URLs", {
  expect_equal(erplinq_base_url("https://ap1.erplinq.com/carbonschools/search.php"), "https://ap1.erplinq.com/carbonschools")
  expect_equal(erplinq_base_url("http://ap.erplinq.com/provo/"), "https://ap.erplinq.com/provo")
})

test_that("parse_erplinq_rss() reads Carbon's 4 jobs and Provo's 30 (bare & escaped)", {
  carbon <- parse_erplinq_rss(erp_fx("erplinq_rss_carbonschools_2026-12-01.xml"), "https://ap1.erplinq.com/carbonschools")
  expect_equal(nrow(carbon), 4)
  expect_equal(carbon$Title[2], "HELPER MS AIDE")
  expect_equal(carbon$Location[2], "Helper Middle School")
  expect_equal(carbon$Posting_ID[2], "erplinq:carbonschools:343")
  expect_true(all(startsWith(carbon$Link, "https://ap1.erplinq.com/carbonschools/job-detail-view.php?jid=")))
  expect_equal(carbon$Category[1], "SUBSTITUTE TEACHER")
  provo <- parse_erplinq_rss(erp_fx("erplinq_rss_provo_2026-12-01.xml"), "https://ap.erplinq.com/provo")
  expect_equal(nrow(provo), 30)
  expect_equal(anyDuplicated(provo$Posting_ID), 0)
  expect_false(any(is.na(provo$Location)))
  expect_true(any(grepl("&", provo$Category)))
})

test_that("detail pages give dates and pay; a bare amount in Salary is read as pay, a unit only when named", {
  d <- function(t, j) parse_erplinq_detail(erp_fx(sprintf("erplinq_detail_%s_%s_2026-12-01.html", t, j), "latin1"))
  c343 <- d("carbonschools", 343)
  expect_equal(c343$Published, "2026-11-02")
  expect_true(is.na(c343$Closing))
  expect_equal(c343$Salary, "17.59/hr.")
  c348 <- d("carbonschools", 348)
  expect_equal(c348$Closing, "2026-12-01")
  carbon <- parse_erplinq_rss(erp_fx("erplinq_rss_carbonschools_2026-12-01.xml"), "https://ap1.erplinq.com/carbonschools")
  jid <- sub(".*:", "", carbon$Posting_ID)
  out <- add_erplinq_details(carbon, lapply(jid, function(j) d("carbonschools", j)))
  expect_false(any(is.na(out$Posted_Date)))
  expect_equal(out$Pay_Min[out$Posting_ID == "erplinq:carbonschools:343"], 17.59)
  expect_equal(out$Pay_Unit[out$Posting_ID == "erplinq:carbonschools:343"], "hour")
  expect_equal(out$Pay_Min[out$Posting_ID == "erplinq:carbonschools:345"], 23.78)
  expect_equal(out$Pay_Unit[out$Posting_ID == "erplinq:carbonschools:345"], "hour")   # "23.78": bare pay field (0.153.0)
  p <- add_erplinq_details(data.frame(Title = c("a", "b", "c"), stringsAsFactors = FALSE),
                           list(d("provo", 8882), d("provo", 8873), d("provo", 8875)))
  expect_equal(p$Pay_Min, c(18.96, 17.01, NA))
  expect_equal(p$Pay_Unit, c("hour", "hour", NA))    # 17.01: bare pay field (0.153.0); "TBA": no pay
  expect_equal(parse_erplinq_detail("")$Published, NA_character_)
})

test_that("the ERPLinq spec reads the portal from Job_Link; k12_raw_rows() keeps dates and pay", {
  spec <- default_scraper_specs()$ERPLinq
  expect_equal(spec$fn, "fetch_erplinq_postings")
  expect_equal(k12_posting_source_label("ERPLinq"), "ERPLinq (direct district board)")
  carbon <- parse_erplinq_rss(erp_fx("erplinq_rss_carbonschools_2026-12-01.xml"), "https://ap1.erplinq.com/carbonschools")
  jid <- sub(".*:", "", carbon$Posting_ID)
  out <- add_erplinq_details(carbon, lapply(jid, function(j)
    parse_erplinq_detail(erp_fx(sprintf("erplinq_detail_carbonschools_%s_2026-12-01.html", j), "latin1"))))
  row <- data.frame(District = "Carbon School District", City = "Price", Platform = "ERPLinq", Platform_Key = "",
                    Job_Link = "https://ap1.erplinq.com/carbonschools/search.php", stringsAsFactors = FALSE)
  raw <- k12_raw_rows(out, row)
  expect_equal(nrow(raw), 4)
  expect_equal(raw$Close_Date, out$Close_Date)
  expect_equal(raw$Pay_Min, out$Pay_Min)
  expect_equal(raw$date_posted, out$Posted_Date)
})
