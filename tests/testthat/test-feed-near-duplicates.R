# Titles and dates are WY archive rows (Archivek12_Data/combined_<run>.csv; WSBA rows vs the district's own board or
# site), measured in the workspace's claude-notes/2026-12-04_wy-near-duplicates/.
near <- function(feed, board, ...) {
  feed_near_duplicate_pairs(feed$d, feed$t, feed$p, board$d, board$t, board$p, ...)
}
rows <- function(d, t, p) data.frame(d = d, t = t, p = p, stringsAsFactors = FALSE)

test_that("same job worded differently pairs (12-02 run: Park #16, Big Horn #3)", {
  feed <- rows(c("Park County School District 16", "Big Horn School District 3"),
               c("K-12 School Guidance Counselor", "Industrial Arts Teacher"), c("2026-05-07", "2026-10-20"))
  board <- rows(c("Big Horn School District 3", "Park County School District 16"),
                c("Industrial Arts Education Teacher", "School Guidance Counselor"), c("2026-10-19", "2026-05-07"))
  expect_equal(near(feed, board), data.frame(feed = 1:2, board = 2:1))
})

test_that("word order alone pairs (Converse #2, 08-11 run)", {
  p <- near(rows("Converse County School District 2", "Assistant High School Football Coach", "2026-04-13"),
            rows("Converse County School District 2", "High School Assistant Football Coach", "2026-04-13"))
  expect_equal(nrow(p), 1L)
})

test_that("posted dates more than max_days apart don't pair (Laramie #1 DLI vs 4th grade)", {
  feed <- rows("Laramie County School District 1", "4th Grade Spanish Dual Language Immersion Teacher", "2026-10-22")
  board <- rows("Laramie County School District 1", "4th Grade Teacher", "2026-10-15")
  expect_equal(nrow(near(feed, board)), 0L)
  expect_equal(nrow(near(feed, board, max_days = 7)), 1L)
})

test_that("a role word among the extra words never pairs (rejected 11-08: SLP vs SLP Assistant; dates set equal)", {
  p <- near(rows("Sublette County School District 1", "Speech-Language Pathologist", "2026-05-01"),
            rows("Sublette County School District 1", "Speech-Language Pathologist Assistant", "2026-05-01"))
  expect_equal(nrow(p), 0L)
})

test_that("not one-to-one: nothing pairs (Sweetwater #1 resource teachers; the board date set to WSBA's 04-23)", {
  feed <- rows(rep("Sweetwater County School District 1", 2),
               c("Elementary Special Education Resource Teacher", "Junior High School Special Education Resource Teacher"),
               c("2026-04-23", "2026-04-23"))
  board <- rows("Sweetwater County School District 1", "Special Education - Resource Teacher", "2026-04-23")
  expect_equal(nrow(near(feed, board)), 0L)
})

test_that("the dates pick the partner when titles alone can't (Park #6 ASD teachers, two board postings)", {
  feed <- rows(rep("Park County School District 6", 2),
               c("Elementary ASD Special Education Teacher", "Middle School ASD Special Education Teacher"),
               c("2026-05-27", "2026-03-27"))
  board <- rows(rep("Park County School District 6", 2), rep("ASD Special Education Teacher", 2),
                c("2026-03-27", "2026-05-27"))
  expect_equal(near(feed, board), data.frame(feed = 1:2, board = 2:1))
})

test_that("other district, one-word title, missing date: no pair (Platte #1 board date set to WSBA's)", {
  expect_equal(nrow(near(rows("Park County School District 1", "School Guidance Counselor", "2026-05-07"),
                         rows("Park County School District 16", "School Guidance Counselor", "2026-05-07"))), 0L)
  expect_equal(nrow(near(rows("Platte County School District 1", "Student Transport Driver", "2026-11-10"),
                         rows("Platte County School District 1", "Driver", "2026-11-10"))), 0L)
  expect_equal(nrow(near(rows("Park County School District 16", "K-12 School Guidance Counselor", NA),
                         rows("Park County School District 16", "School Guidance Counselor", "2026-05-07"))), 0L)
  expect_equal(nrow(near(rows(character(0), character(0), character(0)),
                         rows("Park County School District 16", "School Guidance Counselor", "2026-05-07"))), 0L)
})

test_that("a title_key spelling out abbreviations pairs HS with High School", {
  key <- function(x) trimws(gsub("\\bhs\\b", "high school", gsub("[^a-z0-9]+", " ", tolower(x))))
  feed <- rows("Sublette County School District 9", "Head High School Girls Basketball Coach", "2026-04-14")
  board <- rows("Sublette County School District 9", "Head HS Girls Basketball Coach", "2026-04-14")
  expect_equal(nrow(near(feed, board)), 0L)
  expect_equal(nrow(near(feed, board, title_key = key)), 1L)
})

test_that("word order that moves the role never pairs (the WY ledger's worry: Assistant Teacher vs Teacher Assistant)", {
  # Constructed from the ledger's example: same district and date.
  p <- near(rows("Fremont County School District 2", "Assistant Teacher", "2026-08-03"),
            rows("Fremont County School District 2", "Teacher Assistant", "2026-08-03"))
  expect_equal(nrow(p), 0L)
})

test_that("a date that isn't ISO never pairs and never stops the run (live WY frames before standardize_date(), 12-04)", {
  p <- near(rows(rep("Park County School District 16", 2), c("K-12 School Guidance Counselor", "Bus Driver (Part-time)"),
                 c("05/07/2026", "Open until filled")),
            rows(rep("Park County School District 16", 2), c("School Guidance Counselor", "Bus Driver"),
                 c("2026-05-07", "2026-05-07")))
  expect_equal(nrow(p), 0L)
  expect_equal(nrow(near(rows("Park County School District 16", "K-12 School Guidance Counselor", as.Date("2026-05-07")),
                         rows("Park County School District 16", "School Guidance Counselor", "2026-05-07"))), 1L)
})

# feed_same_link_pairs(): rows from the WY 2026-12-02 archive (workspace claude-notes/2026-12-04_weston-same-link/).
same <- function(feed, board, ...) {
  feed_same_link_pairs(feed$d, feed$t, feed$u, board$d, board$t, board$u, ...)
}
lrows <- function(d, t, u) data.frame(d = d, t = t, u = u, stringsAsFactors = FALSE)
weston <- "Weston County School District 1"
soccer <- "https://4.files.edl.io/8bd6/02/23/26/173725-39dfc4e5-6158-4a74-bd68-7d45ace411bc.pdf"
ms_key <- function(x) trimws(gsub("\\bms\\b", "middle school", gsub("[^a-z0-9]+", " ", tolower(x))))

test_that("one link, one posting each side, same job: pairs with no posted date (Weston #1 soccer)", {
  feed <- lrows(weston, "Head Middle School Girls Soccer Coach", soccer)
  board <- lrows(rep(weston, 2), c("MS HEAD BOYS SOCCER COACH", "MS Head Girls Soccer Coach"),
                 c("https://4.files.edl.io/347c/04/30/26/160632-7cff68fd-e07a-4705-9ea9-47fc033cb1fc.docx", soccer))
  expect_equal(same(feed, board, title_key = ms_key), data.frame(feed = 1L, board = 2L))
  # Without "MS" spelled out the words differ: no pair.
  expect_equal(nrow(same(feed, board)), 0L)
})

test_that("a page several postings share pairs nothing (Niobrara #1, Uinta #4)", {
  lusk <- "https://www.growingluskleaders.org/page/human-resources"
  board <- lrows(rep("Niobrara County School District 1", 4),
                 c("Music/Band Teacher", "SPED Paraprofessional", "Kitchen Support Staff Substitute Helper", "CUSTODIAL SUBSTITUTE"),
                 lusk)
  # "Band Teacher" pairs by words with "Music/Band Teacher" alone, but the link is on four postings.
  expect_equal(nrow(same(lrows("Niobrara County School District 1", "Band Teacher", lusk), board)), 0L)
  expect_equal(nrow(same(lrows("Niobrara County School District 1", "Band Teacher", lusk), board[1, ])), 1L)
  u4 <- "https://www.uinta4.com/departments/business_office/job_opportunities/current_openings"
  expect_equal(nrow(same(lrows("Uinta County School District 4", "K-12 Special Education Teacher", u4),
                         lrows(rep("Uinta County School District 4", 2), c("School Bus Route Driver", "Bus Assistant"), u4))), 0L)
})

test_that("two feed rows on one link, another district, an ignored or missing link, different words: no pair", {
  board <- lrows(weston, "MS Head Girls Soccer Coach", soccer)
  expect_equal(nrow(same(lrows(rep(weston, 2), rep("Head Middle School Girls Soccer Coach", 2), soccer), board,
                         title_key = ms_key)), 0L)
  expect_equal(nrow(same(lrows("Weston County School District 7", "Head Middle School Girls Soccer Coach", soccer), board,
                         title_key = ms_key)), 0L)
  expect_equal(nrow(same(lrows(weston, "Head Middle School Girls Soccer Coach", soccer), board, title_key = ms_key,
                         ignore_links = soccer)), 0L)
  expect_equal(nrow(same(lrows(weston, "Head Middle School Girls Soccer Coach", NA), lrows(weston, "MS Head Girls Soccer Coach", NA),
                         title_key = ms_key)), 0L)
  expect_equal(nrow(same(lrows(weston, "Head Middle School Boys Soccer Coach", soccer), board, title_key = ms_key)), 0L)
  expect_equal(nrow(same(lrows(weston, "Assistant Middle School Girls Soccer Coach", soccer), board, title_key = ms_key)), 0L)
  expect_equal(nrow(same(lrows(character(0), character(0), character(0)), board)), 0L)
})

# feed_shared_page_pairs(): rows from the WY 2026-12-04 archive (workspace claude-notes/2026-12-04_niobrara-shared-page/).
page <- function(feed, board, ...) {
  feed_shared_page_pairs(feed$d, feed$t, feed$u, board$d, board$t, board$u, ...)
}
lusk <- "https://www.growingluskleaders.org/page/human-resources"
niobrara <- "Niobrara County School District 1"
lusk_board <- lrows(rep(niobrara, 5),
                    c("Music/Band Teacher", "SPED Paraprofessional", "Kitchen Support Staff Substitute Helper",
                      "BUS DRIVER SUBSTITUTES", "CUSTODIAL SUBSTITUTE"), lusk)

test_that("one posting on a shared page passes once grade words are set aside: pairs (Niobrara #1 band)", {
  expect_equal(page(lrows(niobrara, "K-12 Band Teacher", lusk), lusk_board), data.frame(feed = 1L, board = 1L))
  # The same-link rule leaves it: the page lists five postings.
  expect_equal(nrow(same(lrows(niobrara, "K-12 Band Teacher", lusk), lusk_board)), 0L)
})

test_that("grade words are set aside only when the other title has none", {
  b <- lusk_board; b$t[1] <- "5-12 Band Teacher"
  expect_equal(nrow(page(lrows(niobrara, "K-12 Band Teacher", lusk), b)), 0L)
  b$t[1] <- "K-12 Music/Band Teacher"
  expect_equal(nrow(page(lrows(niobrara, "K-12 Band Teacher", lusk), b)), 1L)
  b$t[1] <- "4th Grade Teacher"
  expect_equal(nrow(page(lrows(niobrara, "Teacher", lusk), b)), 0L)   # one word left: too short
})

test_that("a page with none, or two, passing postings, a one-posting link, another district, an ignored link: no pair", {
  u4 <- "https://www.uinta4.com/departments/business_office/job_opportunities/current_openings"
  expect_equal(nrow(page(lrows("Uinta County School District 4", "K-12 Special Education Teacher", u4),
                         lrows(rep("Uinta County School District 4", 2), c("School Bus Route Driver", "Bus Assistant"), u4))), 0L)
  b <- lusk_board; b$t[2] <- "Band Teacher"
  expect_equal(nrow(page(lrows(niobrara, "K-12 Band Teacher", lusk), b)), 0L)
  expect_equal(nrow(page(lrows(niobrara, "K-12 Band Teacher", lusk), lusk_board[1, ])), 0L)   # same-link's case
  expect_equal(nrow(page(lrows("Niobrara County School District 2", "K-12 Band Teacher", lusk), lusk_board)), 0L)
  expect_equal(nrow(page(lrows(niobrara, "K-12 Band Teacher", lusk), lusk_board, ignore_links = lusk)), 0L)
  expect_equal(nrow(page(lrows(niobrara, "K-12 Band Teacher", NA), lusk_board)), 0L)
  expect_equal(nrow(page(lrows(character(0), character(0), character(0)), lusk_board)), 0L)
})

test_that("two feed rows picking the same posting pair neither (one-to-one)", {
  expect_equal(nrow(page(lrows(rep(niobrara, 2), c("K-12 Band Teacher", "Band Teacher"), lusk), lusk_board)), 0L)
})
