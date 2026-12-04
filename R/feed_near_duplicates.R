# A statewide feed's row and a district's own posting worded a little differently (2026-12-04, Mike: "yes" to the
# narrow rule). Measured on all 128 WY archives (workspace claude-notes/2026-12-04_wy-near-duplicates/README.md):
# matching words in any order, or one title's words inside the other's, catches different jobs on its own (Laramie
# #1 "4th Grade Spanish Dual Language Immersion Teacher" / "4th Grade Teacher"; three Sweetwater #1 resource
# teachers vs one "Resource Teacher"). Requiring posted dates within 3 days and a one-to-one pair left 19 distinct
# pairs over the whole history, all the same job on reading (2 likely rather than certain). An exact-key subset rule
# was rejected on 2026-11-08 for pairing "Speech-Language Pathologist" with "...Pathologist Assistant": words that
# change the role (FEED_NEAR_ROLE_WORDS) can't be the extra words, and word order can't move the role ("Teacher
# Assistant" / "Assistant Teacher", the ledger's word-order worry).

#' Words that change a role when added to a title
#'
#' A near-duplicate pair ([feed_near_duplicate_pairs()]) can't differ by one of these: "Speech-Language Pathologist"
#' vs "Speech-Language Pathologist Assistant" is two jobs.
#' @export
FEED_NEAR_ROLE_WORDS <- c("assistant", "asst", "aide", "para", "paraprofessional", "paraeducator", "substitute",
                          "sub", "director", "coordinator", "supervisor", "head", "lead", "chief", "intern",
                          "coach", "teacher", "specialist", "manager", "secretary", "clerk", "technician",
                          "interpreter", "monitor", "principal", "superintendent", "dean", "instructor",
                          "slpa", "cota")

FEED_NEAR_STOP_WORDS <- c("the", "and", "of", "for", "a", "an", "to", "at", "in")

#' Pair feed rows with district postings that are the same job worded differently
#'
#' Run after the exact match (district + title + posted date, or a link naming the posting's ID): pass only the feed
#' rows and board rows that match didn't pair. A feed row and a board row pair when they are in the same district,
#' their posted dates are within `max_days`, one title's words are the other's in another order or a subset of them
#' (stop words dropped; the shorter has at least two words), the extra words include no role word
#' ([FEED_NEAR_ROLE_WORDS]), the last role word in each title is the same ("Teacher Assistant" vs "Assistant
#' Teacher" is two jobs; "Assistant High School Football Coach" vs "High School Assistant Football Coach" is one), and
#' the pair is one-to-one: neither row has another candidate.
#' @param feed_district,feed_title,feed_posted The feed rows' district (already in the board rows' spelling), title
#'   and posted date (Date or ISO text; NA never pairs).
#' @param board_district,board_title,board_posted The same for the district postings.
#' @param title_key Function from titles to a normalized key (lowercase words separated by single spaces). The
#'   default keeps letters and digits.
#' @param max_days Most days between the two posted dates.
#' @return Data frame with integer columns `feed` and `board`: row indexes of each pair (zero rows when none).
#' @export
feed_near_duplicate_pairs <- function(feed_district, feed_title, feed_posted,
                                      board_district, board_title, board_posted,
                                      title_key = function(x) trimws(gsub("[^a-z0-9]+", " ", tolower(x))),
                                      max_days = 3) {
  if (!length(feed_title) || !length(board_title)) return(data.frame(feed = integer(0), board = integer(0)))
  # ISO dates only (build_k12() standardizes them first); anything else is NA, never an error.
  as_day <- function(x) as.Date(substr(as.character(x), 1, 10), format = "%Y-%m-%d")
  fw <- feed_near_words(feed_title, title_key); bw <- feed_near_words(board_title, title_key)
  fd <- as_day(feed_posted); bd <- as_day(board_posted)
  fdist <- tolower(trimws(as.character(feed_district))); bdist <- tolower(trimws(as.character(board_district)))
  cand <- list()
  for (i in seq_along(fw)) {
    if (is.na(fd[i]) || is.na(fdist[i])) next
    for (j in which(!is.na(bdist) & bdist == fdist[i] & !is.na(bd) & abs(as.numeric(bd - fd[i])) <= max_days)) {
      if (feed_near_words_match(fw[[i]], bw[[j]])) cand[[length(cand) + 1]] <- c(i, j)
    }
  }
  feed_one_to_one(cand)
}

# Title words for the near rule: title_key()'s words less stop words.
feed_near_words <- function(x, title_key) {
  lapply(strsplit(title_key(as.character(x)), " +"), function(w) setdiff(w[nzchar(w)], FEED_NEAR_STOP_WORDS))
}

# The near rule's word tests: the shorter title has 2+ words, all in the longer one; no role word among the extra
# words; the same last role word in both.
feed_near_words_match <- function(a, b) {
  if (min(length(a), length(b)) < 2) return(FALSE)
  short <- if (length(a) <= length(b)) a else b
  long <- if (length(a) <= length(b)) b else a
  if (!all(short %in% long)) return(FALSE)
  if (any(setdiff(long, short) %in% FEED_NEAR_ROLE_WORDS)) return(FALSE)
  last_role <- function(w) { r <- w[w %in% FEED_NEAR_ROLE_WORDS]; if (length(r)) r[length(r)] else NA_character_ }
  identical(last_role(a), last_role(b))
}

# Candidate (feed, board) index pairs -> the one-to-one ones, as data.frame(feed, board).
feed_one_to_one <- function(cand) {
  if (!length(cand)) return(data.frame(feed = integer(0), board = integer(0)))
  p <- as.data.frame(do.call(rbind, cand)); names(p) <- c("feed", "board")
  p <- p[!duplicated(p$feed) & !duplicated(p$feed, fromLast = TRUE) &
         !duplicated(p$board) & !duplicated(p$board, fromLast = TRUE), , drop = FALSE]
  p$feed <- as.integer(p$feed); p$board <- as.integer(p$board)
  rownames(p) <- NULL
  p
}

# Same link, no posted date (2026-12-04, Mike: "yes"). WY's Weston #1 "Head Middle School Girls Soccer Coach" (WSBA,
# posted 2026-03-26) and "MS Head Girls Soccer Coach" (district site, no date) link the same edl.io PDF; the near
# rule needs both dates. Measured on the WY archives from 2026-11-13 (the first run whose WSBA rows carry their own
# links; workspace claude-notes/2026-12-04_weston-same-link/): this pairs that one pair in all 5 runs, and leaves
# alone the pages several postings share (Niobrara #1: one page, five postings; Uinta #4: two).

#' Pair feed rows with district postings that share one link and are the same job
#'
#' For rows the exact and near matches ([feed_near_duplicate_pairs()]) left, when posted dates are missing: a feed
#' row and a board row pair when they are in the same district, have the identical link, that link is on no other
#' board row and no other feed row in the district (a page several postings share, such as a district's job list,
#' names none of them), and the titles pass the near rule's word tests (dates not used). Pass every row of the run,
#' paired or not, so a link's count sees them all; then keep the pairs whose rows are still unpaired.
#' @param feed_district,feed_title,feed_link The feed rows' district (in the board rows' spelling), title and link.
#' @param board_district,board_title,board_link The same for the district postings.
#' @param title_key As in [feed_near_duplicate_pairs()].
#' @param ignore_links Links that never pair (the feed's own list page).
#' @return Data frame with integer columns `feed` and `board`: row indexes of each pair (zero rows when none).
#' @export
feed_same_link_pairs <- function(feed_district, feed_title, feed_link,
                                 board_district, board_title, board_link,
                                 title_key = function(x) trimws(gsub("[^a-z0-9]+", " ", tolower(x))),
                                 ignore_links = character(0)) {
  none <- data.frame(feed = integer(0), board = integer(0))
  if (!length(feed_title) || !length(board_title)) return(none)
  norm <- function(x) { x <- trimws(as.character(x)); x[is.na(x) | !nzchar(x) | x %in% trimws(ignore_links)] <- NA; x }
  fl <- norm(feed_link); bl <- norm(board_link)
  fdist <- tolower(trimws(as.character(feed_district))); bdist <- tolower(trimws(as.character(board_district)))
  fkey <- ifelse(is.na(fl) | is.na(fdist), NA, paste(fdist, fl, sep = "\r"))
  bkey <- ifelse(is.na(bl) | is.na(bdist), NA, paste(bdist, bl, sep = "\r"))
  once <- function(k) !is.na(k) & !k %in% k[duplicated(k)]
  fi <- which(once(fkey)); bi <- which(once(bkey))
  j <- bi[match(fkey[fi], bkey[bi])]
  fi <- fi[!is.na(j)]; j <- j[!is.na(j)]
  if (!length(fi)) return(none)
  fw <- feed_near_words(feed_title[fi], title_key); bw <- feed_near_words(board_title[j], title_key)
  ok <- vapply(seq_along(fi), function(k) feed_near_words_match(fw[[k]], bw[[k]]), logical(1))
  data.frame(feed = as.integer(fi[ok]), board = as.integer(j[ok]))
}

# A page several postings share (2026-12-04, Mike: "build it"). WY's Niobrara #1 "K-12 Band Teacher" (WSBA) and
# "Music/Band Teacher" (district site, no date) both link the district's human-resources page, which lists five
# postings; the page describes "a K-12 Music Teacher with an emphasis in Band". Measured on the WY archives from
# 2026-11-13 (workspace claude-notes/2026-12-04_niobrara-shared-page/): this pairs that pair in all 6 runs and
# nothing else; Uinta #4's page (bus driver, bus assistant) pairs nothing with "K-12 Special Education Teacher".

#' Grade words a title may carry that the other title of a pair leaves out
#'
#' "K-12", "PreK", "4th", "Grade": in [feed_shared_page_pairs()] these are set aside from a title only when the other
#' title has none, so "K-12 Band Teacher" can pair with "Music/Band Teacher" but never with "5-12 Band Teacher".
#' @export
FEED_GRADE_WORD_PATTERN <- "^(k|pk|prek|\\d+|\\d+(st|nd|rd|th)|grade|grades)$"

#' Pair feed rows with one posting on a page several district postings share
#'
#' For rows the exact, near and same-link matches left, when the feed row links a district page that lists several
#' postings (a job-list page): the feed row pairs with a posting on that page when exactly one of the page's
#' postings in the district passes the near rule's word tests (dates not used), after grade words
#' ([FEED_GRADE_WORD_PATTERN]) are set aside from a title whose partner has none, and the pair is one-to-one (no other
#' feed row picks the same posting). Pass every row of the run, paired or not, so each page's postings are all
#' counted; then keep the pairs whose rows are still unpaired.
#' @inheritParams feed_same_link_pairs
#' @return Data frame with integer columns `feed` and `board`: row indexes of each pair (zero rows when none).
#' @export
feed_shared_page_pairs <- function(feed_district, feed_title, feed_link,
                                   board_district, board_title, board_link,
                                   title_key = function(x) trimws(gsub("[^a-z0-9]+", " ", tolower(x))),
                                   ignore_links = character(0)) {
  if (!length(feed_title) || !length(board_title)) return(feed_one_to_one(list()))
  norm <- function(x) { x <- trimws(as.character(x)); x[is.na(x) | !nzchar(x) | x %in% trimws(ignore_links)] <- NA; x }
  fl <- norm(feed_link); bl <- norm(board_link)
  fdist <- tolower(trimws(as.character(feed_district))); bdist <- tolower(trimws(as.character(board_district)))
  fkey <- ifelse(is.na(fl) | is.na(fdist), NA, paste(fdist, fl, sep = "\r"))
  bkey <- ifelse(is.na(bl) | is.na(bdist), NA, paste(bdist, bl, sep = "\r"))
  fw <- feed_near_words(feed_title, title_key); bw <- feed_near_words(board_title, title_key)
  cand <- list()
  for (i in which(!is.na(fkey))) {
    on_page <- which(!is.na(bkey) & bkey == fkey[i])
    if (length(on_page) < 2) next
    pass <- on_page[vapply(on_page, function(j) feed_grade_words_match(fw[[i]], bw[[j]]), logical(1))]
    if (length(pass) == 1) cand[[length(cand) + 1]] <- c(i, pass)
  }
  feed_one_to_one(cand)
}

# The near rule's word tests, after setting aside grade words from a title whose partner has none.
feed_grade_words_match <- function(a, b) {
  ga <- grepl(FEED_GRADE_WORD_PATTERN, a); gb <- grepl(FEED_GRADE_WORD_PATTERN, b)
  if (!any(gb)) a <- a[!ga]
  if (!any(ga)) b <- b[!gb]
  feed_near_words_match(a, b)
}
