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
  none <- data.frame(feed = integer(0), board = integer(0))
  if (!length(feed_title) || !length(board_title)) return(none)
  words <- function(x) lapply(strsplit(title_key(as.character(x)), " +"), function(w) setdiff(w[nzchar(w)], FEED_NEAR_STOP_WORDS))
  # ISO dates only (build_k12() standardizes them first); anything else is NA, never an error.
  as_day <- function(x) as.Date(substr(as.character(x), 1, 10), format = "%Y-%m-%d")
  fw <- words(feed_title); bw <- words(board_title)
  fd <- as_day(feed_posted); bd <- as_day(board_posted)
  fdist <- tolower(trimws(as.character(feed_district))); bdist <- tolower(trimws(as.character(board_district)))
  last_role <- function(w) { r <- w[w %in% FEED_NEAR_ROLE_WORDS]; if (length(r)) r[length(r)] else NA_character_ }
  cand <- list()
  for (i in seq_along(fw)) {
    if (is.na(fd[i]) || is.na(fdist[i])) next
    for (j in which(!is.na(bdist) & bdist == fdist[i] & !is.na(bd) & abs(as.numeric(bd - fd[i])) <= max_days)) {
      a <- fw[[i]]; b <- bw[[j]]
      if (min(length(a), length(b)) < 2) next
      short <- if (length(a) <= length(b)) a else b
      long <- if (length(a) <= length(b)) b else a
      if (!all(short %in% long)) next
      extra <- setdiff(long, short)
      if (any(extra %in% FEED_NEAR_ROLE_WORDS)) next
      if (!identical(last_role(a), last_role(b))) next
      cand[[length(cand) + 1]] <- c(i, j)
    }
  }
  if (!length(cand)) return(none)
  p <- as.data.frame(do.call(rbind, cand)); names(p) <- c("feed", "board")
  p <- p[!duplicated(p$feed) & !duplicated(p$feed, fromLast = TRUE) &
         !duplicated(p$board) & !duplicated(p$board, fromLast = TRUE), , drop = FALSE]
  p$feed <- as.integer(p$feed); p$board <- as.integer(p$board)
  rownames(p) <- NULL
  p
}
