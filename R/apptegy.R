# Apptegy district sites: the second CMS-family routine (2026-11-14).
#
# One routine for the Apptegy district sites, replacing a scraper per district
# (claude-notes/2026-11-14_apptegy-family/: measured as filter_v14 against each
# old parser's fixtures and live pages; Mike's decision 2026-11-13: the shared
# filter wins where it disagrees with an old parser). Apptegy pages are
# free-form text the district types in, so the routine is a line filter: keep
# the lines that read as job titles. Two ways in:
#   - "text": the rendered page's innerText (most districts);
#   - "pagebuilder": the page-builder JSON embedded in the HTML, for pages
#     whose jobs sit in collapsed accordions, buttons or cards that never
#     render as text at load time (Conrad, Gardiner, Drummond, Deer Lodge,
#     Savage, Olney-Bissell).
# Per-district data, all optional: where the job list starts, where it stops,
# and a section to skip ("CURRENTLY FILLED"), as perl regexes.

APPTEGY_ROLE_WORDS <- paste0("\\b(", paste(c(
  "teachers?", "aides?", "para(professional|educator)?s?", "coach(es|ing)?", "custodians?", "custodial", "janitor(ial)?",
  "cooks?", "drivers?", "bus", "secretar(y|ies)", "clerks?", "principals?", "superintendent", "counsel(or|ors|ing)",
  "nurses?", "substitutes?", "subs", "librarians?", "specialists?", "directors?", "coordinators?", "technicians?",
  "maintenance", "cashiers?", "dish(washers?)?", "grounds ?keepers?", "snow removal", "food service", "food program", "support staff", "kitchen", "cafeteria", "lunch", "advisors?",
  "instructors?", "interventionist", "psychologist", "therapist", "pathologist", "speech", "business manager",
  "bookkeeper", "(day|child) ?care", "assistants?", "tutors?", "transportation", "mechanic", "groundskeeper", "supervisors?", "dean",
  "athletic", "receptionist", "registrar", "officer", "office manager", "concessions?", "music", "band", "choir",
  "art", "math(ematics)?", "sciences?", "english", "ela", "reading", "history", "social studies", "spanish",
  "physical education", "pe", "health", "special education", "sped", "kindergarten", "preschool", "k-?12", "7-12",
  "jh", "hs", "ag(riculture)?", "fcs", "business education", "world languages?", "industrial arts", "shop", "cte", "volleyball", "basketball", "football",
  "wrestling", "track", "cross country", "golf", "softball", "baseball", "cheer(leading)?", "speech and drama",
  "drama"), collapse = "|"), ")\\b")

# A state name or abbreviation before a ZIP code ("Townsend, Montana 59644", "mt 59644"): an address line. Built from
# R's own list of states, so package code names no state (MT's "\\b(mt|montana) [0-9]{5}\\b" until 0.44.0).
US_STATE_ZIP_RX <- paste0("\\b(", paste(tolower(c(datasets::state.abb, datasets::state.name)), collapse = "|"), ") [0-9]{5}\\b")

# Lines that are never a title: instructions, contacts, addresses, pay and
# benefit lines, job-description headings, navigation and footer text.
APPTEGY_BOILER <- paste(c(
  "^(apply|please|click|submit|download|contact|email|e-mail|call|send|mail|visit|for (more|questions)|all application",
  "applications? (are|will|must|for|form|packet|materials|information)|the district|we |our |if you|to apply|interested)",
  "equal opportunity", "^find us$", "^skip to", "privacy", "^(phone|fax)\\b", "@", "https?://",
  "[0-9]{3}[-. )]+[0-9]{3}-[0-9]{4}", "\\bp\\.?o\\.? box\\b",
  paste0("^(key responsibilities|position summary|qualifications|requirements|duties|essential|job description|",
         "work schedule|evaluation|employment type|reports to|salary|compensation|about us|none at this time|",
         "no (current )?openings)"),
  "^[\u00b7\u2022*\u25aa\u25e6\u25cf\ufffd\uf0b7\uf0a7-]", "^city of\\b", "county$", "forms?\\b.*\\b(here|located)", "\\(fillable\\)",
  "sign-on bonus", "housing", "collective bargaining", "title ix", "^bp [0-9]+", "^copy of\\b", "\\bpolicy\\b",
  "^questions\\??$", "^[0-9]{4}\\s*[-\u2013]\\s*([0-9]{2}|[0-9]{4})$", "applicants$", "jobs for teachers",
  "office of public instruction", "\\bor be\\b|\\bable to\\b", "\\bpositions? (are|is) (available|open)",
  "[0-9]{1,2}(:[0-9]{2})? ?(am|pm)\\b", "pay (scale|range)", "negotiated agreement", "video", "website", "\\bforms?$",
  "^\\$", "^(read more|back to top|google maps|tags:)", "^resume$", "^transcripts$", "licenses and credentials",
  "letters? of (recommendation|reference|interest)", 
  "volunteer", "^(required|encouraged|job dependent)$", "until filled",
  "^(start date|department|supervisor|position type|school/building|supervisory|knowledge skills)",
  US_STATE_ZIP_RX, "insurance", "benefits?( package)?$",
  "^(employment|current openings|job openings|open positions)$", "application$", "applications$", "^menu$",
  "^translate$", "^search site$", "^sign in$", "\\bportal\\b", "wish list", "^endorsements?\\b", "^flexible hours$",
  "holidays off", "\\b(position|job) descriptions?\\b", "^no (positions?|openings?|vacancies) (are |is )?(currently )?(available|open)",
  "veterans'? preference", ",? [A-Z]{2} [0-9]{5}(-[0-9]{4})?$", "^[0-9]+ [A-Za-z]+ (street|st|avenue|ave|road|rd|drive|dr|lane|ln|boulevard|blvd|highway|hwy)\\b",
  "school district #? ?[0-9]+$", "^dear\\b", "\\binformation$", "salary schedule", "responsibilities", "^following\\b",
  "\\bcontact$", "\\bdocuments?$", "and more$", "\\bresources$", "^jobs?$", "^load more$", "\\b(w-?4|i-?9)\\b", "\\bagreement\\b", "\\bmenus?$", "handbook", "\\bcba\\b", "^opportunities\\b", "^(more about|follow|learn more)\\b", "\\bwages?$",
  "^(prep|use|responsible|wash|clean|maintain|perform|provide|supervise|help|ensure|operate|monitor|prepare|serve|deliver|manage|work with)\\b",
  "school district no\\.? ?[0-9]+$", "^(hours|job duties|experience|closing date|education)$", "^varies\\b", "^attn\\b", "cooperative$",
  "jobs[- ]for[- ]teachers", "^updated\\b", "slideshow", "brochure", "^search\\b", "^history$", "^location:", "^job summary$", "^\\(",
  "^online$", "\\bfree ?(/ ?|and |& ?)reduced\\b",
  # A coach's required trainings ("Fundamentals of Coaching course", "CPR/First Aid certification"); "are hired pending ..."
  "\\b(course|certification|clinic)( \\([^)]*\\))?$", "\\bare (hired|filled)\\b"),
  collapse = "|")

#' Split one Apptegy line into its title part(s)
#'
#' "1. Assistant Cook 2. Activities Bus Driver" becomes two items; "Title:
#' details", "Title. details", "Title | details" and "Title - details" become
#' the title part when it is short and names a role. Any other line comes back
#' unchanged.
#' @param l One line of text.
#' @return Character vector of one or more items.
#' @keywords internal
apptegy_split_line <- function(l) {
  if (grepl("(^|\\s)1[.)]\\s+\\S.*\\s2[.)]\\s+\\S", l)) {
    items <- trimws(strsplit(sub("^.*?(^|\\s)1[.)]\\s+", "", l, perl = TRUE), "\\s+[0-9]+[.)]\\s+")[[1]])
    return(items[nzchar(items)])
  }
  # Separators inside parentheses don't count ("Food Service Worker (temporary
  # Oct. 2026-Dec 2026)- Job Description"): match on a copy with each
  # parenthetical blanked to the same length, then cut the original.
  masked <- l
  p <- gregexpr("\\([^)]*\\)", l)
  if (p[[1]][1] != -1) regmatches(masked, p) <- list(strrep("x", attr(p[[1]], "match.length")))
  # Perl engine: R's default engine ignores the lazy quantifier.
  m <- regmatches(masked, regexec("^(.{3,70}?)(:\\s+|\\.\\s+|\\s+\\|\\s+|\\s*[-\u2013\u2014]\\s+)(.{8,})$", masked, perl = TRUE))[[1]]
  if (length(m) == 4) {
    left <- trimws(substr(l, 1, nchar(m[2])))
    right <- trimws(substr(l, nchar(l) - nchar(m[4]) + 1, nchar(l)))
    left_np <- trimws(gsub("\\s*\\([^)]*\\)", "", left))
    if (lengths(strsplit(left_np, "\\s+")) <= 8 && grepl(APPTEGY_ROLE_WORDS, left_np, ignore.case = TRUE)) {
      # "Title. Sentence": the period ends the title unless it ends an
      # abbreviation ("Assistant H.S. Boys Basketball Coach").
      if (grepl("^\\.", m[3])) {
        if (grepl("(?i)(\\b[a-z]|\\b(asst|jr|sr|st|no|elem|dept|ed|esp))$", left, perl = TRUE)) return(l)
        # "Subs are NEEDED. Please ..." / "Custodial Position open. Please ...": a clause, not a title
        if (grepl("(?i)\\b(is|are|will|must|may|can|open|available|needed|wanted)\\b", left, perl = TRUE)) return(l)
        return(left)
      }
      # Otherwise cut only when the rest is details, not part of the title
      # ("Music - Instrumental", "JH Football: Head Coach", "Bus Driver -
      # Substitutes"). A title part followed by a parenthetical aside keeps
      # the part ("Long Term Substitute - Kindergarten (Approximate start date ...)").
      if (!apptegy_is_detail(right)) return(l)
      right_np <- trimws(gsub("\\s*\\([^)]*\\)", "", right))
      if (nzchar(right_np) && !apptegy_is_detail(right_np) && grepl("\\)$", right)) {
        return(trimws(sub("\\s*\\([^)]*\\)$", "", l)))
      }
      return(left)
    }
  }
  l
}

# Titles a sentence names after "accepting applications for", "is seeking",
# "is looking for" or "is hiring": the phrase up to the next clause, kept when
# it names a role and is short ("Big Timber Grade School is accepting
# applications for a SPED Teacher." -> "SPED Teacher").
apptegy_sentence_titles <- function(l) {
  rx <- paste0("(?i)\\b(?:(?:accepting|seeking) (?:applications|applicants) for|(?:is|are) (?:currently |now )?(?:seeking|looking for|hiring))",
               "\\s+(?:an?\\s+|the\\s+|one\\s+|two\\s+)?([^.!?;,:]+?)(?=[.!?;,:](?:\\s|$)|\\s+(?:for|to|who|that|starting|beginning|at|in|on|and is|if)\\b|$)")
  hits <- regmatches(l, gregexpr(rx, l, perl = TRUE))[[1]]
  if (!length(hits)) return(character(0))
  t <- trimws(sub(paste0("(?i)^.*?\\b(?:(?:accepting|seeking) (?:applications|applicants) for|(?:is|are) (?:currently |now )?(?:seeking|looking for|hiring))",
                         "\\s+(?:an?\\s+|the\\s+|one\\s+|two\\s+)?"), "", hits, perl = TRUE))
  t <- t[grepl(APPTEGY_ROLE_WORDS, t, ignore.case = TRUE) & lengths(strsplit(t, "\\s+")) <= 12 & nchar(t) <= 90]
  t <- t[!grepl("(?i)\\b(you|individuals?|candidates?|people|someone|persons?)\\b|^(the )?following\\b", t, perl = TRUE)]
  paste0(toupper(substr(t, 1, 1)), substring(t, 2))
}

# The part after a title's separator is details when it states pay, a year or
# date, reads as a sentence, or is application or job-description text.
apptegy_is_detail <- function(x) {
  grepl("\\$|[0-9]{2,}|[.!?]$|^[a-z]", x) || lengths(strsplit(x, "\\s+")) >= 6 ||
    grepl("(?i)\\b(job description|vacanc(y|ies)|apply|application|posting|details|click|see|deadline|open(ing)?|until|closes?|start(s|ing)?|begin(s|ning)?|immediate(ly)?|must|required|salary|pay|wage|stipend|doe|negotiable|district[- ]wide)\\b",
          x, perl = TRUE)
}

#' The job titles in an Apptegy page's text
#'
#' The shared title line filter: reads the page's lines top to bottom, stops
#' at Apptegy's "Find Us" footer (or `stop`), tracks section headers, splits
#' list and "Title: details" lines, and keeps a line that names a role, or a
#' short line under a jobs header. Drops bullets, contacts, sentences,
#' application-form links, pay-scale and benefit lines, job-description
#' headings, school names, navigation and footer lines.
#' @param text The page's text, one line per row (innerText).
#' @param start Optional perl regex: the list starts after the first matching
#'   line (no match: no titles). A start line that is itself a numbered list is
#'   read.
#' @param stop Optional perl regex: the list ends before the first matching line.
#' @param skip_section Optional perl regex: a section header whose lines are
#'   skipped until the next header ("CURRENTLY FILLED").
#' @return Character vector of titles, each once.
#' @keywords internal
apptegy_title_lines <- function(text, start = NA, stop = NA, skip_section = NA) {
  apptegy_title_rows(text, start, stop, skip_section)$Title
}

# The filter, keeping each title's source line (read for posted pay).
apptegy_title_rows <- function(text, start = NA, stop = NA, skip_section = NA) {
  none <- data.frame(Title = character(0), Line = character(0), stringsAsFactors = FALSE)
  if (is.null(text) || length(text) == 0 || is.na(text[1])) return(none)
  L <- trimws(strsplit(paste(text, collapse = "\n"), "\n")[[1]])
  L <- trimws(gsub("[\u00a0\t ]+", " ", L)); L <- L[nzchar(L)]
  # Section headers run together on one line ("...at this time.Aide Positions:Paraprofessional (Full Time)Classified
  # Positions:..."): each "<Word> Positions:" header and what follows it on a line of its own.
  # rvest 1.1.0's html_text2() keeps the space between them ("(Full Time) Classified Positions: ..."), 1.0.5 dropped it.
  L <- unlist(strsplit(gsub("(?:(?<=[a-z.)])|(?<=[.)]) )([A-Z][a-z]+ Positions:)\\s*", "\n\\1\n", L, perl = TRUE), "\n"))
  L <- trimws(L); L <- L[nzchar(L)]
  if (!length(L)) return(none)
  ok <- function(x) length(x) == 1 && !is.na(x) && nzchar(x)
  if (ok(start)) {
    i <- grep(start, L, perl = TRUE)
    if (!length(i)) return(none)
    first <- if (length(apptegy_split_line(L[i[1]])) > 1) i[1] else i[1] + 1
    if (first > length(L)) return(none)
    L <- L[first:length(L)]
  }
  stop_at <- which(L == "Find Us" | (if (ok(stop)) grepl(stop, L, perl = TRUE) else FALSE))
  if (length(stop_at)) L <- L[seq_len(stop_at[1] - 1)]
  if (!length(L)) return(none)

  role_rx <- APPTEGY_ROLE_WORDS
  has_role <- function(x) grepl(role_rx, x, ignore.case = TRUE)
  titles <- character(0); lines <- character(0); at <- integer(0); sent <- logical(0); li <- 0L
  keep <- function(t, src, from_sentence = FALSE) {
    titles <<- c(titles, t); lines <<- c(lines, rep(src, length(t))); at <<- c(at, rep(li, length(t)))
    sent <<- c(sent, rep(from_sentence, length(t)))
  }
  roles_of <- function(x) unique(sub("e$", "", sub("e?s$", "", tolower(regmatches(x, gregexpr(role_rx, x, ignore.case = TRUE))[[1]]))))
  skipping <- FALSE; header <- NA_character_; label_next <- FALSE
  for (li in seq_along(L)) {
    l <- L[li]; src <- l
    # Card template: a bare "Title:" label, then the title
    if (label_next) { label_next <- FALSE; if (!grepl(":$", l)) keep(l, src); next }
    if (l == "Title:") { label_next <- TRUE; next }
    # A header is short: a long sentence ending in ":" ("... is looking to hire ... Teachers. Ashland Public Offers:")
    # is read as a sentence.
    is_header <- (ok(skip_section) && grepl(skip_section, l, perl = TRUE)) || (grepl(":$", l) && lengths(strsplit(l, "\\s+")) <= 10) ||
                 grepl("^[A-Z]{3,}$", l) || (grepl("^[A-Z][A-Z0-9 .,'&/-]{3,}$", l) && !has_role(l) && !grepl(APPTEGY_BOILER, l, ignore.case = TRUE)) ||
                 grepl("(?i)\\bpositions?\\(s\\)$", l, perl = TRUE) || (l == toupper(l) && grepl(", AND ", l, fixed = TRUE)) ||
      grepl("^(certified|certificated|classified|coaching|teaching|extra ?curricular|district staff|support staff|certified teachers|athletics?|athletics?/coaching|coaching/athletics?)( (positions|openings|staff|employees))?$", l, ignore.case = TRUE) ||
      (l == toupper(l) && grepl("(OPENINGS|POSITIONS|SUBSTITUTES|EMPLOYEES|OPPORTUNITIES|VACANCIES)$", l)) ||
      grepl("^(job title|job type|job description|employment opportunities)$", l, ignore.case = TRUE) ||
      grepl("^(open|current|available|certified|classified|substitute|coaching|teaching|support)\\b.*\\b(positions|openings|staff)$", l, ignore.case = TRUE) ||
      grepl("^current openings$|^openings$|^vacancies$|^all other positions$|^(internal|external) openings$|^various .* positions open$|positions and substitutes$|^substitute positions opened?$", l, ignore.case = TRUE) ||
      grepl("^(classified|certified|certificated|coaching|extra ?curricular) positions?\\s*[-\u2013:]\\s*\\S+(,\\s*\\S+)+", l, ignore.case = TRUE)
    # A short "... Openings" / "Positions" line with no role word is a section header ("Other Employment Openings")
    is_header <- is_header || (lengths(strsplit(l, "\\s+")) <= 5 &&
                                 grepl("(?i)(openings|positions|vacancies|opportunities)$", l, perl = TRUE) &&
                                 !has_role(gsub("(?i)\\b(jh|hs|ms|k-?12|7-12|special education|sped|music|art|math(ematics)?|science|english|ela|reading|history|social studies|spanish|physical education|pe|health|kindergarten|preschool|ag(riculture)?|fcs|cte)\\b", " ", l, perl = TRUE)))
    # A "Job Descriptions" section lists every kind of job the district has, not openings.
    jd <- grepl("(?i)^job descriptions\\b[^.]*:?$", l, perl = TRUE)
    # "Substitute Custodial Positions" with nothing listed under it (the next line ends the list or is a sentence):
    # a standing posting named like a header (WY's Sheridan 3), not a section. Generic kinds ("Substitute
    # Teaching/Classified Positions") stay headers.
    if (is_header && grepl("(?i)^substitute\\s+(.+?)\\s+positions?$", l, perl = TRUE) &&
        !grepl("(?i)^substitute\\s+(teaching|classified|certified|certificated|coaching|support|all|other|various)\\b", l, perl = TRUE) &&
        (li == length(L) || lengths(strsplit(L[li + 1], "\\s+")) > 12)) { keep(l, src); next }
    # "Substitutes for the following positions:" over a lowercase list ("teachers", "kitchen"): one standing
    # substitute posting (Victor's doc), the list itself skipped until the next header.
    if (grepl("(?i)^substitutes? (are needed )?for the following( positions| areas)?:?$", l, perl = TRUE)) {
      keep("Substitutes", src); header <- l; skipping <- TRUE; next
    }
    if (is_header || jd) { header <- l; skipping <- jd || (ok(skip_section) && grepl(skip_section, l, perl = TRUE)); next }
    if (skipping) next
    # An all-caps title wrapped onto a second line ("SEEKING TWO (2) EVENING SHIFT SCHOOL CUSTODIANS" /
    # "AND ONE (1) MID SHIFT SCHOOL CUSTODIAN") continues the title kept from the line above.
    if (grepl("^AND\\s", l) && length(titles) && li > 1 && lines[length(lines)] == L[li - 1]) {
      titles[length(titles)] <- paste(titles[length(titles)], l); next
    }
    # A document's file name ("Baker_Cook 2026 27", "Dish_Server_Cashiers 26"): words, without the school year
    if (grepl("_", l, fixed = TRUE) && !grepl("@", l, fixed = TRUE)) {
      l <- trimws(sub("(\\s+(20)?[0-9]{2}([ -](20)?[0-9]{2})?)+$", "", gsub("_+", " ", l)))
      if (!nzchar(l)) next
    }
    # A numbered list item on its own line ("1. Maintenance/Custodial Supervisor", Helena Flats): the number goes
    if (grepl("^[0-9]{1,2}[.)]\\s+[A-Za-z]", l) && !grepl("(?i)^[0-9]{1,2}[.)]\\s+\\S.*\\s[0-9]{1,2}[.)]\\s+\\S", l, perl = TRUE))
      l <- sub("^[0-9]{1,2}[.)]\\s+", "", l)
    # "3 Paraprofessional positions": a count of openings of one kind; the kind is the title
    if (grepl("(?i)^[0-9]{1,2} (.+?) positions?$", l, perl = TRUE) && has_role(sub("(?i)^[0-9]{1,2} (.+?) positions?$", "\\1", l, perl = TRUE)))
      l <- sub("(?i)^[0-9]{1,2} (.+?) positions?$", "\\1", l, perl = TRUE)
    # A card's "Job Title:" label
    l <- trimws(sub("(?i)^(job |position )?title:\\s+", "", l, perl = TRUE))
    # "Elementary Teaching Position(permanent, full time)Beginning August": details glued on after a
    # parenthetical; a parenthetical that ends the line stays ("Coaches(1)", "(K-12 School)").
    if (length(apptegy_split_line(l)) == 1) l <- trimws(sub("\\s*\\([^)]*\\)(?=[A-Za-z]).*$", "", l, perl = TRUE))
    if (!nzchar(l)) next
    parts <- apptegy_split_line(l)
    if (length(parts) > 1) { keep(parts[has_role(parts)], src); next }
    l <- parts
    l <- trimws(sub("(?i)^((we are|we.re|now) )?(now )?(seeking|hiring|looking for)( an?)?\\s+", "", l, perl = TRUE))
    # "Foundations Hiring for Literacy Tutors": who is hiring goes, the job stays
    if (grepl("(?i)^.{1,40}?\\bhiring for\\s+", l, perl = TRUE) &&
        has_role(sub("(?i)^.{1,40}?\\bhiring for\\s+", "", l, perl = TRUE))) l <- trimws(sub("(?i)^.{1,40}?\\bhiring for\\s+(an?\\s+)?", "", l, perl = TRUE))
    l <- trimws(sub("(?i)\\s*(for|in) the 20[0-9]{2}\\s*[-\u2013]\\s*(20)?[0-9]{2} school year\\.?$", "", l, perl = TRUE))
    # A linked document's name ("Part-time Bus Driver.pdf"); a trailing aside that states pay
    # ("Substitute Teachers (Certified sub=$120.00/day; ...)": the pay is still read from the line).
    # Link decorations and status asides: "(opens in new window/tab)", "Click Here, for job description",
    # "(6/4/26 open until filled)" (the posting is open: the aside goes, the title stays)
    l <- trimws(sub("(?i)\\s*\\(opens in (a )?new (window|tab)[^)]*\\)\\s*$", "", l, perl = TRUE))
    l <- trimws(sub("(?i)(\\s+|(?<=[A-Z]))click here\\b.*$", "", l, perl = TRUE))
    l <- trimws(sub("(?i)(\\s+link|\\s*-)$", "", l, perl = TRUE))
    # An all-caps plea heading, "BUS DRIVER NEEDED" (Roy): the heading names the job; the plea goes.
    # Mixed-case titles keep theirs ("Substitutes Wanted", "Substitute Teachers Needed"), as their old parsers had them.
    if (!grepl("[a-z]", l)) l <- trimws(sub("\\s+(NEEDED|WANTED)( NOW| IMMEDIATELY)?!*$", "", l, perl = TRUE))
    l <- trimws(sub("(?i)\\s*\\([^()]*\\b(open|until filled|posted)\\b[^()]*\\)\\s*$", "", l, perl = TRUE))
    l <- trimws(sub("(?i)(\\.(pdf|docx?)|\\s*\\((pdf|docx?)\\))$", "", l, perl = TRUE))
    # A posting named by its job-description file ("Speech Language Pathologist Job Description",
    # "Job Description - Music Teacher K12"; WY's Weston 1): the job stays, the file label goes.
    jd_strip <- trimws(sub("(?i)^job description\\s*[-\u2013:]\\s*|\\s*[-\u2013]?\\s*\\bjob description$", "", l, perl = TRUE))
    if (jd_strip != l && nzchar(jd_strip) && has_role(jd_strip)) l <- jd_strip
    # A file name written in camel case ("AssistantBoysSoccerCoach"): words
    if (grepl("^([A-Z][a-z]+){3,}$", l)) l <- gsub("(?<=[a-z])(?=[A-Z])", " ", l, perl = TRUE)
    l <- trimws(sub("(?i)(?<=\\S)\\s+(job\\s+)?opening$", "", l, perl = TRUE))
    l <- trimws(sub("\\s*\\([^()]*\\$[^()]*\\)$", "", l, perl = TRUE))
    # "Substitute Certified Teachers $160/day": pay after the title
    pre_pay <- trimws(sub("\\s+\\$[0-9].*$", "", l))
    if (pre_pay != l && grepl(role_rx, pre_pay, ignore.case = TRUE) && lengths(strsplit(pre_pay, "\\s+")) <= 6 &&
        !grepl(",", pre_pay) && !grepl("(?i)\\b(at|of|from|to|is|are)$", pre_pay, perl = TRUE)) l <- pre_pay
    if (!nzchar(l)) next
    words <- lengths(strsplit(l, "\\s+"))
    # Length is judged without parenthetical asides ("Two paraeducators (Bona fide occupational qualifications) to ...")
    l_np <- trimws(gsub("\\s*\\([^)]*\\)", "", l))
    if (nchar(l_np) > 90 || lengths(strsplit(l_np, "\\s+")) > 12 || (grepl("[.!?:]$", l) && words > 4)) {
      # A sentence: keep the titles it names ("... is accepting applications for a SPED Teacher.")
      st <- apptegy_sentence_titles(l)
      # ... unless it restates a title kept just above (the posting's own description).
      near <- titles[at >= li - 3 & !sent]
      st <- st[!vapply(st, function(x) any(vapply(near, function(n) length(intersect(roles_of(x), roles_of(n))) > 0, TRUE)), TRUE)]
      if (length(st)) keep(st, src, from_sentence = TRUE)
      next
    }
    if (grepl(APPTEGY_BOILER, l, ignore.case = TRUE)) next
    # "Superintendent of Schools: Dr. Penny Bolinger, Ed.D.": a contact
    if (grepl("^[^:]{3,60}:\\s*(Dr|Mr|Mrs|Ms|Miss)\\.?\\s+[A-Z]", src)) next
    # "Superintendent, Corey Austin" / "Principal Jane Smith": a contact
    if (grepl("^(Superintendent|Principal|Clerk|Business Manager),? [A-Z][a-z]+ [A-Z][a-z'-]+", l)) next
    # A document's file name ("HobsonCBA2025-7Finalized")
    if (!grepl(" ", l) && nchar(l) >= 10 && grepl("[0-9]", l)) next
    # A notice that a kind of job is not open ("School Nurse: We currently have NO School Nurse positions available")
    if (grepl("\\b(NO|no|not any)\\b[^.]*\\b(positions?|openings?|vacanc(y|ies))\\b", src, perl = TRUE)) next
    # "5th Grade Teacher Filled": no longer open
    if (grepl("(?i)\\bfilled\\b", l, perl = TRUE) && !grepl("(?i)until filled", l, perl = TRUE)) next
    # A contact: a name above, an email below ("Sam Hoff" / "K-12 Principal" / "SamHoff@...")
    if (li > 1 && li < length(L) && grepl("@|^\\(?[0-9]{3}\\)?[-. ]?[0-9]{3}-[0-9]{4}$", L[li + 1]) && grepl("^[A-Z][a-z]+ [A-Z][a-z'-]+$", L[li - 1]) &&
        !has_role(L[li - 1])) next
    # A sentence fragment wrapped from the line above starts in lower case
    if (grepl("^[a-z]", l)) next
    # A sentence: ends in a period that is not an abbreviation's
    if (grepl("\\.$", l) && !grepl("\\b(asst|jr|sr|st|no|dept|ed|esp)\\.$", l, ignore.case = TRUE) && words >= 2) next
    # A school or district name on its own
    if (grepl("\\b(schools?|school district)$", l, ignore.case = TRUE) &&
        !has_role(sub("(?i)\\b(high|middle|elementary)? ?schools?$", "", l, perl = TRUE))) next
    # A person's name on its own ("Lisa Weigel" above "Human Resources Contact")
    if (grepl("^[A-Z][a-z]+ [A-Z][a-z'-]+$", l) && !has_role(l) &&
        any(grepl("(?i)contact|@|[0-9]{3}[-. )]+[0-9]{3}", L[max(1, li - 1):min(length(L), li + 1)][-min(2, li)], perl = TRUE))) next
    # "Superintendent / Principal: Christy Bortz": a contact, not a posting
    if (grepl("^[^:]{3,60}:\\s*[A-Z][a-z]+( [A-Z]\\.)? [A-Z][a-z'-]+$", l) && !has_role(sub("^[^:]*:", "", l))) next
    # "Penny Benner, Superintendent": a contact, not a posting
    if (grepl("^[A-Z][a-z]+ [A-Z][A-Za-z'-]+,\\s", l) && !has_role(sub(",.*$", "", l))) next
    # A question ("Why Choose Our School?")
    if (grepl("\\?$", l) && words > 2) next
    if (grepl("(?i)^20[0-9]{2}\\s*[-\u2013]\\s*(20)?[0-9]{2} school year$", l, perl = TRUE)) next
    if (grepl("application", l, ignore.case = TRUE) && !has_role(sub("(?i)application.*$", "", l, perl = TRUE))) next
    under_jobs <- words <= 5 && !is.na(header) &&
      grepl("position|opening|vacanc|teaching|certified|classified|coach|substitute|staff|hiring", header, ignore.case = TRUE)
    if (!has_role(l) && under_jobs) {
      # A line naming no role under a header that does takes the header's role
      # ("Track Coaching Positions:" / "High School - Head" -> "Track Coach - High School - Head").
      core <- sub("(?i)\\s+(positions?|openings?|vacancies)$", "", sub(":$", "", header), perl = TRUE)
      core <- sub("(?i)coaching$", "Coach", core, perl = TRUE)
      # Two words or more: a bare "Coaching Positions:" adds nothing (Conrad's "ESports").
      if (has_role(core) && lengths(strsplit(core, "\\s+")) %in% 2:6) l <- paste(core, "-", l)
    }
    if (has_role(l) || under_jobs) keep(l, src)
  }
  out <- data.frame(Title = titles, Line = lines, stringsAsFactors = FALSE)
  out <- out[!duplicated(out$Title), , drop = FALSE]
  # A line that only strings other kept titles together ("Substitute Teachers Kitchen Helper Substitutes ...")
  if (nrow(out) > 2) {
    nm <- tolower(gsub("[[:space:]\u00a0]+", " ", out$Title))
    joined <- vapply(seq_along(nm), function(i) sum(vapply(nm[-i], function(o) grepl(o, nm[i], fixed = TRUE), TRUE)) >= 2, TRUE)
    out <- out[!joined, , drop = FALSE]
  }
  out
}

#' Decode an Apptegy page-builder page's content tree
#'
#' Page-builder pages carry their content as `window.clientWorkStateTemp =
#' JSON.parse("...")`: a JSON string literal whose value is a second JSON
#' document. Both layers are undone.
#' @param html_text The page's HTML.
#' @return The page's `content$structure$nodes` list, or NULL.
#' @export
decode_apptegy_pagebuilder_nodes <- function(html_text) {
  if (is.null(html_text) || length(html_text) == 0 || is.na(html_text[1])) return(NULL)
  needle <- "window.clientWorkStateTemp = JSON.parse("
  start <- regexpr(needle, html_text, fixed = TRUE)
  if (start == -1) return(NULL)
  rest <- substring(html_text, start + attr(start, "match.length"))
  # One vectorized regex match for the escaped string: a per-character loop
  # took minutes on a ~200KB payload.
  quoted <- regmatches(rest, regexpr('^"(?:[^"\\\\]|\\\\.)*"', rest, perl = TRUE))
  if (length(quoted) == 0) return(NULL)
  inner <- tryCatch(jsonlite::fromJSON(quoted), error = function(e) NULL)
  if (is.null(inner)) return(NULL)
  data <- tryCatch(jsonlite::fromJSON(inner, simplifyVector = FALSE), error = function(e) NULL)
  data$page$content$structure$nodes
}

#' A page-builder HTML fragment as text lines
#'
#' @param html_frag A node's `content$html` (`<p>`/`<li>` items).
#' @return Character vector of non-empty lines.
#' @keywords internal
apptegy_html_fragment_to_lines <- function(html_frag) {
  if (is.null(html_frag) || !is.character(html_frag) || !nzchar(html_frag[1])) return(character(0))
  x <- gsub("<li>|<p( [^>]*)?>", "\n", html_frag[1])
  x <- gsub("</li>|</p>", "", x)
  x <- gsub("<[^>]+>", "", x)
  x <- gsub("&amp;", "&", x)
  lines <- trimws(strsplit(x, "\n")[[1]])
  lines[nzchar(lines)]
}

#' A page-builder content tree as text lines
#'
#' Panel names and headings become header lines ("Certified Positions:"), so
#' their content is read under them by [apptegy_title_lines()]. A card's
#' heading names a kind of job and its text lists the openings: titles in the
#' text are read under the heading; a text with no titles gives the heading
#' itself ("Bus Driver"); a card saying "No current openings" gives nothing.
#' @param nodes From [decode_apptegy_pagebuilder_nodes()].
#' @return Character vector of lines.
#' @keywords internal
apptegy_pagebuilder_lines <- function(nodes) {
  out <- character(0)
  html_text <- function(h) trimws(gsub("&nbsp;", " ", gsub("<[^>]+>", " ", h)))
  walk <- function(ns) for (n in ns) {
    ty <- if (is.null(n$type)) "" else n$type
    if (ty == "CONTENT_NODE_PANEL" && is.character(n$properties$text)) {
      out <<- c(out, paste0(sub(":$", "", trimws(n$properties$text)), ":"))
    } else if (ty == "CONTENT_NODE_HEADING" && is.character(n$content$html)) {
      h <- html_text(n$content$html); if (nzchar(h)) out <<- c(out, paste0(sub(":$", "", h), ":"))
    } else if (ty == "CONTENT_NODE_CARD" && is.list(n$content)) {
      hd <- n$content$heading$content$html; tx <- n$content$text$content$html
      hd <- if (is.character(hd)) html_text(hd) else ""
      body <- if (is.character(tx)) apptegy_html_fragment_to_lines(tx) else character(0)
      closed <- any(grepl("(?i)\\bno (current )?openings\\b", body, perl = TRUE))
      got <- if (length(body)) apptegy_title_lines(paste(c(paste0(sub(":$", "", hd), ":"), body), collapse = "\n")) else character(0)
      if (length(got)) {
        out <<- c(out, paste0(sub(":$", "", hd), ":"), body)
      } else if (!closed && nzchar(hd) && !(sub("(?i)\\s+wanted$", "", hd, perl = TRUE) %in% out)) {
        out <<- c(out, hd)
      }
    } else if (ty == "CONTENT_NODE_BUTTON" && is.list(n$content$buttons)) {
      out <<- c(out, unlist(lapply(n$content$buttons, function(b) if (is.character(b$title)) trimws(b$title))))
    } else if (is.character(n$content$html)) {
      out <<- c(out, apptegy_html_fragment_to_lines(n$content$html))
    } else if (is.character(n$properties$text)) {
      out <<- c(out, n$properties$text)
    }
    if (!is.null(n$nodes)) walk(n$nodes)
  }
  walk(nodes)
  out[nzchar(out)]
}

#' Fetch an Apptegy district's job postings
#'
#' Apptegy pages need a real browser (a plain request gets a bot-challenge
#' shell), so this takes a chromote session.
#' @param chromote_session A `chromote::ChromoteSession`.
#' @param url The district's jobs page (registry `Job_Link`).
#' @param location The posting location to record (registry `City`).
#' @param mode "text" (the rendered text) or "pagebuilder" (the page-builder
#'   JSON in the HTML).
#' @param start,stop,skip_section Optional per-district regexes, see
#'   [apptegy_title_lines()].
#' @param deadline_date A posting whose own text gives an application deadline
#'   before this date is left out (a candidate can no longer apply); see
#'   [apptegy_passed_deadline()]. `NA` keeps every posting.
#' @return Data frame: `Title`, `Location`, `Posted_Date` (always NA: Apptegy
#'   pages give none), `Link` (the page), and the posted pay columns
#'   (`Pay_Min`, `Pay_Max`, `Pay_Unit`, `Pay_Text`) when a title's own line
#'   states pay.
#' @export
fetch_apptegy_postings <- function(chromote_session, url, location, mode = "text",
                                   start = NA, stop = NA, skip_section = NA, deadline_date = Sys.Date()) {
  mode <- match.arg(mode, c("text", "pagebuilder"))
  edjobs_navigate(chromote_session, url)
  chromote_session$Page$loadEventFired(wait_ = TRUE, timeout_ = 30)
  Sys.sleep(4)
  js <- if (mode == "text") "document.body.innerText" else "document.documentElement.outerHTML"
  content <- chromote_session$Runtime$evaluate(js)$result$value
  parse_apptegy_postings(content, url, location, mode, start, stop, skip_section, deadline_date)
}

#' Parse an Apptegy jobs page
#'
#' @param content The page's innerText (mode "text") or HTML (mode "pagebuilder").
#' @inheritParams fetch_apptegy_postings
#' @return See [fetch_apptegy_postings()].
#' @export
parse_apptegy_postings <- function(content, url, location, mode = "text",
                                   start = NA, stop = NA, skip_section = NA, deadline_date = Sys.Date()) {
  mode <- match.arg(mode, c("text", "pagebuilder"))
  start <- na_rule(start); stop <- na_rule(stop); skip_section <- na_rule(skip_section)
  text <- if (mode == "text") {
    content
  } else {
    nodes <- decode_apptegy_pagebuilder_nodes(content)
    if (is.null(nodes)) NULL else paste(apptegy_pagebuilder_lines(nodes), collapse = "\n")
  }
  rows <- if (is.null(text)) apptegy_title_rows(NULL) else apptegy_title_rows(text, start, stop, skip_section)
  if (nrow(rows) && length(deadline_date) == 1 && !is.na(deadline_date)) {
    passed <- apptegy_passed_deadline(rows, text, deadline_date)
    if (any(passed)) {
      message("Apptegy: left out ", sum(passed), " posting(s) past their own application deadline at ", url, ": ",
              paste(rows$Title[passed], collapse = "; "))
      rows <- rows[!passed, , drop = FALSE]
    }
  }
  if (nrow(rows)) rows$Pay_Line <- continue_wrapped_pay(rows$Line, text)
  title_rows_postings(rows, url, location)
}

#' Join a pay range that wraps onto the next line
#'
#' A title's line that ends partway through a pay range ("Custodian/Light Maintenance (immediate opening) - $13.52 -"
#' with "$13.82/hour DOE." on the next line, Townsend 2026-11-17) gets the page's next non-empty line appended, so
#' [extract_posted_pay()] reads the whole range and its unit. Other lines are returned as they are.
#' @param lines The title rows' own lines.
#' @param text The page text they came from.
#' @return Character, one per line: the text to read pay from.
#' @keywords internal
continue_wrapped_pay <- function(lines, text) {
  out <- lines
  dangling <- !is.na(lines) & grepl("\\$\\s?[0-9][0-9,.]*\\s*([-\u2013\u2014]|\\bto)\\s*$", lines, perl = TRUE)
  if (!any(dangling) || is.null(text)) return(out)
  L <- trimws(gsub("[\u00a0\t ]+", " ", strsplit(paste(text, collapse = "\n"), "\n")[[1]])); L <- L[nzchar(L)]
  for (i in which(dangling)) {
    j <- which(L == trimws(gsub("[\u00a0\t ]+", " ", lines[i])))
    if (length(j) && j[1] < length(L)) out[i] <- paste(trimws(lines[i]), L[j[1] + 1])
  }
  out
}

#' Which titles' own text gives an application deadline that has passed
#'
#' A title's block is its line up to the next title's line (at most 25 lines).
#' The first line in it with a deadline cue (deadline, close/closing, due,
#' until, no later than, accepted through, apply/received/submitted by)
#' followed within 60 characters by a full date with its year ("October 29,
#' 2026", "10/29/2026") is the deadline. A date without a year is no deadline,
#' and neither is any date in a block that says the job is open until filled,
#' or a first-review, priority or screening date (2026-11-17 review, item 4). Measured 2026-11-14 on every MT and WY
#' Apptegy page (228 postings at 50 districts): one passed deadline, Weston
#' County SD 7's School Maintenance Technician (closed 2026-10-29).
#' @param rows The filter's rows (`Title`, `Line`).
#' @param text The page text the rows came from.
#' @param deadline_date The run date: a deadline before it has passed.
#' @return Logical, one per row.
#' @keywords internal
apptegy_passed_deadline <- function(rows, text, deadline_date = Sys.Date()) {
  if (!nrow(rows)) return(logical(0))
  L <- trimws(gsub("[\u00a0\t ]+", " ", strsplit(paste(text, collapse = "\n"), "\n")[[1]])); L <- L[nzchar(L)]
  pos <- vapply(rows$Line, function(x) {
    j <- which(L == trimws(x)); if (!length(j)) j <- which(grepl(trimws(x), L, fixed = TRUE)); if (length(j)) j[1] else NA_integer_
  }, 1L, USE.NAMES = FALSE)
  vapply(seq_along(pos), function(k) {
    p <- pos[k]
    if (is.na(p)) return(FALSE)
    later <- pos[!is.na(pos) & pos > p]
    end <- min(length(L), p + 24, if (length(later)) min(later) - 1 else Inf)
    d <- apptegy_block_deadline(L[p:end])
    !is.na(d) && d < as.Date(deadline_date)
  }, TRUE)
}

APPTEGY_DEADLINE_CUE <- "(?i)(deadline|clos(e|es|ed|ing)|\\bdue\\b|until|no later than|accepted (through|thru)|(apply|received|submitted) by)"
APPTEGY_FULL_DATE <- paste0("(?i)((Jan(uary)?|Feb(ruary)?|Mar(ch)?|Apr(il)?|May|June?|July?|Aug(ust)?|Sep(t(ember)?)?|",
                            "Oct(ober)?|Nov(ember)?|Dec(ember)?)\\.?\\s+\\d{1,2}(st|nd|rd|th)?,?\\s+\\d{4}|",
                            "\\b\\d{1,2}/\\d{1,2}/(\\d{4}|\\d{2})\\b)")

# A posting that stays open until filled can still be applied to whatever date its text gives (2026-11-17
# review, item 4); a first-review, priority or screening date is not a closing date either.
APPTEGY_UNTIL_FILLED <- "(?i)until\\s+(the\\s+)?((position|job|vacancy)\\s+)?(is\\s+|has\\s+been\\s+)?filled"
APPTEGY_SOFT_DATE <- "(?i)(first|initial)\\s+(review|consideration|screening)|priority|review\\s+(of\\s+applications\\s+)?(will\\s+)?begins?|screening\\s+(will\\s+)?begins?"

# The first deadline date in a block of lines, or NA.
apptegy_block_deadline <- function(block) {
  if (any(grepl(APPTEGY_UNTIL_FILLED, block, perl = TRUE))) return(NA)
  for (l in block) {
    m <- regmatches(l, regexpr(paste0(APPTEGY_DEADLINE_CUE, ".{0,60}?", APPTEGY_FULL_DATE), l, perl = TRUE))
    if (!length(m) || grepl(APPTEGY_SOFT_DATE, l, perl = TRUE)) next
    ds <- regmatches(m, regexpr(APPTEGY_FULL_DATE, m, perl = TRUE))
    ds <- gsub("\\.", "", gsub("(\\d)(st|nd|rd|th)\\b", "\\1", ds, perl = TRUE))
    month <- match(tolower(substr(sub("^\\s+", "", ds), 1, 3)), tolower(month.abb))
    d <- if (!is.na(month)) {
      parts <- regmatches(ds, gregexpr("\\d+", ds))[[1]]
      as.Date(sprintf("%s-%02d-%02d", parts[2], month, as.integer(parts[1])), optional = TRUE)
    } else {
      parts <- as.integer(strsplit(ds, "/")[[1]]); y <- if (parts[3] < 100) parts[3] + 2000L else parts[3]
      as.Date(sprintf("%d-%02d-%02d", y, parts[1], parts[2]), optional = TRUE)
    }
    if (!is.na(d)) return(d)
  }
  as.Date(NA)
}

# The family routines' output from the filter's rows: Title, Location,
# Posted_Date (NA), Link (the page), and posted pay read from each title's own
# line, only when that line gave one title (a "1. Cook 2. Driver" line's pay
# belongs to no single item).
title_rows_postings <- function(rows, url, location, doc = NULL) {
  out <- data.frame(Title = rows$Title, Location = rep(location, nrow(rows)), Posted_Date = rep(NA_character_, nrow(rows)),
                    Link = title_links(rows, doc, url), stringsAsFactors = FALSE)
  if (nrow(out) == 0) return(ensure_posted_pay_columns(out))
  shared <- rows$Line %in% rows$Line[duplicated(rows$Line)]
  # A family can give the text to read pay from (`Pay_Line`: Apptegy's wrapped pay ranges); else the line itself.
  pay_line <- if ("Pay_Line" %in% names(rows)) rows$Pay_Line else rows$Line
  pay <- extract_posted_pay(ifelse(shared, NA_character_, pay_line))
  cbind(out, pay)
}

# A title's own link: the page's anchor whose text is the title or its line
# (the posting's document or page, a stable per-posting link), else the page.
title_links <- function(rows, doc, url) {
  links <- rep(url, nrow(rows))
  if (is.null(doc) || !nrow(rows)) return(links)
  a <- rvest::html_elements(doc, "a[href]")
  if (!length(a)) return(links)
  nm <- function(x) tolower(gsub("[[:space:]\u00a0]+", " ", trimws(sub("(?i)\\.(pdf|docx?)$", "", trimws(x), perl = TRUE))))
  at <- nm(gsub("\u241e", " ", rvest::html_text2(a))); href <- rvest::html_attr(a, "href")
  ok <- nzchar(at) & !is.na(href) & !grepl("^(#|javascript:|mailto:|tel:)", href)
  at <- at[ok]; href <- href[ok]
  for (i in seq_len(nrow(rows))) {
    hit <- which(at == nm(rows$Title[i]) | at == nm(rows$Line[i]))
    if (length(hit)) links[i] <- tryCatch(xml2::url_absolute(href[hit[1]], url), error = function(e) url)
  }
  links
}

# Optional per-district rule: NA for NULL, NA or "".
na_rule <- function(x) if (is.null(x) || length(x) != 1 || is.na(x) || !nzchar(trimws(x))) NA_character_ else x
