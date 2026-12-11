# Shared classification logic for the K-12 and Higher Ed job-posting
# pipelines: position, subject and faculty categories, title cleanup, posted
# pay, and placeholder detection. Moved from the MT and WY repos in phase 2
# (2026-11-11); the two states' copies were identical. Each state keeps its own
# canonicalize_k12_district() and canonicalize_he_institution() (its own name
# corrections) and its posting-identity code.

#' Decode numeric entities
#'
#' Numeric character references (&#39;, and the hex forms &#x27; / &#x2019; that
#' some boards emit) to the characters they name. The title normalizer below
#' handles the named entities one by one; this covers every numeric one. A reference to an
#' invalid code point is left as written.
#' @param x Character vector.
#' @return `x` with each valid numeric character reference replaced by its character.
#' @export
decode_numeric_entities <- function(x) {
  has <- !is.na(x) & grepl("&#(x[0-9a-fA-F]+|[0-9]+);", x, perl = TRUE)
  x[has] <- vapply(x[has], function(s) {
    m <- gregexpr("&#(x[0-9a-fA-F]+|[0-9]+);", s, perl = TRUE)
    regmatches(s, m) <- lapply(regmatches(s, m), function(e) {
      v <- gsub("^&#|;$", "", e)
      cp <- ifelse(grepl("^x", v), strtoi(substring(v, 2), 16L), strtoi(v, 10L))
      ok <- !is.na(cp) & cp > 0 & cp <= 0x10FFFF & !(cp >= 0xD800 & cp <= 0xDFFF)
      e[ok] <- vapply(cp[ok], intToUtf8, character(1))
      e
    })
    s
  }, character(1), USE.NAMES = FALSE)
  x
}

#' Fix title encoding
#'
#' A handful of scraped K-12 titles carry raw Windows-1252 bytes (e.g. an en
#' dash in a time range like "10:00 am - 2:00 pm") that aren't valid UTF-8.
#' grepl() can't validate those as UTF-8, warns "unable to translate ... to a
#' wide string", and returns NA -- which case_when() treats as "no match", so
#' the row silently falls through to "Other"/"Uncategorized" instead of being
#' classified. Re-encoding first fixes the bad bytes.
#' 
#' Unconditionally treating every title as Windows-1252 (this function's
#' original behavior) is itself a bug: it corrupts titles that are already
#' valid UTF-8 -- a genuine curly apostrophe ("Teacher's Aide") gets
#' double-decoded into mojibake ("Teacherâ€™s Aide"). Only strings that
#' actually fail a UTF-8 round-trip are repaired as CP1252; everything else
#' passes through unchanged. Stray CRs (some sources embed raw \\r) are also
#' stripped here so they don't survive into archived/displayed titles.
#' @param title Character vector of scraped titles.
#' @return A UTF-8 character vector of the same length: Windows-1252 bytes repaired, HTML entities decoded, line breaks folded, ends trimmed; NA stays NA.
#' @export
fix_title_encoding <- function(title) {
  title <- as.character(title)
  missing <- is.na(title)
  valid_utf8 <- iconv(title, from = "UTF-8", to = "UTF-8", sub = NA_character_)
  needs_cp1252_repair <- !missing & is.na(valid_utf8)

  out <- title
  out[needs_cp1252_repair] <- iconv(
    title[needs_cp1252_repair],
    from = "WINDOWS-1252",
    to = "UTF-8",
    sub = "byte"
  )
  out <- enc2utf8(out)
  # Unescape common HTML entities that appear in scraped job titles / board text
  out <- gsub("&amp;", "&", out, fixed = TRUE)
  out <- gsub("&quot;", "\"", out, fixed = TRUE)
  out <- gsub("&#39;|&apos;", "'", out, perl = TRUE)
  out <- decode_numeric_entities(out)
  out <- gsub("&lt;", "<", out, fixed = TRUE)
  out <- gsub("&gt;", ">", out, fixed = TRUE)
  out <- gsub("&nbsp;|\u00a0", " ", out, perl = TRUE)
  out <- gsub("[\r\n]+", " ", out)
  out <- trimws(out)
  out[missing] <- NA_character_
  out
}

# ---------------------------------------------------------------------------
# K-12
# ---------------------------------------------------------------------------

#' Classify k12 position
#'
#' Coarse position bucket from the raw job title. role_hint (k12_role_hint(),
#' OPI postings' descriptions) refines a few title-only misfilings; NULL or NA
#' leaves the title's bucket.
#' @param title Character vector of K-12 posting titles.
#' @param role_hint Optional character vector, one per title, from `k12_role_hint()` (OPI postings' descriptions); `NULL` or NA leaves the title's bucket.
#' @return Character vector of position buckets (Teacher, Substitute, Paraprofessional, Athletics, Support Services, Transportation, Custodial/Maintenance, Administration, Food Services, Part-Time Teacher, Activities/Extracurricular, Staff, Other).
#' @export
classify_k12_position <- function(title, role_hint = NULL) {
  title <- fix_title_encoding(title)
  # An uploaded file's name uses underscores for spaces ("Dish_Server_Cashier
  # 26 - Copy", Livingston); "_" is a word character, so \b patterns would
  # never match inside it (golden set, 2026-11-09).
  title <- gsub("_", " ", title, fixed = TRUE)
  position <- dplyr::case_when(
    # Substitute -- checked first, so every substitute posting lands here
    # whatever role it covers ("Substitute Paraprofessional", "Sub Bus Driver").
    # \bSubs?\b / "Substit", not bare "Sub" -- matched inside "Subject"/
    # "Suburban"/"Substance Abuse" otherwise. "Substit" keeps typos like
    # "Substiture"; "subs\b" keeps run-together "Kitchensubs".
    # "Sub-Varsity" is a coaching level, not a substitute (golden set).
    grepl("\\bSubs?\\b(?!-Varsity)|subs\\b|Substit", title, ignore.case = TRUE, perl = TRUE) ~ "Substitute",

    # A "Bus Paraprofessional" rides the bus: Transportation, like bus aides
    # and monitors below (2026-11-01 audit). Checked before Paraprofessional.
    # Only "Bus Para..." itself: dual roles such as "Bus Driver/Classroom
    # Paraprofessional" stay Paraprofessional.
    grepl("\\bBus\\s+Para", title, ignore.case = TRUE) ~ "Transportation",

    # Paraprofessional-related positions. Utah's boards (2026-12-01) write aides as "Classroom Assistant I PT"
    # (Jordan), "Inst Asst 2-General" (Provo), "ESP-3 Title One Assistant" / "MTSS Assistant" (Canyons),
    # "Early Literacy Staff Assistant" (Ogden), "Child Development Assistant" (San Juan).
    # \bPara, not bare "Para" -- matched inside "Preparation"/"Comparative"
    # otherwise; and not "Paradise" (Paradise Valley Elementary, Casper).
    # Utah, 2026-12-04 (Other-title rules): "Special Education Educational Assistant", "Assessment Assistant I PT"
    # and "District Tester" (test administration, like Testing Assistant), "ML Assistant (Lane 4)", "Secondary TA",
    # "Elementary Planning/PLC Assistant" (covers classes during teacher planning), "Transition Assistant",
    # "Intervener, USDB" (one-on-one aide for a deafblind student), "Ednet Classroom Facilitator" (supervises a
    # distance-learning classroom).
    grepl("\\bPara(?!dise)|Paraeducator|Teacher Assistant|Teacher'?s? Aides?\\b|Teaching Assistant|Instructional Assistant|Instructional Aide|Classroom Aide|Library Assistant|Media Assistant|Media Center Assistant|Education(al)? Assistant|Special Needs Assistant|\\bSNA\\b|\\bSPEA\\b|Testing Assistant|Assessment Assistant|District Tester|Personal Care Attendant|Classroom (Staff )?Assistant|Literacy Staff Assistant|\\bInst\\.? Asst\\b|Instruction Assistant|Title (One|I|1) Assistant|MTSS Assistant|Multilingual \\(ML\\) Assistant|\\bML Assistant|\\bTA\\b|Planning/PLC Assistant|Transition Assistant|\\bIntervener\\b|Classroom Facilitator|Preschool Assistant|Child Development Assistant|Reading Assistants?\\b|Rotation Assistant", title, ignore.case = TRUE, perl = TRUE) ~ "Paraprofessional",

    # Teaching roles whose titles also carry a word claimed by an earlier
    # non-teaching rule below: ensemble "Band/Choir Director" (Administration)
    # and "Drivers Ed" (Transportation).
    grepl("\\b(Band|Choir|Choral|Orchestra|Music)\\s+Director\\b|\\bDriver'?s?\\s*Ed(ucation)?\\b|\\bTraffic Ed",
          title, ignore.case = TRUE) ~ "Teacher",

    # Activity sponsors, advisors and coaches (FFA, FBLA, drama, speech &
    # debate, robotics, color guard, student council, the school musical):
    # season stipends, like coaching, but not athletics. Checked before
    # Support Services and Administration, which would otherwise take
    # "Musical Director" or a "Lego Robotics Coordinator". A named activity
    # counts even in a "Coach" title ("Speech and Debate Coach"); a bare
    # advisor/sponsor/club word counts only without one, so "Head Coach or
    # Sponsor" and "Volleyball Coach (Club)" stay in Athletics. Cheer stays in
    # Athletics; drama or robotics teachers stay teachers; academic, career
    # and wellness advisors are staff roles; after-school clubs are child care.
    ((grepl("Student Council|Yearbook|\\bProm\\b|Color Guard|Lego League|Knowledge Bowl|Mock Trial|Science Olympiad|\\bDebate\\b|Forensics|Speech (Coach|Assistant|Sponsor)|\\bDrama\\b|\\bMusical\\b|\\bPlay\\b.*(Director|Sponsor)|Theat(er|re) Set|Stage Crew|Robotics|\\b(FFA|FBLA|DECA|HOSA|FCCLA|BPA)\\b.*(Advis|Sponsor)|Co-Curricular Student Activities",
            title, ignore.case = TRUE) |
        (grepl("Advis[eo]r|Sponsor|\\bClub\\b", title, ignore.case = TRUE) &
           !grepl("Coach", title, ignore.case = TRUE))) &
       !grepl("Cheer|Teacher|Instructor|Academic Advis|Career|College|Financial|Wellness|Benefit|After School|Before School|Kids Club|Boys (and|&) Girls Club|Paraprofessional|\\bAides?\\b",
              title, ignore.case = TRUE)) ~ "Activities/Extracurricular",

    # Aides and monitors whose role is named by a specific bucket: coach
    # aides, kitchen/nutrition aides, bus aides and monitors. Checked before
    # Support Services, whose bare "Aide"/"Monitor" would otherwise take them.
    (grepl("\\bAid(e|es|s)?\\b", title, ignore.case = TRUE) &
       grepl("\\bCoach|Football|Basketball|Volleyball|Wrestling|Soccer|\\bSwim|\\bGolf\\b|\\bTrack\\b|Cross Country|Nordic|\\bSki\\b|Baseball|Softball|Tennis|Athletic",
             title, ignore.case = TRUE)) ~ "Athletics",
    (grepl("\\bAid(e|es|s)?\\b|Technician|Support Personnel", title, ignore.case = TRUE) &
       grepl("Food|Kitchen|Nutrition|Cafeteria|\\bSN\\b|\\bCook", title, ignore.case = TRUE)) ~ "Food Services",
    grepl("\\bBus\\b.*\\b(Aides?|Monitors?)\\b|\\b(Aides?|Monitors?)\\b.*\\bBus\\b", title, ignore.case = TRUE) ~ "Transportation",

    # Clerical jobs whose title also says "Support" ("Business Office Support
    # Clerk", "Building Secretary Support"): Staff, not Support Services
    # (keyword-conflict check, 2026-11-08).
    grepl("\\b(Secretary|Clerk)\\b.*\\bSupport\\b|\\bSupport\\s+(Secretary|Clerk)\\b", title, ignore.case = TRUE) ~ "Staff",

    # Support Services-related positions
    # Custodial interns ("Custodial Intern Program", Davis) belong with Custodial/Maintenance rather than Support Services.
    (grepl("Custodian|Custodial|Janitor", title, ignore.case = TRUE) &
       grepl("\\bIntern(ship)?s?\\b", title, ignore.case = TRUE)) ~ "Custodial/Maintenance",

    # \bIntern\b, not bare "Intern" -- matched inside "Internal Applicants Only"
    # otherwise, pulling teacher and bus-driver postings into this bucket.
    grepl("Counselor|Psychologist|Therapist|Pathologist|Occupational|Alternative Behavior Program|Audiologist|Lifeguard|Interpreter|Translator|Monitor|Safety Patrol|Social Worker|Technology Intern|Tutor|Instructional Facilitator|Resource Officer|Behavior|Occupational|\\bAides?\\b|\\bAids?\\b|Support|\\bLPN\\b|Mental Health (Specialist|Clinician|Therapist|School Navigator)|Campus (Safety|Supervision|Supervisor)|In[- ]School Suspension|\\bIntern(ship)?s?\\b|Crossing Guard|Crosswalk Guard|Noon Duty|Recess|Playground (Staff )?Assistant|Lunchroom Supervis|General Duty Assistant|\\bGDA\\b|Liaison|Advocate|Ambassador|Orientation and Mobility|\\bSLP|Speech[- ]Language|Physical Therapy|Accompanist|\\bPsych\\b|Security|Assistive Technolog",
          title, ignore.case = TRUE) ~ "Support Services",

    # Staff-related positions (checked before Teacher so clerical titles like "General Secretary - Library" land here).
    # "Administrative Assistant" is clerical, not Administration (golden set, 2026-11-07).
    grepl("Administrative (Assistant|Secretary|Clerk)|Admin\\.? Asst|Secretary|Clerk|Office Manager|Clerical|Registrar|Payroll|Human Resources|Bookkeeper|Receptionist|Accounts (Payable|Receivable)|Purchasing|Accountant|Accounting|Benefits Specialist|Business (Services|Office) Specialist|Office (Staff )?Assistant|Office Specialist|Records Assistant", title, ignore.case = TRUE) ~ "Staff",

    # Custodial/Maintenance-related positions
    grepl("Custodian|Custodial|Janitor|Maintenance|Cleaner|Snow Removal|Facility|Facilities Manager|Building Controls|Electrician|HVAC|Grounds|Lawn|Housekeep|Carpenter|Painter|Plumber|Laborer|Sweeper|Warehouse|Field Crew|Mower|Mowing",
          title, ignore.case = TRUE) ~ "Custodial/Maintenance",

    # Transportation-related positions
    # \bBus\b, not bare "Bus" -- matched inside "Business" otherwise.
    grepl("Bus Driver|Driver|Transportation|Route|\\bBus\\b|Mechanic|Bus Mechanic|Bus Monitor|Dispatch",
          title, ignore.case = TRUE) ~ "Transportation",

    # District IT and technology staff (help desk, technology specialists and
    # assistants, student tech workers). Directors and coordinators of
    # technology stay in Administration below; technology teachers stay
    # teachers.
    (grepl("Technology (Specialist|Assistant|Worker|Support|Summer|Job)|Information Technology|\\bIT\\b|Help ?Desk|Tech (Crew|Workers?)|Cyber Center|Information Systems Specialist|Data/Information Specialist|Computer (Specialist|Technician)|Application Specialist \\(SIS\\)",
           title, ignore.case = TRUE) &
       !grepl("Teacher|Instructor|Director|Coordinator", title, ignore.case = TRUE)) ~ "Support Services",

    # Technicians not already claimed by Custodial/Maintenance or Transportation
    # above; cafeteria technicians fall through to Food Services below.
    (grepl("Technician", title, ignore.case = TRUE) &
       !grepl("Food|Cook|Nutrition|Cafeteria|Dishwasher", title, ignore.case = TRUE)) ~ "Support Services",

    # Administration-related positions
    # "Dean of", not bare "Dean" -- Dean Morgan is a Casper school name.
    grepl("Principal|Director|Coordinator|\\bCoord\\b|Administrator|Supervisor|Administrative|Superintendent|Business ?Manager|\\bChief\\b|Dean of|General Counsel",
          title, ignore.case = TRUE) ~ "Administration",

    # Part-time / reduced-FTE teaching positions -- kept out of the full-FTE
    # "Teacher" bucket so they don't get counted equally with full teacher
    # postings in the subject-category trend charts.
    (grepl("Teacher|Instructor|Interventionist|English|Math|Library|\\bMedia\\b|Language Arts|Science|Educator",
           title, ignore.case = TRUE) &
       grepl(paste0("Part[- ]?Time|Half[- ]?Time|\\b1/[2-9]th\\b|", PART_FTE_RX),
             title, ignore.case = TRUE, perl = TRUE)) ~ "Part-Time Teacher",

    # Teacher-related positions
    grepl("Teacher|Instructor|Interventionist|English|Math|Library|\\bMedia\\b|Language Arts|Science|Educator",
          title, ignore.case = TRUE) ~ "Teacher",

    # School nurses and counseling roles -- checked after Staff, Administration
    # and Teacher so "Nurse Educator", "General Secretary - Counseling" and
    # "Administrative Assistant - Counseling Office" keep those buckets.
    grepl("Nurse|Counseling", title, ignore.case = TRUE) ~ "Support Services",

    # Coach-related positions
    # "Skiing" not bare "Ski" -- bare "Ski" matches inside "Life SKIlls".
    grepl("Coach|Athletic|Sports|Track|Football|Basketball|Golf|Soccer|Wrestling|Cheer|BB|Volleyball|Aquatics|Skiing|Baseball|Softball|Swim|Cross Country|Tennis|Hockey|Rodeo|Intramural",
          title, ignore.case = TRUE) ~ "Athletics",

    # Food Services-related positions
    # Word-bounded "Dish"/"Cashier" for dish-room and lunch-line jobs
    # ("Dish Server Cashier"); not bare "Server", which can be IT.
    grepl("Food|Cook|Nutrition|Cafeteria|Dishwasher|Kitchen|Lunch|Meal|Feeding|Breakfast|\\bDish(es)?\\b|\\bCashiers?\\b", title, ignore.case = TRUE) ~ "Food Services",

    # Student Teaching-related positions
    grepl("Daycare|After ?School|Head Start|Before School|Early Bird|Lights On|Child ?care", title, ignore.case = TRUE) ~ "Child Care",

    # Titles that are only a subject or grade ("Elementary Curriculum",
    # "Physics", "Art HS 7-12", "K - 12 Librarian") -- OPI Jobs for Teachers
    # publishes its subject-area field as the title -- are teaching jobs as
    # long as nothing marks them as an assistant/advisor-type role.
    (classify_k12_subject(title) != "Uncategorized" &
       !grepl("Assistant|Aide|Sponsor|Advisor|Stipend|Club|Worker|Volunteer|Student Teach|Opportunit|Activity|League|Builder|Information Systems|Business Office|Business Services|Accounting|(?<!Case )Manager|Compliance|Technologist",
              title, ignore.case = TRUE, perl = TRUE)) ~ "Teacher",

    # A title that is only a grade band ("Junior High 7-8", posted on Lodge
    # Grass's Certified tab) is a teaching job, like the subject-only titles
    # above.
    grepl("^(Junior High|Jr\\.? High|Middle School|Elementary|High School|HS)\\s+(Grades?\\s*)?(K|[0-9]{1,2})\\s*-\\s*[0-9]{1,2}$",
          trimws(title), ignore.case = TRUE) ~ "Teacher",

    # A title that is only a grade ("05 Grade", "06 Grade": Alpine SD, Utah, posted under "CERTIFIED -
    # Elementary") is a teaching job too; so is a teacher candidate pool named by level ("Secondary Candidate
    # Pool for the 2027-28 School Year", "Dual Immersion K-12 Candidate Pool ...", Canyons) (2026-12-04),
    # and so is a clinical faculty associate.
    grepl("^(0?[1-9]|1[0-2])(st|nd|rd|th)?\\s+Grade$|^(Kindergarten|K)$", trimws(title), ignore.case = TRUE) |
      grepl("^(Elementary|Secondary|Dual Immersion)\\b.*\\bCandidate Pool\\b", trimws(title), ignore.case = TRUE) |
      # Provo's "Clinical Faculty Assoc (CFA)": a teacher who mentors university student teachers.
      grepl("Clinical Faculty Assoc", title, ignore.case = TRUE) ~ "Teacher",

    # Other positions
    TRUE ~ "Other"
  )
  apply_k12_role_hint(position, role_hint)
}

#' `K12_ROLE_NOUNS`
#'
#' Role hint from a posting's description (OPI Jobs for Teachers, MT)
#' OPI's title is only its subject-area field ("Elementary Curriculum",
#' "Administrative - Other"), so the title alone misfiles some postings. On
#' 2026-11-09, 16 of 215 counted OPI postings were misfiled, each confirmed by
#' reading its description: long-term substitutes and part-time teachers
#' counted as full Teacher postings, paraeducators under "Elementary
#' Curriculum", teachers under "Administrative - Other". k12_role_hint() reads
#' the description's opening for a few unambiguous signals; NA when there is
#' none. classify_k12_position(title, role_hint) applies it only in the moves
#' listed there, so a hint can never send a posting to Administration or away
#' from a bucket the title names specifically. Identical in the MT and WY repos
#' (WY has no descriptions and never passes a hint).
#' @keywords internal
K12_ROLE_NOUNS <- c(
  "Paraprofessional" = "para-?professional|para-?educator|para educator|teacher'?s? aide|instructional aide",
  "Administration" = "principal|superintendent|director|coordinator|administrator|dean|business manager",
  "Counselor" = "counselor",
  "Teacher" = "teacher|instructor|librarian|educator")
#' K12 role hint
#' @param description Character vector of posting descriptions (OPI's detail-page text).
#' @return Character vector, one per description: Substitute, Paraprofessional, Part-Time, Teacher, Counselor or Administration (the role the opening names first), or NA when the description gives no clear signal.
#' @export
k12_role_hint <- function(description) {
  lead <- substr(gsub("\\s+", " ", fix_title_encoding(as.character(description))), 1, 250)
  lead[is.na(lead)] <- ""
  long_term_sub <- grepl("long[- ]?term sub", lead, ignore.case = TRUE)
  part_time <- grepl(paste0("part[- ]time|half[- ]time|", PART_FTE_RX), lead, ignore.case = TRUE, perl = TRUE) &
    !grepl("full[- ]time|1\\.0\\s*FTE", lead, ignore.case = TRUE)
  # The role named first in the opening.
  first <- vapply(lead, function(t) {
    # "paraprofessional support in the classroom" describes a teacher's
    # setting, not the role (Cottonwood, 2026-11-09).
    pos <- vapply(names(K12_ROLE_NOUNS), function(n) {
      tail <- if (n == "Paraprofessional") "(?!\\s+(support|staff))" else ""
      m <- regexpr(paste0("\\b(", K12_ROLE_NOUNS[[n]], ")s?\\b", tail), t, ignore.case = TRUE, perl = TRUE)
      if (m < 0) Inf else m
    }, numeric(1))
    if (all(is.infinite(pos))) NA_character_ else names(K12_ROLE_NOUNS)[which.min(pos)]
  }, character(1), USE.NAMES = FALSE)
  dplyr::case_when(
    long_term_sub ~ "Substitute",
    first %in% "Paraprofessional" ~ "Paraprofessional",
    first %in% "Teacher" & part_time ~ "Part-Time",
    first %in% c("Teacher", "Counselor", "Administration") ~ first,
    TRUE ~ NA_character_)
}
#' Apply k12 role hint
#' @param position Character vector of title-based position buckets.
#' @param role_hint Character vector from `k12_role_hint()`, or `NULL`.
#' @keywords internal
apply_k12_role_hint <- function(position, role_hint) {
  h <- if (is.null(role_hint)) rep(NA_character_, length(position)) else as.character(role_hint)
  dplyr::case_when(
    h %in% "Substitute" & position %in% c("Teacher", "Part-Time Teacher", "Paraprofessional", "Other") ~ "Substitute",
    h %in% "Paraprofessional" & position %in% c("Teacher", "Part-Time Teacher", "Administration", "Other") ~ "Paraprofessional",
    h %in% "Part-Time" & position %in% "Teacher" ~ "Part-Time Teacher",
    h %in% "Teacher" & position %in% c("Administration", "Other") ~ "Teacher",
    h %in% "Counselor" & position %in% c("Administration", "Other") ~ "Support Services",
    TRUE ~ position)
}

#' Feed titles that name no job
#'
#' OPI Jobs for Teachers' title is its category field, and these two
#' categories name no job (MT drift triage, 2026-11-22: a cook, a district
#' clerk, a band teacher and a culture teacher among them).
#' @export
FEED_GENERIC_TITLES <- c("Other", "Administrative - Other")

#' A feed posting's title, from its description when the feed's title names no job
#'
#' For a title in `generic_titles`, the job's name from the description: a
#' labeled title first ("Job Title: Band Teacher Department: ...", "POSITION:
#' CULTURE TEACHER SALARY: ..."), else the role after "looking for",
#' "seeking", "recruiting" or "accepting applications for" ("seeking a
#' dependable, motivated, and skilled Head of Maintenance to join"), with
#' leading lowercase words dropped ("Head of Maintenance"). A name that
#' classifies as "Other" ("a professional to serve as ...") is not used, nor
#' a labeled name that is only a building ("Position: HC - Davis
#' Elementary"); the phrase is tried instead.
#' Every other title, and a generic one with no usable name, is returned as
#' it is. Measured 2026-11-22 on the 18 distinct generic-titled OPI postings
#' (hand-labeled): position and subject right for 16, was 9, none made
#' worse; on 224 OPI postings with specific titles (held out), the extracted
#' name never disagreed with the title's bucket.
#' @param title Feed titles.
#' @param description The postings' descriptions.
#' @param generic_titles Titles that name no job.
#' @return Character vector, the same length as `title`.
#' @export
feed_description_title <- function(title, description, generic_titles = FEED_GENERIC_TITLES) {
  title <- as.character(title)
  stopifnot(length(description) %in% c(1L, length(title)))
  description <- rep_len(as.character(description), length(title))
  out <- title
  use <- !is.na(title) & title %in% generic_titles & !is.na(description)
  if (!any(use)) return(out)
  d <- gsub("\\s+", " ", fix_title_encoding(as.character(description[use])))
  pick <- function(rx) vapply(regmatches(d, regexec(rx, d, perl = TRUE)),
                              function(m) if (length(m) == 2) m[2] else NA_character_, character(1))
  labeled <- pick(paste0("(?i)\\b(?:job title|position title|position)\\s*:\\s*(.{3,80}?)\\s+(?:department|reports? to|",
                         "salary|location|flsa|accountable|opening date|closing date|start date|[A-Z]{4,}\\s*:)"))
  phrase <- pick(paste0("(?i)\\b(?:looking for|seeking|recruiting|accepting applications for)\\s+(?:an?\\s+)?",
                        "(?:(?:full|part|half)[- ]?(?:time)?(?:\\s+or\\s+(?:full|part|half)[- ]time)?,?\\s+)?",
                        "(?:year[- ]round\\s+)?(.{3,70}?)(?=\\s+(?:to join|to serve|to begin|to start|beginning|starting|",
                        "reports? to|for the|for our|for k|for grades|position|who|that|with|in the|at )|[.;:]|",
                        ",\\s+(?:and\\s+)?(?:who|which|that|to)\\b|$)"))
  # A labeled building ("Position: HC - Davis Elementary", OPI 2026-11) names where, not what.
  building <- !is.na(labeled) & grepl("(?i)\\b(school|elementary|middle|high|academy|campus|building)\\s*$", labeled, perl = TRUE) &
    !grepl(paste0("(?i)\\b(", paste(K12_ROLE_NOUNS, collapse = "|"), ")"), labeled, perl = TRUE)
  labeled[building] <- NA_character_
  name <- trimws(dplyr::coalesce(labeled, phrase))
  # Leading adjectives ("dedicated and compassionate Teacher"): lowercase words before a capitalized one.
  name <- sub("^(?:[a-z][\\w-]*,?\\s+)+(?=[A-Z0-9])", "", name, perl = TRUE)
  name[!is.na(name) & classify_k12_position(name) == "Other"] <- NA_character_
  out[use] <- dplyr::coalesce(name, title[use])
  out
}

#' K12 category keywords
#'
#' Fine-grained subject category, computed only for position == "Teacher" rows.
#' 
#' 2026-08-04 audit: checked real title samples against the "Uncategorized"
#' bucket (14.7\% of all Teacher postings historically). Additions below are
#' each backed by real observed titles, not speculative -- see the audit
#' notes in the project's memory/commit history for the specific samples.
#' @keywords internal
k12_category_keywords <- list(
  # Bare "CTE" / "Career and Technical" live in "CTE Teacher" below, checked
  # last, so "CTE - Agricultural Education" / "CTE - Business and Marketing" /
  # "CTE - Family and Consumer Sciences" reach their specific subject first.
  "Technical Education" = "\\b(Welding|Weld|WeldingTeacher|Automotive|Auto(?!nomy)|Woods?(?=\\s*(/|&|\\band\\b|Shop|Teacher|Instructor|Tech|Construction|Manufacturing|Products?\\b|$))|Woodworking|Industrial Arts|Industrial Tech(nology)?|Shop|Tech Ed|Technical Education|Trade and Technical|Drivers?\\s*Ed(ucation)?|Traffic Ed(ucation)?)\\b",
  "Agriculture Education" = "(\\b(Agricultur(e|al)|Ag Teacher|Ag Program|Agricultural teacher|FFA|Vo[-/]?Ag)\\b|\\(AG\\))",
  "Computer Science Education" = "\\b(Computer Science|Information Technology|\\bIT\\b|Technology Education(?! Teacher Assistant)|Technology Teacher)\\b",
  # Pre[- ]?school covers "Preschool"/"Pre-school"/"Pre school" in one
  # pattern; Head Start is a real, common federal early-childhood program
  # name that doesn't otherwise contain any of the other keywords here.
  "Early Childhood Education" = "\\b(Early Childhood|Pre\\s*[- ]?\\s*K(?!indergarten)|Pre\\s*[- ]?\\s*school|Birth to age|Ages 3-5|Head Start|Toddler|Daycare|Early Learning|\\bSACC\\b)\\b",
  "Elementary Education" = "\\b(Elementary|Kindergarten|1st|2nd|3rd|4th|5th|First|Second(?!\\s+Language)|Third|Fourth|Fifth|Grade [1-7]|[1-6](st|nd|rd|th)?\\s*/\\s*[1-6](st|nd|rd|th)?\\s+Grade|Grades?\\s*K-[1-7]|K-[1-7]\\s*Teacher|Classroom Teacher|Colony Teacher|Sixth Grade|6th Grade|Seventh Grade|7th Grade|Primary Grade|Primary Teacher)\\b",
  # "Literacy/Reading Interventionist" specifically (not bare "Interventionist"
  # or "Academic Interventionist" -- those don't name a subject and are
  # genuinely ambiguous, left as Uncategorized rather than guessed).
  "English Language Arts Education" = "(?i)\\b(English(?!\\s+as\\s+a\\s+Second\\s+Language|\\s+Second\\s+Language|\\s+Learner|\\s+Language\\s+Learner)|ELA|Language Arts(?!\\s*Coordinator)|(Literacy|Reading) Interventionist|Title\\s*(One|1|I)\\b|Reading Recovery|Literacy Teacher|Reading Teacher|Literacy Specialist|Reading and Writing|Intervention Teacher|Teacher Reading|Reading|Journalism)\\b",
  "Family and Consumer Science" = "\\b(Family\\s*(?:and|&|[-\u2013])?\\s*Consumer Sciences?|FCS|Home Economics|Culinary)\\b",
  "Language Education" = "\\b(ESL|ELL|English as a Second Language|English Learner|Bilingual|Spanish|French|Dual Language|World Languages?|Foreign Languages?|English Language Learner|(Arapaho|Arapahoe|Shoshone|Salish|Kootenai|Cree|Crow|Blackfeet|Cheyenne|Assiniboine|Lakota|Dakota|Nakoda|Gros Ventre|Ojibwe|Chippewa)\\s+(Language|Culture|Studies|Teacher|Instructor|Enhancement|Program|Immersion)|Native Language|Second Language|Indigenous Language|Culture Teacher|\\bEL Teacher\\b|\\bELL Teacher\\b|\\bESL Teacher\\b)\\b",
  "Mathematics Education" = "\\b(Mathematics|\\bMath\\b)\\b",
  "Music Education" = "\\b(Music|Orchestra|Band|Choir|Chorus|Vocal)\\b",
  "Health Science" = "(?i)\\b(Nurse Educator|Health Science(s)? Teacher|Health Science(s)?|Certified Nursing Assistant|Nursing Assistant|CNA)\\b",
  "Science Education" = "\\b(Science|Biology|Chemistry|Physics|Earth Science)\\b",
  "Social Studies Education" = "\\b(Social Studies|History|Geography|Civics|Political Science|Psychology|Sociology|\\bSS Teacher\\b)\\b",
  # Special Education was the single largest category by a wide margin
  # (3,239 -- more than the next two categories combined), so it's split
  # into two here rather than left as one monolithic bucket: program types
  # that are specifically resource-room/life-skills/functional programs,
  # vs. general/core special education. Checked in that order (more
  # specific first) since a title can plausibly contain both kinds of
  # words.
  "Special Education - Resource/Life Skills" = "\\b(Resource (Teacher|Room)|Life Skills|Affective Needs|Daily Living Skills|Special Needs|\\bPALS\\b|\\bSE - TEACHER LS\\b|\\bACP\\b|Alternative Communication(s)? Program)\\b",
  "Special Education - General" = "\\b(Special[- ]Educ[a-z]*|Special Ed\\.?\\b|SPED|Exceptional Children|Deaf|Visually Impaired|Autism|\\bASD\\b|\\bSE - TEACHER\\b|\\bSE TEACHER\\b|\\bSp\\.?\\s*Ed\\b|Disabilities Educator)\\b",
  "Physical Education" = "(?i)\\b(Physical Education|P\\.?E\\.?|PE\\s*/\\s*Health|Health\\s*/\\s*PE|Health and Physical Education|Phys\\.?\\s*Ed\\.?|Physical Ed|Health Enhancement|Water Safety|Pickleball|Yoga|Aquatics|Lifeguard Instructor)\\b",
  "Business and Economics" = "\\b(Business|Economics|Econ|Financial Literacy)\\b",
  # "Guest Teacher" is a common euphemism for substitute teacher used by
  # some districts/staffing agencies (e.g. Kelly Education), not a distinct
  # role.
  "Substitute Teaching" = "(?i)\\b(Substitute Teacher|Sub Teacher|Guest Teacher(s)?)\\b",
  "Virtual Education" = "\\b(Virtual|Remote|Online)\\b",
  "Art Teacher" = "\\b(Art Teacher|\\bArt\\b|Visual Art|Performing Arts|Photography|Pottery|Sculpture|Drawing|Ceramics|Theater|Theatre|Drama)\\b",
  "STEM Teacher" = "\\b(STEM|STEAM|Robotics)\\b",
  # JROTC/military-science instructors fold into CTE, matching how many
  # state frameworks classify JROTC.
  "CTE Teacher" = "\\b(Career and Technic(i)?al|CTE|CTE Teacher|JROTC|ROTC|Military Instructor|Aviation Teacher)\\b",
  "Library Media" = "\\b(Library|Librarian|Media Specialist|Library Media)\\b",
  "Gifted and Talented" = "\\b(Gifted|Talented|GATE|Advanced Learning)\\b"
)

#' Classify k12 subject
#' @param title Character vector of K-12 posting titles.
#' @return Character vector of teaching subject categories (the names of `k12_category_keywords`), "Uncategorized" where none matches.
#' @export
classify_k12_subject <- function(title) {
  title <- fix_title_encoding(title)
  kw <- k12_category_keywords
  dplyr::case_when(
    stringr::str_detect(title, stringr::regex(kw[["Special Education - Resource/Life Skills"]], ignore_case = TRUE)) ~ "Special Education - Resource/Life Skills",
    stringr::str_detect(title, stringr::regex(kw[["Special Education - General"]], ignore_case = TRUE)) ~ "Special Education - General",
    stringr::str_detect(title, stringr::regex(kw[["Technical Education"]], ignore_case = TRUE)) ~ "Technical Education",
    stringr::str_detect(title, stringr::regex(kw[["Agriculture Education"]], ignore_case = TRUE)) ~ "Agriculture Education",
    stringr::str_detect(title, stringr::regex(kw[["Computer Science Education"]], ignore_case = TRUE)) ~ "Computer Science Education",
    stringr::str_detect(title, stringr::regex(kw[["Early Childhood Education"]], ignore_case = TRUE)) ~ "Early Childhood Education",
    stringr::str_detect(title, stringr::regex(kw[["Elementary Education"]], ignore_case = TRUE)) ~ "Elementary Education",
    # "Title I Math Teacher": Title I funds the post; the subject is math (2026-11-17 review).
    stringr::str_detect(title, stringr::regex("\\bTitle\\s*(One|1|I)\\b", ignore_case = TRUE)) &
      stringr::str_detect(title, stringr::regex(kw[["Mathematics Education"]], ignore_case = TRUE)) &
      !stringr::str_detect(title, stringr::regex("Reading|Literacy|\\bELA\\b|English|Language Arts", ignore_case = TRUE)) ~ "Mathematics Education",
    stringr::str_detect(title, stringr::regex(kw[["English Language Arts Education"]], ignore_case = TRUE)) ~ "English Language Arts Education",
    stringr::str_detect(title, stringr::regex(kw[["Family and Consumer Science"]], ignore_case = TRUE)) ~ "Family and Consumer Science",
    stringr::str_detect(title, stringr::regex(kw[["Language Education"]], ignore_case = TRUE)) ~ "Language Education",
    stringr::str_detect(title, stringr::regex(kw[["Mathematics Education"]], ignore_case = TRUE)) ~ "Mathematics Education",
    stringr::str_detect(title, stringr::regex(kw[["Music Education"]], ignore_case = TRUE)) ~ "Music Education",
    stringr::str_detect(title, stringr::regex(kw[["Physical Education"]], ignore_case = TRUE)) ~ "Physical Education",
    stringr::str_detect(title, stringr::regex(kw[["Health Science"]], ignore_case = TRUE)) ~ "Health Science",
    stringr::str_detect(title, stringr::regex(kw[["Science Education"]], ignore_case = TRUE)) ~ "Science Education",
    stringr::str_detect(title, stringr::regex(kw[["Social Studies Education"]], ignore_case = TRUE)) ~ "Social Studies Education",
    stringr::str_detect(title, stringr::regex(kw[["Business and Economics"]], ignore_case = TRUE)) ~ "Business and Economics",
    stringr::str_detect(title, stringr::regex(kw[["Substitute Teaching"]], ignore_case = TRUE)) ~ "Substitute Teaching",
    stringr::str_detect(title, stringr::regex(kw[["Virtual Education"]], ignore_case = TRUE)) ~ "Virtual Education",
    stringr::str_detect(title, stringr::regex(kw[["Art Teacher"]], ignore_case = TRUE)) ~ "Art Teacher",
    stringr::str_detect(title, stringr::regex(kw[["STEM Teacher"]], ignore_case = TRUE)) ~ "STEM Teacher",
    stringr::str_detect(title, stringr::regex(kw[["CTE Teacher"]], ignore_case = TRUE)) ~ "CTE Teacher",
    stringr::str_detect(title, stringr::regex(kw[["Library Media"]], ignore_case = TRUE)) ~ "Library Media",
    stringr::str_detect(title, stringr::regex(kw[["Gifted and Talented"]], ignore_case = TRUE)) ~ "Gifted and Talented",
    TRUE ~ "Uncategorized"
  )
}

#' Classify k12 broad category
#'
#' 2026-08-04 audit: rebalanced two oversized, artificially-merged buckets --
#' "STEM" (Math + Science + generic STEM Teacher combined, 1,506 postings)
#' splits into real Math/Science departments; "CTE" (7 unrelated subjects
#' combined, 772 postings) splits into a trades/agriculture/technical group
#' and a business/family-and-health-sciences group. Special Education's own
#' split happens earlier, at the subject-category level (see
#' k12_category_keywords above), and passes through unchanged here.
#' @param category Character vector of subject categories from `classify_k12_subject()`.
#' @return Character vector of broad subject groups (Elementary, Math, Science, Special Education - General, ...); "Other" for anything unmapped.
#' @export
classify_k12_broad_category <- function(category) {
  dplyr::case_when(
    category == "Agriculture Education" ~ "CTE - Trades, Ag & Technical",
    category == "Art Teacher" ~ "Art",
    category == "Business and Economics" ~ "CTE - Business & Family Sciences",
    category == "Computer Science Education" ~ "CTE - Business & Family Sciences",
    category == "Early Childhood Education" ~ "Early Childhood",
    category == "Elementary Education" ~ "Elementary",
    category == "English Language Arts Education" ~ "English Language Arts Secondary",
    category == "Family and Consumer Science" ~ "CTE - Business & Family Sciences",
    category == "Health Science" ~ "CTE - Business & Family Sciences",
    category == "Language Education" ~ "Language",
    category == "Mathematics Education" ~ "Math",
    category == "Music Education" ~ "Music",
    category == "Physical Education" ~ "Physical Education",
    category == "STEM Teacher" ~ "Science",
    category == "Science Education" ~ "Science",
    category == "Social Studies Education" ~ "Secondary Social Studies",
    category == "Special Education - General" ~ "Special Education - General",
    category == "Special Education - Resource/Life Skills" ~ "Special Education - Resource/Life Skills",
    category == "Technical Education" ~ "CTE - Trades, Ag & Technical",
    category == "CTE Teacher" ~ "CTE - Trades, Ag & Technical",
    category == "Uncategorized" ~ "Other",
    category == "Virtual Education" ~ "Other",
    category == "Library Media" ~ "Library Media",
    category == "Gifted and Talented" ~ "Gifted and Talented",
    TRUE ~ "Other"
  )
}




#' Is placeholder posting
#'
#' Board entries that are not job openings: account-creation templates,
#' "future/sample position" placeholders, student-teaching notices, volunteer applications, general
#' application forms, postings marked "\[Internal\]" (current employees only), a draft
#' titled just "test", and a scraped table header ("Job Title"). Dropped before any count, in both the
#' weekly pipeline and the rebuild-from-archive scripts. Standing applicant
#' pools (e.g. "Applicant Pool - Substitute Teacher") are real, ongoing
#' postings and are kept.
#' @param title Character vector of board entry titles.
#' @return Logical vector: TRUE for an entry that isn't a job opening; FALSE for NA.
#' @export
is_placeholder_posting <- function(title) {
  t <- trimws(as.character(title))
  !is.na(t) & grepl(
    paste0("^(Sample|Future) (Certified|Classified) Positions?$|",
           "Use This Template to Create An Account|",
           "^Student Teaching Opportunit|",
           "^Extra-Curricular Positions for|",
           "^No (open |current )?(positions|openings|vacancies)|^None at this time$|",
           "^Volunteers?$|",
           # A sign-up form for unpaid volunteers, one per school (Utah's Jordan SD: 68 of 153 board entries,
           # 2026-12-01: "2026-2027 Volunteer Application - Copper Hills High"). Stipend roles stay.
           "\\bVolunteer\\s+Applications?\\b|",
           # A general application form, not an opening (Sevier, 2026-12-01; the Red Rover reader drops its own).
           # "General Application" (American Preparatory Academy, Utah, 2026-12-04) is the same kind of form.
           "^(Generic\\s+)?(Classified|Certified|Licensed)\\s+Application$|^General\\s+Application$|",
           # Marked open to current employees only: an outside candidate can't apply (Weber SD's SchoolSpring titles).
           "\\[Internal\\]|",
           "^No Jobs|H-?1 ?B Hiring Notification|",
           # A draft left live on the board (Box Elder, MT, AppliTrack `boxelder`, 2026-12-08: "test", posted 11/19).
           # Whole title only: "Test Preparation Teacher" is a job. 0 such titles in MT/WY/Utah CSVs on 2026-12-08.
           "^test$|",
           "^Job Title$"),
    t, ignore.case = TRUE
  )
}

# ---------------------------------------------------------------------------
# Posted pay
# ---------------------------------------------------------------------------

#' Part-time FTE pattern
#'
#' A fraction of a full-time post written as an FTE: ".5 FTE", "0.5 FTE", "0.50 FTE", ".75 FTE" (any nonzero
#' decimal under 1, up to three digits), but not "1.0 FTE" or "10.5 FTE". Perl regex (2026-11-17 review: ".5 FTE",
#' "0.50 FTE" and "0.75 FTE" titles stayed full Teacher).
#' @keywords internal
PART_FTE_RX <- "(?<![\\w.])0?\\.(?!0+\\b)\\d{1,3}\\s*FTE\\b"

#' Why a posting is not counted as a full-time job
#'
#' The reason a posting is clearly not a regular full-time job, from its title and classified type, or `NA` when
#' nothing marks it. Sources never confirm full-time, so `NA` means "not marked", not "full-time". Reasons, first
#' match wins:
#' * `"substitute"`: K-12 position Substitute; a college title naming a substitute.
#' * `"extra duty"`: K-12 Athletics or Activities/Extracurricular, a title naming a stipend or extracurricular
#'   positions.
#' * `"part-time"`: K-12 Part-Time Teacher or an OPI part-time role hint; college Adjunct/Part-Time Faculty; any
#'   title saying part-time, half-time, PT, 1/2 time, a fraction of an FTE (".5 FTE", "(.33)"), on-call, under 30
#'   hours a week, under 6 hours a day or under 5 days a week. A title that also says full-time ("Night Custodian -
#'   Full-time or Part Time") is not marked: a candidate can apply for the full-time job.
#' * `"student job"`: college Student Positions; K-12 jobs for students ("Student Sweeper", "Lifeguard - HS
#'   Student", "Student Worker").
#' * `"temporary or seasonal"`: college Temporary Position; a title saying temporary, temp, seasonal or summer.
#'
#' Measured 2026-11-18 on every archived MT and WY title, K-12 and college (Jobs_Dash_repos claude-notes
#' `2026-11-18_not-full-time/`). Applicant pools are not a reason: a pool title says nothing about the schedule
#' ("Custodian I - Full Time (Applicant Pool)"), and `\bpool\b` also names swimming-pool jobs ("Pool Lifeguard").
#' A stipend pay unit is not one either: OPI teacher postings that mention a signing stipend carry it.
#' @param title Posting titles.
#' @param k12_position K-12 position ([classify_k12_position()]), or NULL for college postings.
#' @param he_job_type College job type ([classify_he_job_type()]), or NULL for K-12 postings.
#' @param role_hint OPI role hint ([k12_role_hint()]), or NULL.
#' @return A character vector of reasons, `NA` where nothing marks the posting.
#' @export
classify_work_schedule <- function(title, k12_position = NULL, he_job_type = NULL, role_hint = NULL) {
  title <- fix_title_encoding(as.character(title))
  title[is.na(title)] <- ""
  n <- length(title)
  pos <- if (is.null(k12_position)) rep(NA_character_, n) else as.character(k12_position)
  het <- if (is.null(he_job_type)) rep(NA_character_, n) else as.character(he_job_type)
  rh <- if (is.null(role_hint)) rep(NA_character_, n) else as.character(role_hint)
  college <- is.null(k12_position)
  has <- function(rx) grepl(rx, title, ignore.case = TRUE, perl = TRUE)
  full_time <- has("full\\s*[- ]?\\s*time|\\b1(\\.0+)?\\s*FTE\\b") | split_full_time(title)
  part_time <- has(paste0(
    "part\\s*[- ]?\\s*time|half\\s*[- ]?\\s*time|\\bPT\\b|\\b1/[2-9]\\s*[- ]?\\s*time\\b|\\b1/[2-9]th\\b|on[- ]call|",
    PART_FTE_RX, "|", WORK_SCHEDULE_BARE_FTE_RX)) | short_schedule(title)
  dplyr::case_when(
    pos %in% "Substitute" | (college & has("\\bsub(stitute)?s?\\b")) ~ "substitute",
    pos %in% c("Athletics", "Activities/Extracurricular") | has("stipend|extra[- ]?curricular positions") ~
      "extra duty",
    pos %in% "Part-Time Teacher" | rh %in% "Part-Time" | het %in% "Adjunct/Part-Time Faculty" |
      (part_time & !full_time) ~ "part-time",
    het %in% "Student Positions" |
      (!college & has("^\\s*student\\s+(sweeper|custodian|worker|store)|[-(\u2013]\\s*(HS\\s+|high school\\s+)?students?\\s*\\)?\\s*$")) ~
      "student job",
    het %in% "Temporary Position" | has("\\btemporary\\b|\\btemp\\b|seasonal|(?<!after school and )\\bsummer\\b") ~
      "temporary or seasonal",
    TRUE ~ NA_character_)
}

# One job split into FTE fractions that add up to a whole post: "0.6 Custodian/0.4 Assistant Cook", "Primary .5 Sped
# Paraprofessional/.5 Academic Coach".
split_full_time <- function(title) {
  vapply(regmatches(title, gregexpr(FTE_FRACTION_RX, title, perl = TRUE)), function(f) {
    f <- as.numeric(f)
    length(f) >= 2 && sum(f) >= 0.99
  }, logical(1))
}

#' Open postings per run, all and not marked
#'
#' One row per group and run date: `n`, every posting, and `n_not_marked`, the postings [classify_work_schedule()]
#' does not mark. Group by job type for the Home page's job-type tables ([jobtype_run_totals()]), or by district or
#' institution for the top district/college tables, so their sparklines count on the same basis as the table. The
#' pipeline appends one run's rows to the accumulated totals files and the archive rebuilds build every run's with
#' the same call. A group with no postings on a run has no row.
#' @param df One or more runs' postings, with `Archive_Date`, the group, type and title columns (K-12 rows may carry
#'   `Role_Hint`).
#' @param by The column to group by (`District`, `Institution`, or the type column itself). Kept under its own name.
#' @param type_col The job-type column the classifier reads: K-12 `position`, college `Job_Type`
#'   ([classify_he_job_type()]).
#' @param title_col The title column.
#' @param sector `"k12"` or `"college"`.
#' @param id_col Count distinct values of this column (MT K-12 counts `Posting_ID`, as its district totals do), or
#'   NULL to count rows.
#' @return A data frame: the `by` column, `Archive_Date`, `n`, `n_not_marked`.
#' @export
posting_run_totals <- function(df, by, type_col, title_col, sector = c("k12", "college"), id_col = NULL) {
  sector <- match.arg(sector)
  stopifnot(by %in% names(df), type_col %in% names(df), title_col %in% names(df), "Archive_Date" %in% names(df))
  type <- as.character(df[[type_col]])
  why <- if (sector == "k12") {
    classify_work_schedule(df[[title_col]], k12_position = type,
                           role_hint = if ("Role_Hint" %in% names(df)) df$Role_Hint else NULL)
  } else {
    classify_work_schedule(df[[title_col]], he_job_type = type)
  }
  d <- data.frame(.group = df[[by]], Archive_Date = df$Archive_Date,
                  id = if (is.null(id_col)) seq_len(nrow(df)) else df[[id_col]], unmarked = is.na(why),
                  stringsAsFactors = FALSE)
  out <- d %>%
    dplyr::group_by(.group, Archive_Date) %>%
    dplyr::summarize(n = dplyr::n_distinct(id), n_not_marked = dplyr::n_distinct(id[unmarked]), .groups = "drop") %>%
    as.data.frame()
  names(out)[1] <- by
  out
}

#' Open postings per run by job type
#'
#' [posting_run_totals()] grouped by the job type itself, with the type column named `Job_Type`: the rows of
#' `k12_jobtype_weekly_totals.csv` / `he_jobtype_weekly_totals.csv`.
#' @inheritParams posting_run_totals
#' @return A data frame: `Job_Type`, `Archive_Date`, `n`, `n_not_marked`.
#' @export
jobtype_run_totals <- function(df, type_col, title_col, sector = c("k12", "college"), id_col = NULL) {
  out <- posting_run_totals(df, by = type_col, type_col = type_col, title_col = title_col, sector = sector,
                            id_col = id_col)
  names(out)[1] <- "Job_Type"
  out
}

#' @rdname classify_work_schedule
WORK_SCHEDULE_REASONS <- c("substitute", "extra duty", "part-time", "student job", "temporary or seasonal")

# A fraction of an FTE written without "FTE": "Foreign Language Teacher (.33)", ".5 Paraprofessional Position". Not
# a price or a frequency ("$16.50/hr", "88.1 Radio").
FTE_FRACTION_RX <- "(?<![\\w.$])0?\\.[1-9]\\d?(?![\\d.%])"
WORK_SCHEDULE_BARE_FTE_RX <- paste0(FTE_FRACTION_RX, "(?!\\s*(hrs?|hours|/))")

# Fewer than 30 hours a week, 6 hours a day or 5 days a week, stated in the title ("20 hrs/week", "2 hours per day",
# "2 Days/Week"). "Up to 32 hours per week" is not short.
short_schedule <- function(title) {
  m <- regmatches(title, regexec(
    "(?i)\\b(\\d{1,2}(?:\\.\\d+)?)\\s*(hours|hrs?|days?)\\.?\\s*(?:per|/|a|each)\\s*(week|wk|day)\\b", title,
    perl = TRUE))
  vapply(m, function(x) {
    if (length(x) < 4) return(FALSE)
    k <- as.numeric(x[2]); unit <- tolower(x[3]); per <- tolower(x[4])
    if (grepl("^day", unit)) return(per %in% c("week", "wk") && k < 5)
    if (per %in% c("week", "wk")) k < 30 else k < 6
  }, logical(1))
}

#' Extract posted pay
#'
#' Pulls the advertised pay out of a posting's free text: the amount (or
#' range), its unit, and the snippet it came from, so every figure can be
#' traced back to the posting's own words. Returns one row per input text;
#' all-NA when the posting states no dollar amount. Amounts tied to bonuses,
#' fees, reimbursements or benefits are ignored, and an amount preceded by a
#' pay word ("Salary:", "Wage", "Stipend") wins over an earlier bare one.
#' @param text Character vector of posting text (a title, a pay field or a description).
#' @return Data frame with one row per element of `text` and columns `Pay_Min`, `Pay_Max` (numeric), `Pay_Unit` and `Pay_Text`; all NA where no dollar amount is stated.
#' @export
extract_posted_pay <- function(text) {
  n <- length(text)
  out <- data.frame(Pay_Min = rep(NA_real_, n), Pay_Max = NA_real_,
                    Pay_Unit = NA_character_, Pay_Text = NA_character_,
                    stringsAsFactors = FALSE)
  # "\\*{0,2}" tolerates footnote marks ("$20.60* - $21.95*/hr").
  # Up to three decimals: Montana University System classified rates are
  # posted to the tenth of a cent ("$17.820 to $22.00 hourly").
  amount <- "\\$\\s?((?:\\d{1,3}(?:,\\d{3})+|\\d+)(?:\\.\\d{1,3})?)\\s?([kK](?![a-z]))?\\*{0,2}"
  # A range may repeat the unit after its low end ("$23.684/hr - $29.604/hr"), and an hourly one may say "up to"
  # after it ("$16.50 per hour, up to $19.00"; only after an hourly unit, so "$45,000, up to $3,000 signing bonus"
  # stays two amounts, and "$14 per hour, up to 32 hours" one). "$16.97 per hour to $20.04 per hour" (Bigfork,
  # 2026-11-25) is a range too: only "to", and only an hourly-sized dollar amount after it, so "$15 per hour to 40
  # hours" and "$15 per hour - $2,000 signing bonus" stay $15.
  pattern <- paste0(amount, "(?:(?:\\s?/\\s?(?:hr|hour)|\\s?per\\s?(?:hr|hour)(?=\\s+to\\s*\\$\\s?\\d{1,3}(?![\\d,]))|\\s?(?:/|per)\\s?(?:hr|hour)\\s*,?\\s*up(?=\\s+to\\s*\\$))?\\s*(?:-|\u2013|\u2014|to)(?:\\s+(?:a\\s+)?max(?:imum)?(?:\\s+of)?)?\\s*\\$?\\s?((?:\\d{1,3}(?:,\\d{3})+|\\d+)(?:\\.\\d{1,3})?)\\s?([kK](?![a-z]))?\\*{0,2})?")
  to_num <- function(x, k) {
    v <- suppressWarnings(as.numeric(gsub(",", "", x)))
    ifelse(!is.na(k) & nzchar(k), v * 1000, v)
  }
  for (i in seq_len(n)) {
    t <- text[i]
    if (is.na(t) || !grepl("$", t, fixed = TRUE)) next
    t <- gsub("[[:space:]\u00a0]+", " ", t)
    # Boards that drop the line break after a field run the unit into the
    # next label ("PAY RATE: $145/dayBENEFITS: None", "$146.09 per dayIf you").
    t <- gsub("\\b(hourly|hour|hr|daily|day|monthly|month|yearly|year|yr|annually|annual|annum)(?=[A-Z])", "\\1 ", t, perl = TRUE)
    # And an amount into the next number: Carbon 1's "Hourly Rate: $18.85-$23.8512 month work year" (the only amount
    # with 4+ decimals in either state's archives, 2026-11-20) read as $23.851 a month. Cents end after two digits;
    # the "; " keeps the stray "12" from making "month" the amount's unit.
    t <- gsub("(\\$\\s?\\d[0-9,]*\\.\\d{2})(\\d{2,})", "\\1; \\2", t, perl = TRUE)
    m <- gregexpr(pattern, t, perl = TRUE)[[1]]
    if (m[1] == -1) next
    bare_field <- grepl("^\\s*\\$\\s?[0-9][0-9,]*(\\.[0-9]+)?\\s*((-|\u2013|\u2014|to)\\s*\\$?\\s?[0-9][0-9,]*(\\.[0-9]+)?)?\\s*$", t)
    starts <- as.integer(m); lens <- attr(m, "match.length")
    cs <- attr(m, "capture.start"); cl <- attr(m, "capture.length")
    best <- NULL; best_score <- -Inf; skipped_end <- NA_integer_; chain_end <- NA_integer_
    for (j in seq_along(starts)) {
      # A pay grade's low-mid-high steps ("Salary Grade: 13A ($100,323-$125,404-$150,812)/yr", St. Labre's
      # Trakstar board, 2026-11-23): the range runs from the first amount to the last, not the first two. The
      # third amount's own match is part of the range, not an amount of its own. Only a rising chain whose top is at
      # most twice the middle is a pay grade: "$20 - $25 - $3,000 signing bonus" stays $20-$25.
      if (!is.na(chain_end) && starts[j] <= chain_end) next
      third <- NA_real_
      if (cl[j, 3] > 0) {
        tail_txt <- substr(t, starts[j] + lens[j], starts[j] + lens[j] + 25)
        tm <- regmatches(tail_txt, regexec("^\\s*(?:-|\u2013|\u2014)\\s*\\$\\s?((?:\\d{1,3}(?:,\\d{3})+|\\d+)(?:\\.\\d{1,3})?)\\*{0,2}",
                                           tail_txt, perl = TRUE))[[1]]
        mid <- to_num(substr(t, cs[j, 3], cs[j, 3] + cl[j, 3] - 1), NA)
        if (length(tm) == 2 && !is.na(mid) && cl[j, 4] == 0 && !is.na(to_num(tm[2], NA)) && to_num(tm[2], NA) > mid &&
            to_num(tm[2], NA) <= 2 * mid) {
          third <- to_num(tm[2], NA)
          lens[j] <- lens[j] + nchar(tm[1])
          chain_end <- starts[j] + lens[j] - 1
        }
      }
      before <- tolower(substr(t, max(1, starts[j] - 60), starts[j] - 1))
      after <- tolower(substr(t, starts[j] + lens[j], starts[j] + lens[j] + 45))
      near_before <- substr(before, max(1, nchar(before) - 30), nchar(before))
      # Only the amount's own sentence decides whether it's a bonus/fee, so a
      # "signing bonus." just before "Starting salary: $X" doesn't veto $X.
      # Pay words may sit before a semicolon: in "Hourly rate per Classified Salary Schedule, Lane 3/Step 0; $21.16"
      # (Browning 2026-11-17) they are the amount's own. Only the pay-word checks look past it; a bonus word before a
      # semicolon ("Hiring bonus available; $18/hour") still doesn't veto the amount.
      pay_words_before <- sub("^.*\\$\\s?\\d[0-9,.]*[kK]?", "", sub("^.*[.!]\\s", "", near_before))
      near_before <- sub("^.*[.;!]\\s", "", near_before)
      # Nor does an earlier amount's own wording: in "Signing bonus $1,000,
      # $42,000 annual salary" the bonus word belongs to $1,000.
      near_before <- sub("^.*\\$\\s?\\d[0-9,.]*[kK]?", "", near_before)
      # The words right after the amount count only up to the next amount ("$43,200-76,995 + $2,000 Signing Bonus":
      # "signing" is the $2,000's), and not at all when a pay word leads it ("Base Salary: $41,615 Full family
      # insurance"): the benefit words then describe what comes with the salary (2026-11-17 review, bug 3).
      own_after <- sub("\\$.*$", "", substr(after, 1, 25))
      if (grepl("salary|wage|\\bpay\\b|\\brate\\b|compensation", near_before)) own_after <- ""
      not_pay <- grepl("bonus|fee|\\bcosts?\\b|reimburs|insurance|retire|deductible|allowance|incentive|signing|relocation|tuition|premium|contribut|match|donat|scholarship|award|grant of|differential|repayment|forgiveness|\\bloan|assistance", paste(near_before, own_after)) ||
        # "up to $3,000 of loan repayment": a ceiling on a benefit, not pay --
        # unless a pay word leads it ("Salary: up to $60,000").
        (grepl("up to\\s*$", near_before) && !grepl("salary|wage|pay|rate|compensation", near_before)) ||
        # An amount said to go toward something else ("$800/month toward
        # health, dental and vision", "$200 monthly for housing").
        # Also money paid into a benefit ("$11,446 into a flex benefits package").
        grepl("^[^.;]{0,15}\\b(for|toward|towards|into)\\b[^.;]{0,12}(housing|rent|utilit|health|dental|vision|medical|insurance|benefit)", after) ||
        # A benefits package's stated value ("Benefits at FVCC (Worth ~$25K)")
        # isn't pay. Only value wording counts, so "benefits eligible, $45,000"
        # and "$52,000 plus benefits" are still read as pay.
        grepl("\\bworth\\b|valued at|benefits? (package )?value", near_before) ||
        # District housing offered with the job ("3 houses and 7 apartments
        # starting at $350 per month") is a cost, not pay.
        grepl("apartment|housing|\\bhouses?\\b|\\brent\\b|\\brental|\\blease|teacherage|utilities", near_before) ||
        # An amount in millions or billions ("access to proceeds from the $1M Jessie Bierman endowment", UM's
        # Interfolio, 2026-11-21) is a fund or a grant, never one person's pay; "$1M" was read as $1.
        grepl("^\\s?(m|mm|mil|million|billion|bn?)(?![a-z-])", after, perl = TRUE)
      # An amount continuing a list that starts with a skipped one ("Loan
      # Assistance of up to $3,000, $4,000 & $5,000") is skipped with it,
      # unless it carries its own pay unit ("bonus $1,000, $42,000 annual salary").
      chained <- !is.na(skipped_end) && grepl("^\\s*(,|&|and|or)?\\s*$", substr(t, skipped_end + 1, starts[j] - 1)) &&
        !grepl("^[^a-z]{0,3}(/|per|an|a)?\\s*(hour|hr\\b|day\\b|daily|month|year|yr\\b|annual|salary|wage)", after)
      if (not_pay || chained) {
        skipped_end <- starts[j] + lens[j] - 1
        next
      }
      cap <- function(k) if (cl[j, k] > 0) substr(t, cs[j, k], cs[j, k] + cl[j, k] - 1) else NA_character_
      lo <- to_num(cap(1), cap(2)); hi <- if (!is.na(cap(3))) to_num(cap(3), cap(4)) else lo
      if (!is.na(third)) hi <- third
      # A high end written without "$" that is below the low end isn't one: Missoula County's "$24.00/hour - 2/hour
      # minimum" (a two-hour minimum shift, 2026-11-19) read as $2-$24 an hour and was blanked as implausible.
      if (!is.na(cap(3)) && !is.na(hi) && hi < lo &&
          !grepl("$", substr(t, cs[j, 1] + cl[j, 1], cs[j, 3] - 1), fixed = TRUE)) hi <- lo
      # "$42-48K": the K after the high end covers the low end too.
      if (!is.na(cap(4)) && is.na(cap(2)) && !is.na(lo) && lo < 1000 && lo * 1000 <= hi) lo <- lo * 1000
      # "$45.000": a thousands separator written as a period (a salary), not $45 with three decimals, unless an
      # hourly unit follows. Montana University System hourly rates keep real tenths of a cent ("$17.820").
      thou <- function(x) !is.na(x) && grepl("^\\d{2,3}\\.000$", x)
      if (!grepl("^[^a-z]{0,3}(/|per|an|a)?\\s*(hour|hr\\b)|^[^a-z]{0,3}hourly", after)) {
        if (thou(cap(1)) && is.na(cap(2))) lo <- lo * 1000
        if (thou(cap(3)) && is.na(cap(4))) hi <- hi * 1000
        if (is.na(cap(3))) hi <- lo
      }
      # "$0.00" is a board's blank pay field (NEOGOV prints "Adjunct - $0.00
      # Hourly" when none is entered), not a wage.
      if (is.na(lo) || max(lo, hi, na.rm = TRUE) <= 0) next
      unit <- dplyr::case_when(
        grepl("^[^a-z]{0,3}(/|per|an|a)?\\s*(hour|hr\\b)|^[^a-z]{0,3}(/|per)\\s*h\\b|^[^a-z]{0,3}hourly", after) ~ "hour",
        grepl("^[^a-z]{0,3}(/|per|a)?\\s*((whole|half|full) )?(day\\b|daily)|^[^a-z]{0,3}per diem", after) |
          grepl("daily rate[^.]{0,60}$", before) |
          # The unit before the amount: Melstone's "Full day/$100 and 1/2 day/$50" (2026-11-17). Only a full/half day
          # right before the slash, so stipend tiers like "days worked/month = $100" don't match.
          grepl("\\b(full|half|1/2|whole) day\\s*/\\s*$", before) ~ "day",
        grepl("^[^a-z]{0,3}(/|per|a)?\\s*(month|mo\\b)|^[^a-z]{0,3}monthly", after) ~ "month",
        grepl("^[^a-z]{0,3}(/|per|a)?\\s*(year|yr\\b|annum)|^[^a-z]{0,3}annual", after) ~ "year",
        grepl("^[^a-z]{0,3}(/|per|a)?\\s*(1\\s+)?(semester\\s+)?credit", after) ~ "credit hour",
        grepl("^[^a-z]{0,3}(/|per|a)?\\s*(season|unit|event|game|stipend)", after) |
          grepl("stipend[^.$]{0,20}$", before) ~ "stipend",
        grepl("hourly[^.$]{0,25}$|hour(ly)? (rate|wage)[^.$]{0,15}$|per hour[^.$]{0,10}$", before) ~ "hour",
        grepl("(annual|yearly) (salary|pay)[^.$]{0,20}$", before) ~ "year",
        hi >= 15000 ~ "year",
        # No unit next to the amount: infer one only when the rest of the
        # posting backs it up -- a classified pay-grade figure ("Salary:
        # SEC-II, $22.45") in a posting that describes hours per day/week is
        # hourly; a few-thousand-dollar amount on a coaching/advisor posting
        # is a season stipend.
        hi >= 7 & hi <= 100 & grepl("\\bhours?\\b|\\bhrs?\\b", tolower(t)) ~ "hour",
        hi >= 250 & hi < 15000 & grepl("coach|advisor|sponsor|stipend|season|extra[- ]?duty|extracurricular", tolower(t)) ~ "stipend",
        # A bare amount of $7.25-$60 beside a pay word ("starting wage of
        # $16.04", "Step 1: $13.37", "$21.35 starting pay") is hourly: every
        # amount in that range with a stated unit was hourly (633 of 633, both
        # states' postings, 2026-11-10).
        lo >= 7.25 & hi <= 60 & (grepl("wage|\\bpay\\b|salary|\\brate\\b|schedule|\\bstep\\b|\\bgrade\\b|starting", pay_words_before) |
                                   grepl("^[^a-z]{0,3}(starting )?(pay|wage)\\b", after)) ~ "hour",
        # A pay field holding only the amount ("$18.91-$20.51", Canyons' payrate; "$18.69", ERPLinq's Salary): the
        # field is the pay word. Over MT, WY and UT archives (2026-12-02), 1,155 of 1,157 amounts in $7.25-$60 with a
        # stated unit were hourly (the other two misreads), and all 21 bare ones with a unit.
        lo >= 7.25 & hi <= 60 & bare_field ~ "hour",
        TRUE ~ NA_character_
      )
      # An "hourly" figure in the thousands, or a "yearly" one under $1,000,
      # is a misread unit -- keep the amount, drop the unit.
      if (!is.na(unit) && ((unit == "hour" && hi > 500) || (unit == "year" && hi < 1000))) unit <- NA_character_
      score <- (if (grepl("salary|wage|pay|rate|stipend|compensation|starting|step|lane|schedule", pay_words_before)) 2 else 0) +
        (if (!is.na(unit)) 1 else 0)
      if (score > best_score) {
        best_score <- score
        snippet <- trimws(substr(t, max(1, starts[j] - 50), starts[j] + lens[j] + 35))
        best <- list(lo = min(lo, hi), hi = max(lo, hi), unit = unit, text = snippet)
      }
    }
    if (!is.null(best)) {
      out$Pay_Min[i] <- best$lo; out$Pay_Max[i] <- best$hi
      out$Pay_Unit[i] <- best$unit; out$Pay_Text[i] <- best$text
    }
  }
  out
}

#' `POSTED_PAY_COLUMNS`
#' @export
POSTED_PAY_COLUMNS <- c("Pay_Min", "Pay_Max", "Pay_Unit", "Pay_Text")

#' Ensure posted pay columns
#'
#' Guarantees the posted-pay columns exist (NA where a source states no pay),
#' so combinedclean.csv keeps one schema whether or not this run's sources --
#' or a rebuild from archives written before pay was captured -- carry them.
#' @param df Data frame of postings.
#' @return `df` with any missing `POSTED_PAY_COLUMNS` added as NA.
#' @export
ensure_posted_pay_columns <- function(df) {
  for (col in POSTED_PAY_COLUMNS) {
    if (!col %in% names(df)) df[[col]] <- rep(if (col %in% c("Pay_Min", "Pay_Max")) NA_real_ else NA_character_, nrow(df))
  }
  df
}

#' `PAY_PLAUSIBLE_RANGE`
#'
#' The range a posted amount can plausibly take in each unit. An amount
#' outside it is a misread (a fee, a benefit value, a phone number), not
#' pay. Generous on purpose: real postings seen so far run $11-$100 an hour,
#' $68-$350 a day, $35,780-$175,000 a year, $60-$5,670 a stipend and $775 a
#' credit hour. "unknown" covers amounts with no unit. Month starts at $50
#' (was $300; full review 2026-11-27): over both states' archives the only
#' monthly amounts under $300 were UW's real $100 resident-assistant stipend
#' and an hourly range misread as monthly ($18.85), which the parser no longer
#' makes. Week (schema.org `unitText` WEEK) had no range, so any weekly pay was
#' blanked; none has appeared yet.
#' @export
PAY_PLAUSIBLE_RANGE <- list(
  hour = c(7, 200), day = c(30, 1500), week = c(100, 10000), month = c(50, 30000),
  year = c(10000, 500000), `credit hour` = c(50, 5000), stipend = c(10, 60000),
  unknown = c(7, 500000)
)

#' Is implausible pay
#'
#' TRUE where a row's posted pay is out of range for its unit, has an
#' unknown unit name, or runs low > high. Rows without pay are FALSE.
#' @param pay_min Numeric vector of lowest stated amounts.
#' @param pay_max Numeric vector of highest stated amounts.
#' @param pay_unit Character vector of units (names of `PAY_PLAUSIBLE_RANGE`); NA counts as "unknown".
#' @return Logical vector: TRUE where the stated pay is out of range for its unit, the unit is unknown, or the low end exceeds the high end; FALSE for rows with no pay.
#' @export
is_implausible_pay <- function(pay_min, pay_max, pay_unit) {
  unit <- ifelse(is.na(pay_unit), "unknown", pay_unit)
  lo <- vapply(unit, function(u) if (u %in% names(PAY_PLAUSIBLE_RANGE)) PAY_PLAUSIBLE_RANGE[[u]][1] else NA_real_, numeric(1), USE.NAMES = FALSE)
  hi <- vapply(unit, function(u) if (u %in% names(PAY_PLAUSIBLE_RANGE)) PAY_PLAUSIBLE_RANGE[[u]][2] else NA_real_, numeric(1), USE.NAMES = FALSE)
  has_pay <- !is.na(pay_min) | !is.na(pay_max)
  pmin_ <- dplyr::coalesce(pay_min, pay_max); pmax_ <- dplyr::coalesce(pay_max, pay_min)
  has_pay & (is.na(lo) | pmin_ < lo | pmax_ > hi | pmin_ > pmax_)
}

#' Drop implausible pay
#'
#' Blanks the Pay_* columns of rows whose posted pay is implausible, so a
#' misread never reaches the dashboard. The raw archive keeps them as
#' scraped; check_pay_coverage.R lists them in the weekly drift report.
#' @param df Data frame with `Pay_Min`, `Pay_Max`, `Pay_Unit` and `Pay_Text`.
#' @return `df` with the pay columns blanked on rows `is_implausible_pay()` flags.
#' @export
drop_implausible_pay <- function(df) {
  bad <- is_implausible_pay(df$Pay_Min, df$Pay_Max, df$Pay_Unit)
  if (any(bad)) {
    message("Posted pay: blanked ", sum(bad), " implausible amount(s)")
    df$Pay_Min[bad] <- NA_real_; df$Pay_Max[bad] <- NA_real_
    df$Pay_Unit[bad] <- NA_character_; df$Pay_Text[bad] <- NA_character_
  }
  df
}

# ---------------------------------------------------------------------------
# Higher Ed
# ---------------------------------------------------------------------------

#' Classify he job type
#'
#' Coarse job-type bucket from the raw posting title. Adjunct/pooled titles
#' get their own bucket, separate from "Instructor/Teacher/Faculty", so
#' standing adjunct-pool postings don't get counted the same as full-time
#' faculty hiring in the faculty trend charts.
#' @param title Character vector of college posting titles.
#' @return Character vector of college job types (Instructor/Teacher/Faculty, Adjunct/Part-Time Faculty, Professional, Management, Staff, Student Positions, ...).
#' @export
classify_he_job_type <- function(title) {
  # UW posts every hourly job as "Hourly Pooled - <job>"; the job after the
  # prefix decides the bucket (a student cook is Culinary, a custodian is
  # Maintenance & Service). Hourly student, intern and peer-mentor jobs are
  # Student Positions, whatever their title says ("Branding Iron
  # Editor-in-Chief", "Student Manager, Womens Volleyball"); an hourly job
  # can't be an administrator or manager, and hourly jobs matching nothing
  # else stay office Staff, as before.
  title <- as.character(title)
  hourly_pooled <- grepl("^\\s*Hourly\\s*Pooled", title, ignore.case = TRUE)
  stripped <- sub("^\\s*Hourly\\s*Pooled\\s*[-\u2013:]*\\s*:?\\s*", "", title, ignore.case = TRUE)
  type <- classify_he_job_type_rules(ifelse(hourly_pooled, stripped, title))
  dplyr::case_when(
    !hourly_pooled ~ type,
    grepl("\\bStudents?\\b|\\bIntern(ship)?s?\\b|Peer Mentor|Branding Iron|Student Media|Work[- ]?Study", stripped, ignore.case = TRUE) ~ "Student Positions",
    type %in% c("Other", "Administration", "Management") ~ "Staff",
    TRUE ~ type
  )
}

#' Classify he job type rules
#' @param title Character vector of titles, with any "Hourly Pooled" prefix already removed.
#' @keywords internal
classify_he_job_type_rules <- function(title) {
  dplyr::case_when(
    # Campus child-center / classroom aides and instructional support staff
    # aren't faculty. Checked first: "Classroom Aide/Substitute Teacher
    # (Part-Time)" otherwise hits the Part-Time + Teacher adjunct rule, and
    # bare "Instructional" (Technologist, Designer, Lab Coordinator) used to
    # land these in the faculty bucket.
    # A college's children's teachers (campus preschools and child centers: MSU "Preschool Teacher", USU "Teacher,
    # Early Childhood I or II", "Elementary Teacher") teach children, not college students: staff, not faculty (Mike,
    # 2026-12-10). A college's own "Substitute Teacher" (LCCC's) stays faculty.
    grepl("\\bteacher", title, ignore.case = TRUE) &
      grepl("pre-?school|pre-?k\\b|early childhood|early education|elementary|kindergarten|infant|toddler|child development|lab(oratory)? school", title, ignore.case = TRUE) &
      !grepl("Professor|Faculty|Instructor|Lecturer|Education \\(|Teacher Education|Teacher Prep", title, ignore.case = TRUE) ~ "Support Services",
    grepl("Classroom Aide|Instructional Aide|Instructional Assistant|Teacher Aide|Teacher Assistant|Assistant Teacher|Associate Teacher|Classroom Support|Children.s (Discovery )?Center|\\bECLC\\b",
          title, ignore.case = TRUE) ~ "Support Services",
    # Work-study child care jobs stay Student Positions ("SLCC Student only, Work Study, Child Care Provider").
    grepl("Child Care Provider", title, ignore.case = TRUE) &
      !grepl("Work[- ]?Study|\\bStudents?\\b", title, ignore.case = TRUE) ~ "Support Services",
    grepl("Instructional (Technologist|Designer|Design|Technology|Specialist|Lab)", title, ignore.case = TRUE) ~ "Professional",

    # Adjunct / part-time pool positions. A bare "Part-Time" is not enough on
    # its own -- plenty of real non-faculty postings ("Custodian 1-Part-Time",
    # "Major Gift Officer - Part-time", "Part-Time Clinical Resource
    # Registered Nurse") also contain that phrase, so it only counts here
    # alongside an actual faculty-role word.
    # Standing applicant pools for faculty ("Spanish Non-Tenure Track Faculty
    # (Applicant Pool)", "Part-time Faculty Pool - Accounting") are the
    # adjunct pipeline too. Pools of teachers (campus child centers) and of
    # staff ("Cook II (Applicant Pool)") are not.
    (grepl("Adjunct", title, ignore.case = TRUE) |
       (grepl("Part[- ]?Time", title, ignore.case = TRUE) &
          grepl("Faculty|Instructor|Professor|Lecturer|Teacher", title, ignore.case = TRUE)) |
       (grepl("\\bPool\\b", title, ignore.case = TRUE) &
          grepl("Faculty|Instructor|Lecturer", title, ignore.case = TRUE))) &
      !grepl("Post ?Doc|Postdoc|Post[- ]?Doctoral", title, ignore.case = TRUE) ~
      "Adjunct/Part-Time Faculty",

    # Postdocs and research scientists/associates are research staff, not
    # faculty (checked before the faculty rule's "Post Doc" and before
    # Healthcare's "Medicine"). "Research Associate Professor" stays faculty.
    grepl("Post ?Doc|Postdoc|Post[- ]?Doctoral|Research (Scientist|Associate)", title, ignore.case = TRUE) &
      !grepl("Professor", title, ignore.case = TRUE) ~ "Research & Science",

    # Administration & Faculty Affairs (checked before teaching faculty so administrative Provost roles don't land in faculty)
    grepl("Faculty Affairs|Faculty Development|Provost Office|Office of the Provost", title, ignore.case = TRUE) ~ "Administration",

    # Instructor/Teacher/Faculty
    grepl("Instructor|Instructional Professor|Teacher|Faculty|Professor|Lecturer|Post Doc|Postdoc|Subject Matter Expert|Librarian|Educator|Endowed Chair|(?<!Non[- ])\\bTenure[- ]?Track\\b",
          title, ignore.case = TRUE, perl = TRUE) ~ "Instructor/Teacher/Faculty",

    # Student Positions
    grepl("Student Worker|Student Position|Work[- ]?Study|Students Only|Student Library Aid|Student Employment|Student Assistant|Student Staff|Student Lab Assistant|Student Ambassador|Student Office Worker|UU Student|\\bFWS\\b|\\(Student\\)|^\\s*Student\\s*[-,]|Graduate (Teaching|Research) Asst",
          title, ignore.case = TRUE) ~ "Student Positions",

    # Healthcare
    grepl("Nurse|Wellbeing|Health|Medicine|Medical Support Assistant|Medical (Coder|Coding|Billing)|\\bRN\\b|Dietitian|Psychiatric|Practice Provider|Physician|Pediatrician|Psychiatrist|Surgeon|Endoscopist|Hospitalist|Intensivist|Attending Provider|Geneticist|Otolaryngologist|Oncology|Hematology|Clinician|Clinical Ethicist|Clinical Care|(Occupational|Physical|Massage|Speech|Respiratory) Therapist|Pharmacist|Outreach Case Mgr|Standardized Patient",
          title, ignore.case = TRUE) ~ "Healthcare",

    # Temporary Position
    grepl("Pooled Position|Temporary|Monthly Pooled", title, ignore.case = TRUE) ~ "Temporary Position",

    # Staff (consolidated all office assistant/associate roles)
    grepl("Hourly|Administrative Assistant|Administrative Associate|Secretary|Library Assistant|Office Assistant|Office Associate",
          title, ignore.case = TRUE) ~ "Staff",

    # Advising
    # Academic, success and retention coaches advise students; they aren't
    # athletics (golden set, 2026-11-07: "Student Success Coach", "GEAR UP
    # Success Coach", "Academic Coach Talent Search").
    grepl("(Academic|Success|Retention|Career|Completion|Enrollment|College|Life|Navigation)\\s+Coach|GEAR UP|Advisor|Advising|Enrollment Counselor|Financial Aid|Tutor|Career Peer|Tribal Education Assistant|Night ESL Class Aide|Writing Consultant|Learning Commons|Testing Center|Camp Counselor|^\\s*Counselor\\b|Financial Assistance", title, ignore.case = TRUE) ~ "Advising and Student Services",

    # A custodian whose building is a dining hall ("Custodian - Washakie Dining
    # Center") is still a custodian; dual custodian/dish-room jobs stay
    # Culinary (keyword-conflict check, 2026-11-08).
    (grepl("Custodian|Custodial|Janitor", title, ignore.case = TRUE) &
       !grepl("Dish|Cook|Baker|Chef|Barista|Kitchen", title, ignore.case = TRUE)) ~ "Maintenance & Service",

    # Culinary -- checked before Maintenance & Service so "Cook"/"Baker"
    # land here instead of being swallowed by Maintenance & Service's own
    # copy of the same words.
    grepl("Chef|Cook|Baker|Dining|Culinary|Barista|Caf[e\u00e9]|Dishwasher|Kitchen|Catering|Food Service|Line Server|Beverage", title, ignore.case = TRUE) ~ "Culinary",

    # Officers before Professional's "Officer" (2026-11-17 review, bug 11): a chief officer runs a division
    # (Administration, like "Chief" below), and police and security officers are campus safety staff (Support
    # Services' Police/Security). Information/cyber security officers stay with Professional/Technical.
    # "Office of the CIO" names a unit, not the job; environmental/radiation safety officers are professional
    # EHS staff, so only campus/public safety officers count here.
    grepl("\\bChief\\b[^,;/]*\\bOfficer\\b|\\bC[FIMT]O\\b", title) & !grepl("Office of the", title, ignore.case = TRUE) ~ "Administration",
    grepl("Police Officer|Patrol|Public Safety Officer|Campus Safety Officer|Security Officer|Security Guard", title, ignore.case = TRUE) &
      !grepl("Information|Cyber|Data|Network|IT\\b", title, ignore.case = TRUE) ~ "Support Services",

    # Professional
    grepl("Admissions|Coordinator|\\bCoord\\b|Registrar|Executive Assistant|Professional|Statistician|Proctor|Exec Assistant|Grant Writer|Graphic Designer|Negotiator|Botanist|College Relations|Controller|Database|Officer|Auditor|Web Site|Special Assistant|Retention Mentor|Buyer Assistant|Buyer, Textbooks|GEAR UP Event & College Coordination|Ombudsperson|Data Analyst|Employee Relations Specialist|Finance Technician|Grant Support Specialist|Marketing & Comm Spec.|Program Specialist",
          title, ignore.case = TRUE) ~ "Professional",

    # Administration
    grepl("\\bDean\\b|Vice President|Chancellor|Provost|Chief|Business Manager|Enrollment Specialist|Finance Technician|HR Records Specialist|Department (Chair|Head)|^\\s*(Vice[- ]?)?Chair\\b|\\bVice[- ]?Chair\\b",
          title, ignore.case = TRUE) ~ "Administration",

    # Coaching or Athletics
    grepl("coach|Athletic|Athletics", title, ignore.case = TRUE) ~ "Coaching or Athletics",

    # Accounting/Finance
    grepl("Accountant|Receivable|Accounts|Payroll|Bursar|Accounting|Cashier|Financial Associate|Storekeeper", title, ignore.case = TRUE) ~ "Accounting/Finance",

    # Research & Science (only actual research/scientific roles)
    grepl("Research Associate|Laboratory Technician|Lab Technician|Research Scientist|Research Assistant|Lab Assistant|Laboratory Assistant|Lab/Clinical|Farm M|Researcher|ologist\\b|Research Pilot|Laboratory Aide|Lab Aide|Husbandry|Paleontolog|Fossil|Field Data Collector|Research Scholar",
          title, ignore.case = TRUE) ~ "Research & Science",

    # Technical -- bare "Specialist" excluded (it shadows later, more
    # specific buckets like Support Services' "Library Information
    # Specialist"; only qualified "<Thing> Specialist" phrases stay here).
    # A stationary engineer runs the heating plant; enterprise/solutions/data
    # architects are IT (golden set, 2026-11-09).
    # Technicians whose work isn't buildings or equipment, before Maintenance & Service's "Technician"
    # (2026-11-17 review, bug 11).
    grepl("Pharmacy Tech", title, ignore.case = TRUE) ~ "Healthcare",
    grepl("Library (Technician|Tech\\b|Assistant|Associate)", title, ignore.case = TRUE) ~ "Support Services",
    grepl("Stationary Engineer", title, ignore.case = TRUE) ~ "Maintenance & Service",
    grepl("(Enterprise|Solutions?|Data|Cloud|Software) Architect", title, ignore.case = TRUE) ~ "Technical",

    grepl("Control Specialist|Engineer|IT Support Technician|Information Security Analyst|Programmer Analyst|Network Specialist|Data Operation Engineer|Design Engineer|GIS Specialist|Systems? Administrator|Network Administrator|Web Administrator|Software|Information Technology|\\bI\\. ?T\\.|Computer|Linux|Developer|Programmer|\\bIT\\b|A/V Tech|Web Accessibility",
          title, ignore.case = TRUE) ~ "Technical",

    # Maintenance & Service ("Cook"/"Baker" excluded -- see Culinary above)
    grepl("Maintenance|Technician|Facilities|Grounds|Custodian|HVAC|Plumber|Carpenter|Logistics Handler|Glazier|Painter|Operator|Mechanic|Flooring|Electrician|Locksmith|Custodial|Warehouse|Mail|Postal|Shipping|Receiving|Foreman|Stage Tech|Scene Shop|Laborer|Gardener|Housekeep|\\bMover\\b|Ranch Worker",
          title, ignore.case = TRUE) ~ "Maintenance & Service",

    # Support Services
    grepl("Safety|Security|Police|Dispatch|Fire Marshal|Interpreter|Custodian|Laborer|Driver|Cleaner|Facilities|Grounds|Library Information Specialist|Museum Exhibit Specialist|Specialist, Student Services|Lifeguard|Resident Assistant|Campus Services I|Outdoor Recreation Lab Room|Bookstore Sales Clerk|Student Service Assistant|Aide|Monitor|Attendant|Scorekeeper|Referee|Accompanist|Stall Assistant|Night Watch|Stage Crew|Stage Management|Costume Shop Staff|Prop Shop Staff|Scenic Artist|(Audio|Lighting|Hair and Makeup) Staff|Event Staff|Support Staff|Program Support|Theatrical",
          title, ignore.case = TRUE) ~ "Support Services",

    # Management ("Coordinator" excluded -- Professional's own copy of that
    # keyword is checked earlier and always wins, making a copy here dead
    # code).
    # Bare "Management" only without "Specialist"/"Analyst": "Textbook Management Specialist" and
    # "Library Specialist - ... Management Division" (UW) are specialists (archive diff 2026-12-02).
    grepl("Director|\\bDirector\\b|Manager|Supervisor|Assoc Director|Assoc Dir|Assist Dir|Asst Dir",
          title, ignore.case = TRUE) |
      (grepl("\\bManagement\\b", title, ignore.case = TRUE) &
         !grepl("Specialist|Analyst|\\bIntern(ship)?s?\\b", title, ignore.case = TRUE)) ~ "Management",

    # Student-facing counseling/mentoring roles, checked after Management so
    # "Assistant Director, Academic Support Center" stays Management.
    grepl("Counselor|Mentor|Navigator|Student Success|\\bTRIO\\b|Student Engagement|Academic Support", title, ignore.case = TRUE) ~ "Advising and Student Services",

    # Generic professional titles, checked last so the specific
    # "<Thing> Specialist"/"Analyst" phrases above keep their own buckets.
    grepl("Specialist|Analyst|Marketing|Communications|Writer|Editor|Producer|Curator|Archivist|Buyer|Consultant|Generalist|Extension Agent|Counsel\\b|Attorney|Investigator|Reporter|Journalist|Announcer|Photographer|Designer|Planner|Program Lead|Partner\\b|Recruiter|Trainer|Facilitator|Strategist|Grant Administrator|Donor Relations|^Development$",
          title, ignore.case = TRUE) ~ "Professional",

    # Internships & Apprenticeships not matched earlier -> Student Positions
    grepl("\\bIntern(ship)?s?\\b|\\bApprentice\\b", title, ignore.case = TRUE) ~ "Student Positions",

    # Remaining generic assistant/associate/clerk titles are office staff.
    grepl("Assistant|Associate|Clerk|\\bAid\\b|Representative|Office Administrator", title, ignore.case = TRUE) ~ "Staff",

    TRUE ~ "Other"
  )
}

#' Classify he faculty category
#'
#' Subject category, computed for faculty rows (full-time and adjunct). The title decides; where it names no
#' discipline ("Assistant Professor") and `department` carries a coded department ("00196 - Health & Kinesiology",
#' the University of Utah's and Weber State's PeopleAdmin boards), the department's name decides instead. Only that
#' coded shape is read: a plain Location is a place ("Logan, UT", "Crow Agency"), not a department. The University of
#' Utah's college codes in a department ("CON - UEEPP Division") are spelled out first ([HE_DEPARTMENT_CODES]). Where
#' neither decides and `institution` is a college that teaches only health fields ("Joyce University of Nursing and
#' Health Sciences", "Rocky Mountain University of Health Professions"; [HE_HEALTH_ONLY_INSTITUTION]), the category
#' is CTE - Health Sciences.
#' @param title Character vector of faculty posting titles.
#' @param department Optional, the postings' `Location` (same length as `title`).
#' @param institution Optional, the postings' `Institution` (same length as `title`).
#' @return Character vector of disciplines (Science, Humanities, Health, Criminal Justice, ...), "Uncategorized" where none matches.
#' @export
classify_he_faculty_category <- function(title, department = NULL, institution = NULL) {
  out <- he_faculty_category_rules(title)
  if (length(title) == 0) return(out)
  if (!is.null(department)) {
    department <- as.character(department)
    coded <- !is.na(department) & grepl(HE_CODED_DEPARTMENT, department)
    todo <- out == "Uncategorized" & coded
    if (any(todo)) {
      d <- sub(HE_CODED_DEPARTMENT, "", department[todo])
      for (code in names(HE_DEPARTMENT_CODES)) d <- gsub(code, HE_DEPARTMENT_CODES[[code]], d, perl = TRUE)
      out[todo] <- he_faculty_category_rules(d)
    }
    # An uncoded department ("Metallurgical & Materials Engineering", Montana Tech; "Educational Theory & Practices",
    # MSU Billings): only a Location with no comma that names a unit. A place must never be read: "Cheyenne, WY" hits
    # Language's "cheyenne" (measured 2026-12-10).
    named <- !is.na(department) & !coded & !grepl(",", department) &
      grepl(HE_NAMED_DEPARTMENT, department, ignore.case = TRUE)
    todo <- out == "Uncategorized" & named
    if (any(todo)) out[todo] <- he_faculty_category_rules(department[todo])
  }
  if (!is.null(institution)) {
    health <- !is.na(institution) & grepl(HE_HEALTH_ONLY_INSTITUTION, institution, ignore.case = TRUE)
    out[out == "Uncategorized" & health] <- "CTE - Health Sciences"
  }
  out
}

#' College codes in the University of Utah's department names, spelled out for [classify_he_faculty_category()]
#'
#' Read from the postings (2026-12-10): "CON - UEEPP Division" and "HSSAL DIVISION" are the College of Nursing's
#' (postings 199498, 211197), "CSW - ACADEMICS" the College of Social Work's (211771), "SOD - EDUCATION" the School of
#' Dentistry's.
#' @keywords internal
HE_DEPARTMENT_CODES <- c(
  "^CON\\b" = "College of Nursing",
  "^CSW\\b" = "College of Social Work",
  "^SOD\\b" = "School of Dentistry",
  "\\bHSSAL\\b" = "Health Systems and Science Across the Lifespan"
)

#' Words that make an uncoded Location a department's name in [classify_he_faculty_category()]
#' @keywords internal
HE_NAMED_DEPARTMENT <- "\\b(engineering|educational|education|sciences?|studies|department|school of|college of)\\b"

#' A tribal language in a faculty title: the name as a whole word within a few words of "language"
#' @keywords internal
HE_TRIBAL_LANGUAGE <- paste0("\\b(salish|kootenai|cree|crow|blackfeet|cheyenne|assiniboine|lakota|dakota|shoshone|",
                             "arapaho|navajo|din\u00e9|ute|paiute|goshute)\\b\\W+(\\w+\\W+){0,2}languages?\\b|",
                             "\\blanguages?\\W+(\\w+\\W+){0,2}(salish|kootenai|cree|crow|blackfeet|cheyenne|",
                             "assiniboine|lakota|dakota|shoshone|arapaho|navajo|din\u00e9|ute|paiute|goshute)\\b")

#' Colleges that teach only health fields, by name
#' @keywords internal
HE_HEALTH_ONLY_INSTITUTION <- "\\b(university|college) of (nursing|health professions|osteopathic medicine)\\b"

#' A coded department in a posting's Location: "00196 - Health & Kinesiology" (University of Utah), "26011 - CSI"
#' (Weber State)
#' @keywords internal
HE_CODED_DEPARTMENT <- "^\\s*\\d{4,6} - "

#' The title rules of [classify_he_faculty_category()]
#' A bare "Teacher" / "Lead Teacher" / "Substitute Teacher" at a college is its child center's (LCCC's Children's
#' Discovery Center, 2026-12-10); "ACES" is LCCC's Adult Basic Education, "HSE" high-school equivalency.
#' @keywords internal
he_faculty_category_rules <- function(title) {
  dplyr::case_when(
    # 1. Legal & Criminal Justice
    grepl("criminal justice|criminology|corrections|law enforcement|police|police science|forensic|homeland security|justice studies|crime scene", title, ignore.case = TRUE) ~ "Criminal Justice",
    grepl("\\blaw\\b|legal|college of law|attorney|paralegal|juris doctor|\\bjd\\b|crimin(al)? law", title, ignore.case = TRUE) ~ "Legal",

    # 2. Extension / Outreach
    # Afterschool and youth programs are Extension's (USU's 4-H afterschool sites, "Part-Time Youth and Family
    # Educator"), as Wyoming's 4-H educators (Mike, 2026-12-10).
    grepl("extension educator|extension specialist|\\bextension\\b|4-h|after[- ]?school|youth and family educator", title, ignore.case = TRUE) ~ "Extension/Outreach",

    # 3. Culinary & Hospitality (before Business so Hospitality in College of Business lands here)
    grepl("culinary|hospitality|tourism|baking|food service|restaurant|hotel|brewing|event planning", title, ignore.case = TRUE) ~ "Culinary/Hospitality",

    # 4. Human Services / Social Work / Counseling (before Education / Health)
    grepl("human services?|social work|\\bmsw\\b|counseling|counselor|\\bmental health|substance abuse|addiction|chemical dependency|\\bhdch\\b|child development|youth|family (&|and) human|human (development|studies)|family life|\\bflhd\\b", title, ignore.case = TRUE) ~ "Human Services",

    # Plant/animal/range sciences are Science; "Plant Pathology" would
    # otherwise hit Health Sciences' "pathology".
    grepl("plant scien|plant patholog|animal (and range )?scien|range scien|animal surgery", title, ignore.case = TRUE) ~ "Science",
    # Forestry before Business's "management" ("Assistant Professor of Silviculture, Department of Forest
    # Management"), and the biological sciences before Health's "biomed" ("Division of Biological and Biomedical
    # Sciences"; "Flathead Lake Biological Station"). UM's Interfolio titles, 2026-11-21.
    grepl("forest(ry| management| ecology)|silvicult|biological (and biomedical )?scien|biological station", title, ignore.case = TRUE) ~ "Science",

    # 5. CTE - Health Sciences (before general Science so "Health Sciences" lands here)
    # "Clinical" as a faculty rank ("Clinical Assistant Professor, Communication Studies") isn't a health word; the
    # rest of the title decides. "Speech, Language, Hearing" and UW's Wyoming Institute for Disabilities (in its
    # College of Health Sciences, uwyo.edu/wind) are health. 2026-11-21.
    grepl("health technology|nursing|\\brn\\b|\\blpn\\b|dental|\\bems\\b|paramedic|emergency medical|emergency care|\\becp\\b|medical|medicine|nutritional|nutrition|dietetics|pharmacy|pharmacist|global health|public health|allied health|health sciences?|physician assistant|physical therapy|occupational therapy|speech[-, ]+language|hearing scien|institute for disabilit|pathology|audiol|respiratory therapy|surgical tech|phlebotom|radiolog|radiograph|x-ray|sonograph|ultrasound|biomed|clinical(?! (assistant |associate |teaching )*(professor|faculty))|medical assistant|massage|respiratory|cardiovascular|\\bdms\\b|\\bcna\\b|nurs(e|ing) assistant|physical therapist|\\bemt\\b|\\bcpr\\b|first aid|\\bfwwson\\b", title, ignore.case = TRUE, perl = TRUE) ~ "CTE - Health Sciences",

    # Medical specialties, nursing degrees and health departments, and the University of Utah's department names
    # (Utah faculty titles, 2026-12-10: 23% were Uncategorized against 4% in MT/WY). Biology research
    # ("Cancer Biology, Department of Oncological Sciences") stays Science.
    grepl("\\b(bsn|msn|pn)\\b|practical nurs|\\bnurse\\b|occupational therapist|recreational therap|pediatric|neurolog|neurosurg|neuropsycholog|dermatolog|oncolog|ophthalm|otolaryng|hematolog|orthopa?edic|surgeon|surgery|physician|epidemiolog|infectious disease|dentist|pharmaceut|critical care|practice residency|communication sci\\w*\\.? ?(&|and) disorders|(population|digital|environmental) health|health system|health admin", title, ignore.case = TRUE) &
      !grepl("biolog|basic science", title, ignore.case = TRUE) ~ "CTE - Health Sciences",

    # 6. Social Science (before general Science so "Political Science", "Social Sciences", "Native American Studies" land here)
    grepl("social sciences?|political science|politics|government|public policy|public administration|tribal governance|native american studies|indigenous studies|ethnic studies|african american studies|chicano|latinx|gender|sexuality|women|international relations|global studies|sociology|sociological|anthropology|psychology|psychological|behavior|geography|urban planning|(metropolitan|city|regional) planning", title, ignore.case = TRUE) ~ "Social Science",

    # 7. Languages (including Indigenous and non-European)
    # Tribal language names are also places and peoples ("Cheyenne, Wyoming", "Montezuma Creek", "Crow Agency"): they
    # count only as whole words next to "language". "Latin American" is not Latin (2026-12-10: "Screenwriting" hit
    # "cree", "History- Cheyenne Wyoming" and "Latin American History" landed in Language).
    grepl("spanish|foreign language|world language|french|german|japanese|arabic|chinese|russian|italian|\\blatin\\b(?! americ)|greek|linguistics|\\basl\\b|sign language|\\besl\\b|\\bell\\b|tesol|language instructor|portuguese", title, ignore.case = TRUE, perl = TRUE) |
      grepl(HE_TRIBAL_LANGUAGE, title, ignore.case = TRUE, perl = TRUE) ~ "Language",

    # 8. History
    grepl("history|historical|heritage|museum studies", title, ignore.case = TRUE) ~ "History",

    # 9. Physical Education
    grepl("physical education|\\bpe\\b|health and human performance|yoga|outdoor program|outdoor activity|outdoor recreation|recreation|athletic train|kinesiology|strength|sports management|exercise science|fitness|wellness|activity class|coach|swim|outdoor adventure|\\bski\\b", title, ignore.case = TRUE) ~ "Physical Education",

    # Games teaching is computing (Mike, 2026-12-10), ahead of The Arts' "design" and Trades' "engineering": the
    # University of Utah's Division of Games asks for a computer science degree or game-engine scripting in five of
    # six postings. The sixth, Games and Human Values, asks for a philosophy PhD: Humanities.
    grepl("human values", title, ignore.case = TRUE) ~ "Humanities",
    grepl("\\bgames\\b|esports|\\bgame (design|engineering|development|programming|art|studies)\\b", title,
          ignore.case = TRUE) ~ "CTE - Business & Computing",

    # Instructional design/technology is Education, checked ahead of The
    # Arts' bare "design".
    grepl("instructional design|instructional technolog|laboratory school|\\blab school", title, ignore.case = TRUE) ~ "Education",

    # 10. The Arts
    grepl("\\bart\\b|visual art|fine arts?|studio art|graphic design|design|theater|theatre|drama|\\bstage\\b|\\bacting\\b|music|musical|vocal|choir|choral|instrumental|\\bband\\b|orchestra|piano|adobe|creative cloud|ceramics|sculpture|painting|drawing|photography|photo|film|cinema|animation|media arts?|digital media|\\bdance|jewelry|metalsmithing|fashion|illustrat|percussion|performing arts|string project|\\bstrings\\b", title, ignore.case = TRUE) ~ "The Arts",

    # 11. Education (including instructional technology)
    grepl("instructional technology|instructional design|early childhood|preschool|daycare|child care|asum child care|elementary education|secondary education|special education|\\bsped\\b|teacher education|teacher prep|reading specialist|stem education|learning center|college success|pedagogy|curriculum|leadership fellows|educational leadership|education|educational|\\babe\\b|\\bged\\b|hiset|adult education|\\bae instructor|\\bstem\\b|makerspace|upward bound|gear up|disabilit|career readiness|career (&|and) readiness|\\bhse\\b|\\baces\\b|^(lead |substitute |assistant )?teacher$|learning community|after-?school|childcare|elementary teacher|student teaching|success studies", title, ignore.case = TRUE) ~ "Education",

    # 12. Library
    grepl("library|librarian|library media|archivist|archives|information literacy", title, ignore.case = TRUE) ~ "Library",

    # Quantitative Analysis of Markets and Organizations, a business-school department (before Math's "quantitative").
    grepl("\\bqamo\\b", title, ignore.case = TRUE) ~ "CTE - Business & Computing",

    # 13. Math
    grepl("math|mathematics|calculus|algebra|geometry|quantitative|statistics|biostatistics|actuarial|data analytics", title, ignore.case = TRUE) ~ "Math",

    # 14. Humanities
    grepl("philosophy|english|communication|literature|mass communication|humanities|liberal studies|liberal arts|texts and critics|public speaking|rhetoric|writing|creative writing|journalism|religious studies|religion|ethics|folklore|classics|american studies|cultural studies|cls seminar|theology|broadcasting|media studies|speech|comp\\.?\\s*/\\s*lit|composition|\\bcomm\\b", title, ignore.case = TRUE) ~ "Humanities",

    # 15. CTE - Business & Computing (includes Agricultural Economics BEFORE general Agricultural!)
    grepl("agricultural economics|agricultural business|computer science|computer|information technology|computing|cybersecurity|data science|software|informatics|information systems|\\bcis\\b|network|web development|artificial intelligence|\\bai\\b|machine learning|business|accounting|finance|financial planning|family financial|economics|\\becon\\b|management|marketing|commerce|entrepreneurship|\\bmba\\b|business administration|real estate|banking|\\biv&v\\b|verification & validation", title, ignore.case = TRUE) ~ "CTE - Business & Computing",

    # 16. CTE - Trades & Engineering
    grepl("agricultural communications|\\bagricultural\\b|\\bag mechanics?\\b|ag instructor|college of ag|heavy equipment|\\bheo\\b|mechanic|welding|construction|hvac|electrical|powerline|lineman|substation|diesel|automotive|auto body|\\bcdl\\b|commercial driver|truck driving|transportation|drafting|architecture|architect|aviation|pilot|flight|\\buas\\b|drone|unmanned aerial|surveying|geomatics|mining|machine tool|manufacturing|industrial|printmaking|supply chain|logistics|carpentry|plumbing|engineering|engineer|energy|equine|commercial motor vehicle|\\bcmv\\b|driver training|driving|\\bmsha\\b|metallurg|gunsmith|pipe ?fitt|electronic|ag technology|\\bcad\\b|technical skills|cosmetology|\\bcnc\\b|machin|automation|robotic|mechatronic|essential systems|\\b(fw|rw) line instructor|fabricat|low voltage|composite material|nail tech|bionic|neurotechnolog", title, ignore.case = TRUE) ~ "CTE - Trades & Engineering",

    # 17. Science (Zoology now here; Political Science & Health Sciences safely filtered above)
    grepl("chemistry|biology|physics|astronomy|\\blab\\b|laboratory|geology|geoscience|earth science|environmental science|environmental studies|ecology|ecological|agronom|agriculture|animal science|veterinary|vet tech|plant science|soils?|hydrology|water resources|forestry|wildlife|natural resources|conservation|fisheries|range(land)? management|microbiology|biochem|neuroscience|genetics|remote sensing|land cover|genomic|anatomy|physiology|botany|zoology|meteorology|atmospheric|\\bmsse\\b|science", title, ignore.case = TRUE) ~ "Science",

    TRUE ~ "Uncategorized"
  )
}


#' `TITLE_DETAIL_OPENING`
#'
#' Detail riding in a title (classification safeguards item 5, the title-shape
#' lint's findings of 2026-11-05). Some boards put more than the job's name in
#' the title: a requirement ("Bus Drivers- Must have a CDL with a school bus
#' passenger endorsement.", Huntley Project), the pay ("Secretary - $14 per
#' hour, up to 32 hours per week", Turner), a status note ("Special Education
#' Teachers - Open Until Filled.", Fremont #21), or an uploaded file's name
#' ("Dish_Server_Cashier 26 - Copy", Livingston). split_title_detail() cuts the
#' title at the first separator (" - ", "- ", " (", ", ") whose remainder opens
#' with such detail and returns the job's name and the detail. Titles with no
#' such remainder come back unchanged.
#' @keywords internal
TITLE_DETAIL_OPENING <- paste0(
  "^(?i)(must\\b|required\\b|requires\\b|requirements?\\b|open until filled|until filled|ouf\\b|",
  "\\$\\s?\\d)")

#' Split title detail
#' @param title Character vector of posting titles.
#' @return Data frame with columns `title` (the cleaned title) and `detail` (the cut-off detail, or NA).
#' @export
split_title_detail <- function(title) {
  t <- as.character(title)
  detail <- rep(NA_character_, length(t))
  ok <- !is.na(t)
  # An uploaded file's name: underscores for spaces, a trailing " - Copy" and
  # a school year ("Dish_Server_Cashier 26 - Copy", "Baker_Cook 2026 27").
  year_suffix <- "\\s+(\\d{4}([ -]\\d{2,4})?|\\d{2})$"
  bare <- sub(year_suffix, "", sub("\\s-\\sCopy$", "", t))
  file_name <- ok & grepl("[A-Za-z]{2,}_[A-Za-z]{2,}", t) & !grepl("\\s", bare)
  t[file_name] <- trimws(gsub("_", " ", bare[file_name]))
  t[ok] <- sub("\\s-\\sCopy$", "", t[ok])
  sep <- "(\\s[-\u2013\u2014]\\s|[-\u2013\u2014]\\s|\\s\\(|,\\s)"
  for (i in which(ok)) {
    hits <- gregexpr(sep, t[i], perl = TRUE)[[1]]
    if (hits[1] == -1) next
    lens <- attr(hits, "match.length")
    for (k in seq_along(hits)) {
      head <- trimws(substr(t[i], 1, hits[k] - 1))
      tail <- trimws(substr(t[i], hits[k] + lens[k], nchar(t[i])))
      if (nchar(head) >= 3 && grepl(TITLE_DETAIL_OPENING, tail, perl = TRUE)) {
        detail[i] <- sub("\\)$", "", sub("\\.$", "", tail))
        t[i] <- sub("[-\u2013\u2014,\\s]+$", "", head, perl = TRUE)
        break
      }
    }
  }
  data.frame(title = t, detail = detail, stringsAsFactors = FALSE)
}

#' Move title detail
#'
#' Applies split_title_detail() to a K-12 frame's `title`, and fills Posted Pay
#' from the detail where the row carries none ("$14 per hour" in Turner's
#' title). Run at ingestion, before the raw archive is written, so archives
#' keep the cleaned title and a rebuild of older archives is unchanged.
#' @param df K-12 data frame with a `title` column (and optionally the pay columns).
#' @return `df` with cleaned titles, and posted pay filled from the cut-off detail where the row had none.
#' @export
move_title_detail <- function(df) {
  if (nrow(df) == 0) return(df)
  s <- split_title_detail(df$title)
  df$title <- s$title
  # Pay columns are added only when a title carried pay: WY's archives have
  # none when no source stated pay that week.
  need <- !is.na(s$detail) & grepl("\\$\\s?\\d", s$detail) &
    (if ("Pay_Min" %in% names(df)) is.na(df$Pay_Min) else TRUE)
  if (any(need)) {
    df <- ensure_posted_pay_columns(df)
    pay <- extract_posted_pay(s$detail[need])
    for (col in POSTED_PAY_COLUMNS) df[[col]][need] <- pay[[col]]
  }
  df
}


