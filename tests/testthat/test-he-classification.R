# Tests for he-classification (edjobs).
# Moved from the MT and WY repos in phase 2 (2026-11-11); blocks identical in both states appear once,
# and a same-named block whose examples differ appears twice, the second marked with its state.

test_that("classify_he_job_type separates Adjunct from full-time faculty", {
  # Regression: this is the main bug from the 2026-08-02 audit -- Adjunct
  # titles used to fall into the same "Instructor/Teacher/Faculty" bucket as
  # tenure-track/full-time postings.
  expect_equal(classify_he_job_type("Adjunct Instructor, Biology"), "Adjunct/Part-Time Faculty")
  expect_equal(classify_he_job_type("Adjunct- Spanish- Jackson"), "Adjunct/Part-Time Faculty")
  expect_equal(classify_he_job_type("Part-Time Mathematics Instructor"), "Adjunct/Part-Time Faculty")
  expect_equal(classify_he_job_type("Assistant Professor of Biology"), "Instructor/Teacher/Faculty")
  expect_equal(classify_he_job_type("Professor of History"), "Instructor/Teacher/Faculty")
})

test_that("a bare 'Part-Time' with no faculty-role word doesn't get counted as adjunct faculty", {
  # Regression: the Adjunct/Part-Time rule used to match on "Part-Time"
  # alone, so real non-faculty postings with that phrase in the title (a
  # part-time custodian, a part-time bookstore clerk) were miscounted into
  # the faculty pool.
  expect_equal(classify_he_job_type("Custodian 1-Part-Time"), "Maintenance & Service")
  expect_equal(classify_he_job_type("Part-Time Bookstore Sales Clerk"), "Support Services")
  expect_equal(classify_he_job_type("Part Time Faculty"), "Adjunct/Part-Time Faculty")
})

test_that("classify_he_job_type covers the remaining coarse buckets", {
  expect_equal(classify_he_job_type("Student Worker - Library"), "Student Positions")
  expect_equal(classify_he_job_type("Registered Nurse"), "Healthcare")
  expect_equal(classify_he_job_type("Temporary Pooled Position"), "Temporary Position")
  expect_equal(classify_he_job_type("Administrative Assistant"), "Staff")
  expect_equal(classify_he_job_type("Academic Advisor"), "Advising and Student Services")
  expect_equal(classify_he_job_type("Registrar"), "Professional")
  expect_equal(classify_he_job_type("Dean of Students"), "Administration")
  expect_equal(classify_he_job_type("Head Basketball Coach"), "Coaching or Athletics")
  expect_equal(classify_he_job_type("Staff Accountant"), "Accounting/Finance")
  expect_equal(classify_he_job_type("Research Associate"), "Research & Science")
  expect_equal(classify_he_job_type("Network Specialist"), "Technical")
  expect_equal(classify_he_job_type("HVAC Technician"), "Maintenance & Service")
  expect_equal(classify_he_job_type("Custodian"), "Maintenance & Service")
  expect_equal(classify_he_job_type("Executive Chef"), "Culinary")
  expect_equal(classify_he_job_type("Director of Marketing"), "Management")
  expect_equal(classify_he_job_type("Totally Unmatched Title Zyx"), "Other")
})

test_that("classify_he_faculty_category covers representative subject areas", {
  expect_equal(classify_he_faculty_category("Assistant Professor of Mathematics"), "Math")
  expect_equal(classify_he_faculty_category("Professor of English"), "Humanities")
  expect_equal(classify_he_faculty_category("Biology Instructor"), "Science")
  expect_equal(classify_he_faculty_category("History Instructor"), "History")
  expect_equal(classify_he_faculty_category("Welding Instructor"), "CTE - Trades & Engineering")
  expect_equal(classify_he_faculty_category("Spanish Instructor"), "Language")
  expect_equal(classify_he_faculty_category("Nursing Instructor"), "CTE - Health Sciences")
  expect_equal(classify_he_faculty_category("Art Instructor"), "The Arts")
  expect_equal(classify_he_faculty_category("Psychology Instructor"), "Social Science")
  expect_equal(classify_he_faculty_category("Librarian"), "Library")
  expect_equal(classify_he_faculty_category("Totally Unmatched Faculty Title"), "Uncategorized")
})

test_that("classify_he_faculty_category prevents precedence-order misclassifications", {
  # 1. Political Science & Social Science must not be stolen by Science
  expect_equal(classify_he_faculty_category("Assistant Professor of Political Science"), "Social Science")
  expect_equal(classify_he_faculty_category("Gen Ed - Social Sciences Non-Tenure Track Faculty"), "Social Science")

  # 2. Health Sciences must not be stolen by Science
  expect_equal(classify_he_faculty_category("Gen Ed – Health Sciences Non-Tenure Track Faculty"), "CTE - Health Sciences")
  expect_equal(classify_he_faculty_category("Instructor, General Health Sciences"), "CTE - Health Sciences")

  # 3. Zoology must land in Science, not Business & Computing
  expect_equal(classify_he_faculty_category("Asst Professor - Sensory Biology/Zoology & Physiology"), "Science")
  expect_equal(classify_he_faculty_category("Zoology/Biology Instructor"), "Science")

  # 4. Agricultural Economics must land in Business & Computing, not Trades & Engineering
  expect_equal(
    classify_he_faculty_category("Agricultural Economics & Economics Non-Tenure Track Faculty"),
    "CTE - Business & Computing"
  )

  # 5. Hospitality in College of Business must land in Culinary/Hospitality
  expect_equal(
    classify_he_faculty_category("Hospitality Instructors for the Jake Jabs College of Business"),
    "Culinary/Hospitality"
  )

  # 6. Languages and Humanities
  expect_equal(classify_he_faculty_category("Japanese Non-Tenure Track Faculty"), "Language")
  expect_equal(classify_he_faculty_category("Arabic Non-Tenure Track Faculty"), "Language")
  expect_equal(classify_he_faculty_category("Chinese Non-Tenure Track Faculty"), "Language")
  expect_equal(classify_he_faculty_category("Philosophy Instructor"), "Humanities")
  expect_equal(classify_he_faculty_category("Texts and Critics Instructor"), "Humanities")

  # 7. Trades & Architecture
  expect_equal(classify_he_faculty_category("Instructor of Architecture Non-Tenure Track Faculty"), "CTE - Trades & Engineering")
  expect_equal(classify_he_faculty_category("Commercial Driver's License Instructor"), "CTE - Trades & Engineering")
})

test_that("HE faculty category substring misfires stay fixed", {
  # "latin" inside "Gallatin College"
  expect_equal(classify_he_faculty_category("Aviation Non-Tenure Track Faculty - Gallatin College (Applicant Pool)"), "CTE - Trades & Engineering")
  expect_equal(classify_he_faculty_category("Latin Instructor"), "Language")
  # "ems" inside "Systems"
  expect_equal(classify_he_faculty_category("Information Systems Instructor"), "CTE - Business & Computing")
  expect_equal(classify_he_faculty_category("Adjunct Faculty - EMS (Workforce)"), "CTE - Health Sciences")
  # Criminal Justice ahead of bare "law"
  expect_equal(classify_he_faculty_category("Law Enforcement Academy, Non-Tenure Track Faculty"), "Criminal Justice")
  expect_equal(classify_he_faculty_category("Assistant Professor - Zoology & Physiology"), "Science")
  expect_equal(classify_he_faculty_category("Instructional Design Librarian"), "Education")
})

test_that("HE faculty category: clinical ranks, speech-language, forestry and biology (UM Interfolio, 2026-11-21)", {
  f <- classify_he_faculty_category
  # "Clinical" as a rank: the field decides.
  expect_equal(f("Clinical Assistant Professor, Communication Studies"), "Humanities")
  expect_equal(f("Clinical Assistant Professor - Educational Health Center of Wyoming"), "Education")
  # ...and still Health Sciences where the field is.
  expect_equal(f("Clinical Assistant or Associate Professor of Medicine, Family Medicine Residency of Western Montana"), "CTE - Health Sciences")
  expect_equal(f("Adjunct Nursing Clinical Instructor (CRRN)"), "CTE - Health Sciences")
  expect_equal(f("Clinical Lab Specialist I (On-Call), Curry Health Center"), "CTE - Health Sciences")
  expect_equal(f("Clinical Professor, Assistant - Wyoming Institute for Disabilities"), "CTE - Health Sciences")
  expect_equal(f("Assistant or Associate Professor, School of Speech, Language, Hearing, and Occupational Sciences"), "CTE - Health Sciences")
  expect_equal(f("Assistant Professor of Silviculture, Department of Forest Management, W.A. Franke College of Forestry and Conservation"), "Science")
  expect_equal(f("Assistant Professor, Division of Biological and Biomedical Sciences"), "Science")
  expect_equal(f("Director and Professor/Associate Professor Flathead Lake Biological Station, University of Montana"), "Science")
  # Business's "management" elsewhere is unchanged.
  expect_equal(f("Assistant Professor of Management Information Systems, College of Business"), "CTE - Business & Computing")
})

test_that("HE faculty category: Utah's medical, nursing and CTE titles, and coded departments (2026-12-10)", {
  f <- classify_he_faculty_category
  h <- "CTE - Health Sciences"
  expect_equal(f(c("BSN Instructor- Per Diem", "PN Instructor - Full Time", "Adjunct Professor - MSN",
                   "Adjunct, SLTech Practical Nurse Program", "Adjunct, Occupational Therapist Assistant",
                   "Pediatric Surgeon - Assistant Professor", "Radiation Oncologist, Assistant or Associate Professor",
                   "School of Dentistry-Community Dentistry Faculty", "Epidemiology Faculty in Infectious Disease Dynamics",
                   "Department of Neurology, Division of Vascular Neurology seeking Neurologist, Assistant Professor to Professor",
                   "General Practice Residency Clinical Faculty", "Nurse Education Instructor")), rep(h, 12))
  # Veterinary surgery and biology research stay Science.
  expect_equal(f(c("Assistant, Associate, or Full Professor of Large Animal Surgery",
                   "Faculty Position in Cancer Biology, Department of Oncological Sciences",
                   "Assistant or Associate Professor in Remote Sensing & Land Cover Analysis")), rep("Science", 3))
  expect_equal(f(c("Nail Technician Instructor", "Lecturer – Automation and Controls", "Adjunct Instructor - Mechatronics",
                   "Substitute Fabrication and Fitting Instructor")), rep("CTE - Trades & Engineering", 4))
  expect_equal(f(c("Adjunct, Fashion", "Assistant Professor of Percussion", "String Project Teacher")), rep("The Arts", 3))
  expect_equal(f(c("Afterschool Educator", "Student Teaching Supervisor-Adjunct")), c("Extension/Outreach", "Education"))
  expect_equal(f("Adjunct, Family & Human Studies"), "Human Services")
  expect_equal(f("Adjunct Instructor - Portuguese"), "Language")
  expect_equal(f("Aquatics/Safety-Swim Instructor"), "Physical Education")
  expect_equal(f("Assistant/Associate/Professor (Lecturer) for the QAMO Division"), "CTE - Business & Computing")
  expect_equal(f("University Faculty Crime Scene Investigation"), "Criminal Justice")
  expect_equal(f("Assistant Professor in the Department of City & Metropolitan Planning"), "Social Science")
  # "environMENTAL HEALTH" is not mental health; "aquatic" ecology is not swimming; an artist residency is not medical.
  expect_equal(f("Assistant Professor, Occupational and Environmental Health"), h)
  expect_equal(f("Assistant Professor - Zoology & Physiology (Aquatic Ecosystem Ecology)"), "Science")
  expect_equal(f("Mental Health Counseling Instructor"), "Human Services")
  expect_equal(f("Manager, Jentel Artist Residency"), "Uncategorized")

  # A title naming no discipline takes its coded department's; a title that names one keeps it; a plain place
  # Location is never read.
  expect_equal(f(rep("Assistant Professor", 6),
                 c("00196 - Health & Kinesiology", "00228 - Dermatology", "01502 - Department of Biochemistry",
                   "00246 - Human Genetics", "01721 - PHS - BIOSTATISTICS", "00965 - Occ. Environmental Health")),
               c("Physical Education", h, "Science", "Science", "Math", h))
  expect_equal(f("Assistant Professor of Mathematics", "00196 - Health & Kinesiology"), "Math")
  expect_equal(f(c("Assistant Professor", "Assistant Professor", "Assistant Professor"),
                 c("Logan, UT", NA, "Crow Agency, MT")), rep("Uncategorized", 3))
  expect_equal(f(character(0), character(0)), character(0))
  expect_identical(f(c("Biology Instructor", "Assistant Professor")),
                   f(c("Biology Instructor", "Assistant Professor"), NULL))
})

test_that("HE: a college's children's teachers are staff; afterschool and youth educators Extension (2026-12-10)", {
  jt <- classify_he_job_type(c("Preschool Teacher (Fixed Term)", "Teacher, Early Childhood I or II", "Elementary Teacher",
                               "Substitute Teacher", "Assistant Professor - Elementary Literacy Education",
                               "Early Childhood Education Instructor", "Elementary Teacher Education Faculty"))
  expect_equal(jt, c(rep("Support Services", 3), rep("Instructor/Teacher/Faculty", 4)))
  expect_equal(classify_he_faculty_category(c("4-H Afterschool Teacher", "Afterschool Educator- Blanding",
                                              "Part-Time Youth and Family Educator")), rep("Extension/Outreach", 3))
})

test_that("HE faculty category: Language needs whole tribal-language words next to 'language'; Latin American is not Latin (2026-12-10)", {
  f <- classify_he_faculty_category
  expect_equal(f(c("Assistant Professor of Fiction Writing and Screenwriting", "Afterschool Educator- Montezuma Creek",
                   "Adjunct Faculty - History- Cheyenne Wyoming", "Asst Professor - Latin American History",
                   "Adjunct Instructor, Electrical Apprenticeship (Cheyenne)", "Event Staff - Crowd Manager",
                   "Edith Bowen Laboratory School Substitute Teacher")),
               c("Humanities", "Extension/Outreach", "History", "History", "CTE - Trades & Engineering", "Uncategorized",
                 "Education"))
  expect_equal(f(c("Crow Language Instructor", "Instructor of Cheyenne Language", "Lakota Language and Culture Instructor",
                   "Navajo Language Teacher", "Latin Instructor", "German Non-Tenure Track Faculty (Applicant Pool)")),
               rep("Language", 6))
})

test_that("HE faculty category: games teaching is computing, games and human values Humanities (2026-12-10)", {
  f <- classify_he_faculty_category
  bc <- "CTE - Business & Computing"
  expect_equal(f(c("Associate/Full Professor in Perception and Cognition in Games",
                   "Associate/Full Professor in Teams in Game Development, Game Play, and/or Esports",
                   "Assistant Professor (Lecturer) in Game Design",
                   "Associate Professor in Game Design in the Division of Games",
                   "Assistant Professor (Lecturer) in Game Engineering"),
                 rep("01508 - Games", 5)), rep(bc, 5))
  expect_equal(f("Assistant Professor", "01508 - Games"), bc)
  expect_equal(f("Assistant Professor in Games and Human Values", "01508 - Games"), "Humanities")
  expect_equal(f(c("Graphic Design Instructor", "Mechanical Engineering Faculty")),
               c("The Arts", "CTE - Trades & Engineering"))
})

test_that("HE faculty category: Utah college codes, SUU departments, health-only colleges (2026-12-10)", {
  f <- classify_he_faculty_category
  h <- "CTE - Health Sciences"
  expect_equal(f(c("Career-line Faculty Positions, Rank Dependent on Qualifications", "Research Assistant Professor",
                   "Associate Instructor"),
                 c("02387 - CON - UEEPP Division", "00988 - HSSAL DIVISION", "00166 - CSW - ACADEMICS")),
               c(h, h, "Human Services"))
  # A code is spelled out only at its place in a department, never in a title.
  expect_equal(f("Con Artist Studies Lecturer"), "Uncategorized")
  expect_equal(f(c("Assistant Professor - FLHD, Tenure Track", "FW Line Instructor I", "RW Line Instructor I",
                   "Assistant Professor (Lecturer) for Quest")),
               c("Human Services", "CTE - Trades & Engineering", "CTE - Trades & Engineering", "Uncategorized"))
  expect_equal(f("Assistant Professor (Lecturer) for Quest", "00023 - Quest Learning Community"), "Education")
  # A health-only college's discipline-less faculty postings are health; a title that names a field keeps it; other
  # colleges are untouched.
  expect_equal(f(c("Adjunct Faculty", "Faculty, SLPD", "General Application - Professor (Full Time)",
                   "Adjunct Faculty - Statistics", "Adjunct Faculty"),
                 institution = c("Rocky Mountain University of Health Professions",
                                 "Rocky Mountain University of Health Professions",
                                 "Joyce University of Nursing and Health Sciences",
                                 "Joyce University of Nursing and Health Sciences", "Westminster University")),
               c(h, h, h, "Math", "Uncategorized"))
  expect_equal(f("Adjunct Faculty", institution = "Noorda College of Osteopathic Medicine"), h)
  expect_equal(f("Adjunct Faculty", institution = NA), "Uncategorized")
})

test_that("HE faculty category: MT/WY leftovers and uncoded departments (2026-12-10)", {
  f <- classify_he_faculty_category
  expect_equal(f(c("Teacher", "Lead Teacher", "Substitute Teacher", "Adjunct Instructor, ACES",
                   "Part Time HSE/ELA Instructor", "College Career & Readiness Center (CCRC) Coordinator/Instructor")),
               rep("Education", 6))
  expect_equal(f("Teacher of Record, Nursing"), "CTE - Health Sciences")
  expect_equal(f("Adjunct Instructor, Essential Systems Technology"), "CTE - Trades & Engineering")
  expect_equal(f("Outdoor Adventure Leadership Instructor"), "Physical Education")
  # The title decides before a department: Northwest College's ski courses sit in "Life & Health Science".
  expect_equal(f("Adjunct - Instructor of Ski Area Operations Courses", "Life & Health Science"), "Physical Education")
  expect_equal(f(c("Assistant Professor or Associate Professor", "Assistant Professor of Foundations"),
                 c("Metallurgical & Materials Engineering", "Educational Theory & Practices")),
               c("CTE - Trades & Engineering", "Education"))
  # A place is never read as a department, even one that names a rule's word.
  expect_equal(f(c("Adjunct", "Adjunct", "Adjunct Faculty Pool"), c("Cheyenne, WY", "Crow Agency", "Office of Academics")),
               rep("Uncategorized", 3))
})

test_that("HE job type keeps staff and child-center aides out of faculty", {
  expect_equal(classify_he_job_type("Classroom Aide/Substitute Teacher (Part-Time)"), "Support Services")
  expect_equal(classify_he_job_type("Academic Instructional Technologist"), "Professional")
  expect_equal(classify_he_job_type("Instructional Professor, Assistant - Organizational Behavior"), "Instructor/Teacher/Faculty")
  expect_equal(classify_he_job_type("Postdoctoral Researcher"), "Research & Science")
  expect_equal(classify_he_job_type("Livestock Judging Coach/Recruiter"), "Coaching or Athletics")
  expect_equal(classify_he_job_type("Academic Support Center (ASC) Assistant Director"), "Management")
  expect_equal(classify_he_job_type("Student Assistant, Music"), "Student Positions")
  expect_equal(classify_he_job_type("Barista, Café 1968 (Part-Time)"), "Culinary")
})
test_that("classify_he_job_type handles Utah HE physician, student, management, production, and tenure-track titles", {
  expect_equal(classify_he_job_type(c(
    "UU Student - Research",
    "PS UU Student - Research",
    "Student - Treasury Services Intern",
    "Student Office Worker",
    "OCHE Intern",
    "Academic General Pediatrician",
    "Hospitalist",
    "Pediatric Cardiac Intensivist",
    "Medical Coders",
    "PS Occupational Therapist",
    "Open Rank, Tenure Track Position",
    "Tenure Track Position in Nursing",
    "Janet Q. Lawson Endowed Chair in Nursing",
    "Department Chair",
    "Administration Management",
    "Operations Management - Division/Business Unit (Non-Executive)",
    "2027 USF AEA Stage Management",
    "2027 Costume Shop Staff",
    "2027 USF Stage Crew",
    "Child Care Provider II, Jordan Campus Child Care, Part Time",
    "Welding Workforce Trainer (Part Time)",
    "Gardeners",
    "Customer Service Representatives"
  )), c(
    "Student Positions",
    "Student Positions",
    "Student Positions",
    "Student Positions",
    "Student Positions",
    "Healthcare",
    "Healthcare",
    "Healthcare",
    "Healthcare",
    "Healthcare",
    "Instructor/Teacher/Faculty",
    "Instructor/Teacher/Faculty",
    "Instructor/Teacher/Faculty",
    "Administration",
    "Management",
    "Management",
    "Support Services",
    "Support Services",
    "Support Services",
    "Support Services",
    "Professional",
    "Maintenance & Service",
    "Staff"
  ))
  # Bare "Management" stays with specialists (UW titles, archive diff 2026-12-02).
  expect_equal(classify_he_job_type(c(
    "Textbook Management Specialist (Part Time Benefited)",
    "Library Specialist - Resource Discovery and Management Division, UW Libraries"
  )), c("Professional", "Professional"))
  # Utah moves checked 2026-12-02: bare "Management" doesn't take an intern (it keeps v0.150.0's bucket);
  # work-study child care stays a student job.
  expect_equal(classify_he_job_type(c(
    "Construction Management Marketing/Events Intern",
    "SLCC Student only, Work Study, Child Care Provider (South City Campus or Jordan by choice)P/T"
  )), c("Professional", "Student Positions"))
})

test_that("classify_he_job_type separates full-time faculty from adjunct and part-time roles", {
  expect_equal(
    classify_he_job_type(c(
      "Assistant Professor of Biology",
      "Adjunct Instructor, Biology",
      "Part-Time Mathematics Instructor"
    )),
    c(
      "Instructor/Teacher/Faculty",
      "Adjunct/Part-Time Faculty",
      "Adjunct/Part-Time Faculty"
    )
  )
})

test_that("a bare 'Part-Time' with no faculty-role word doesn't get counted as adjunct faculty (MT examples)", {
  # Regression: the Adjunct/Part-Time rule used to match on "Part-Time"
  # alone, so real non-faculty postings like a part-time custodian or a
  # part-time development officer were miscounted into the faculty pool.
  # It should still fall through to whatever role the title actually names.
  expect_equal(
    classify_he_job_type(c(
      "Custodian 1-Part-Time",
      "Major Gift Officer – Part-time",
      "Part-Time Clinical Resource Registered Nurse (CRRN)",
      "Part Time Faculty"
    )),
    c(
      "Maintenance & Service",
      "Professional",
      "Healthcare",
      "Adjunct/Part-Time Faculty"
    )
  )
})
