# edjobs 0.204.1

* rvest 1.1.0 (released December 2026): `html_text2()` now keeps the space between inline elements, so Google Sites and
  Apptegy section headers that run together ("(Full Time) Classified Positions: ...") were no longer split and a title
  after one was lost (Swan River, MT). The shared title reader (`apptegy_title_lines()`) splits them either way. MT, WY and
  UT fixture suites give the same postings on rvest 1.0.5 and 1.1.0 with it and MT's Brockton rule change.
* Docs: `MAINTAINING.md` added; README, DESCRIPTION and vignettes brought up to date.

# edjobs 0.204.0

* The CCD school directory comes from NCES's own files too (step 2 of the rebuild on the agencies' files; Urban
  Institute's robots.txt disallows `/api/`). `fetch_ccd_school_directory()` keeps its arguments and Urban's column names,
  so the free/reduced-price lunch share, the district towns' school towns and Wyoming's school-level staffing are
  unchanged (`ccd_nces_schools.R`): NCES CCD school directory, membership, staff and lunch program eligibility files,
  with the Bureau of Indian Education's schools located in the state (St. Stephens Indian School, WY), as before.
  Measured on 2024-25 against the committed tables built from Urban's 2024 (MT/WY/UT): lunch shares (MT 195, WY 43,
  UT 118) and school towns (484, 63, 161) identical; school-level enrollment identical and teacher FTE with NCES's
  decimals where Urban truncated to a whole number (23.55, not 23), as for districts in 0.203.0.
* NCES's school membership CSV is 2.3 GB unzipped, which R's `unz()` can't read, so the school files are streamed
  through the `unzip` and `awk` programs (on GitHub's runners and macOS).
* Each year read is kept in the state's extract `ccd_schools.csv` in the app folder (`weekly-run.yml` commits it); a
  run downloads a year's files (about 225 MB) only when NCES lists different ones. The extract keeps the newest 6 years
  read.
* `district_towns.csv`'s retrieved-date key is "NCES CCD" (both its sources are NCES's now).
* Removed: `CCD_SCHOOL_DIRECTORY_ENDPOINT` and the Urban request for BIE rows (`with_ccd_bie_rows()`).

# edjobs 0.203.0

* The CCD district directory comes from NCES's own files (Mike 2026-12-14: Urban Institute's robots.txt disallows
  `/api/`, which every Urban call used; rebuild on the agencies' files for the best data). `find_latest_ccd_directory_year()`
  keeps its result (Urban's column names, BIE districts located in the state included), so the MT crosswalk, the
  district towns, the profile files' teacher FTE / enrollment and WY's school-level step are unchanged
  (`ccd_nces.R`): NCES CCD directory, membership and staff files (`nces.ed.gov/ccd/files.asp`), county and coordinates
  from the newest NCES EDGE district geocode file at or before the CCD year. Measured on 2024-25 against the committed
  tables built from Urban's 2024 (MT/WY/UT): names, towns, counties, coordinates, enrollment and the MT crosswalk
  identical; teacher FTE keeps NCES's decimals where Urban truncated to a whole number (35.8, not 35; Mike 12-14).
* The newest year NCES lists all three files for is used: 2025-26 today, a year newer than Urban's (complete for
  MT/WY/UT; its EDGE file isn't out, so 2024-25 coordinates, and a district new in 2025-26 has none until it is).
* Each run asks NCES's file list (small requests) and downloads the national files (about 80 MB) only when they differ
  from the ones behind the state's extract `ccd_districts.csv` in the app folder, which `weekly-run.yml` commits.
* The pre-flight canary checks NCES's CCD file list instead of Urban's CCD directory (`validate_nces_ccd()` replaces
  `validate_urban_ccd()`). Teacher FTE's source is "NCES Common Core of Data (nces.ed.gov/ccd)", retrieved-date key
  "NCES CCD" (the footer reads both keys). The CCD school directory (lunch share, school-level staffing, school towns)
  is still Urban's: next.

# edjobs 0.202.1

* `weekly-run.yml` commits `boards_not_read.csv` (0.201.0's file for the Data tab card "Job boards not read, or read in
  part"). MT's 2026-12-14 run wrote it but no commit list named it; a new untracked file draws no "not in its commit
  list" warning, so the card never appeared. The data branch publishes every csv on main, so committing is enough.
* The live dashboard check reads the state's own dashboard without the robots.txt check (`fetch_live_page()`).
  Connect Cloud's robots.txt is `Disallow: /`, so from 0.200.0 every live check failed "Not requested" (MT's
  2026-12-14 check, issue #234 there). This monitors the state's own app; it isn't reading a site's pages.

# edjobs 0.202.0

* Weekly updates (Mike 2026-12-13, low-upkeep mode): the dashboard text says each update is weekly ("read weekly",
  "per update (weekly)"); the K-12 and higher-ed trend notes say "twice a week from 2026-11-17 to December 2026".
  `LAST_SEEN_NOTE` says boards are checked at each weekly update and that many were also checked daily until December
  2026. README: weekly cadence, presence.yml run by hand, robots.txt obeyed with the PeopleAdmin feed exception.
* `weekly-run.yml` gains input `presence_scheduled` (default true). A state that stops scheduling presence.yml passes
  false, and the presence-age check (a presence branch more than 3 days old goes in the drift issue) is skipped.

# edjobs 0.201.0

* Boards not read, listed (Mike 2026-12-13: a per-state list of the boards the dashboard doesn't read, with the reason
  and a link). New registry platform `ROBOTS_PLATFORM` ("RobotsTxt"): a board whose robots.txt asks crawlers not to
  read it; no state lists it among its platform groups, so it isn't requested. New tier `ROBOTS_COVERAGE`: hidden
  posting figures like `NOT_READ_COVERAGE` (`mask_not_read_counts()`, `is_not_read()`).
* `boards_not_read()` / `write_boards_not_read()`: registry boards whose platform is in `BOARD_NOT_READ_REASONS`
  (RobotsTxt, Paused, NotRead; PeopleAdmin as "read in part": feed only since 0.200.0) to the app's
  `boards_not_read.csv`, with name, sector, reason and the board's link. `read_dashboard_tables()` reads it, and the
  Data tab shows it as a card ("Job boards not read, or read in part"; `boards_not_read_card()`, rendered by
  `dashboard_server_shared()` as `output$boards_not_read_ui`), hidden when the file is missing or empty.

# edjobs 0.200.0

* robots.txt is obeyed (Mike 2026-12-13). Every request `edjobs_request()` builds first reads the host's robots.txt,
  once per R process (counted and paced like any request; a 4xx, an HTML page or no answer is read as no rules, as
  RFC 9309 says). A URL its rules (the group naming `edjobs`, else `*`) disallow is not requested: the error says
  "Not requested: <host>'s robots.txt asks crawlers not to read <path> (<rule>)." (class
  `edjobs_robots_disallowed`; not "HTTP 403", so the board isn't badged as having refused). A host's Crawl-delay paces
  it. The request log gains `Robots` ("disallowed" for a host that had a URL skipped). Off under testthat and in
  zero-request rehearsals unless option `edjobs.robots` is set. Measured 2026-12-13 on every URL the three states
  read (claude-notes/2026-12-13_robots-measure): PeopleAdmin's hosts, UKG Ready's (secure7.saashr.com) and five
  Edlio school sites disallow all crawlers; nothing else the readers use.
* Feed exception (Mike 2026-12-14, option a): a job board's public feed is read as a feed reader would, one request a
  run, though robots.txt disallows it (`ROBOTS_FEED_EXCEPTIONS`: PeopleAdmin's `/postings/search.atom`). Its posting
  pages stay unrequested: `carry_posting_pages()` skips pages robots.txt disallows ("N page(s) not requested:
  robots.txt disallows them"), and a page saved in `posting_records.csv` before stays carried. New PeopleAdmin
  postings keep title, link, posted date and department, without pay or closing date. A site owner who objects ends
  the exception for that host.
* Chrome page loads go through the same check (`edjobs_navigate()`, internal): the Apptegy, Tyler Munis, Chrome text
  board, LLM-extract and posting-status readers. A load is counted for its host, and two loads on one host are at
  least the vendor gap or the host's Crawl-delay apart.
* `request_counts()` no longer errors before any request (0 hosts), and robots.txt is never fetched offline.
* Not yet pinned by the states: the boards robots.txt fully disallows (MT Broadview, Canyon Creek, Sun River Valley;
  WY Cheyenne Classical, Wyoming Classical; UT's five UKG Ready colleges) would fail each update until their
  registries stop reading them.

# edjobs 0.199.0

* New platform `DirectEmployers`: `fetch_directemployers_postings()` reads a DirectEmployers-hosted job site through
  its search API (`/api/v1/solr/search`, 40 jobs a page, 2 s apart), keeping one employer's jobs (the registry's
  `Institution`). Each job carries its PeopleAdmin posting's text, read with the PeopleAdmin page parsers, so titles,
  departments, dates and pay come out as `fetch_peopleadmin_atom()` gave them. For the University of Utah
  (employment.utah.edu, the university's own job site): utah.peopleadmin.com's robots.txt disallows crawlers, the
  site's allows all but feeds (Mike 2026-12-13: obey robots.txt, keep every board we ethically can). Measured
  2026-12-14 on the 33 pages (no other requests): 800 University of Utah jobs (512 "University of Utah Health"
  hospital jobs, never on PeopleAdmin, left out); 799 of the 801 postings in Utah's 2026-12-12 archive found, with
  the same title, open date, closing date, department and pay (473 with pay on both sides); the other 2 closed
  since. 33 requests a week (PeopleAdmin: the feed, plus one page per new posting since 0.198.0). Links point to the
  university's site (`https://employment.utah.edu/<place>/<title>/<id>/job/`, the site's own sitemap links). A job
  with no Open Date (10 of 800) takes the day the site first listed it, in the state's time zone.
* New exported parser `parse_directemployers_search()`.

# edjobs 0.198.0

* Request limits, step 2 (Mike 2026-12-13). Utah's 2026-12-12 update sent 802 requests to utah.peopleadmin.com and
  412 to www.schooljobs.com, one posting page each, 0.3 s apart; 94% of the PeopleAdmin and NEOGOV pages in each
  state's latest update (MT, WY, UT archives) had been read the update before.
  * `fetch_peopleadmin_atom()` and `fetch_neogov_postings()` carry a posting page read in an earlier run forward from
    `posting_records.csv`, as Workday does since 0.197.0, through the new internal `carry_posting_pages()`. Only new
    postings' pages are requested, 2 s apart (`detail_delay`, was 0.3). A board's first read (nothing of it saved,
    or `EDJOBS_POSTING_RECORDS` unset) keeps 0.3 s (`first_delay`), and so does a backlog too big for 300 s at 2 s
    (`max_wait`), so the render stays within its time limit. A page that fails, or a NEOGOV page with no posted date,
    isn't saved and is read next run; once a vendor is stopped (403/429) its other pages aren't tried. Not seen any
    more: a later change to a saved page (edited pay, an extended closing date). The first update on this version
    reads every page once.
  * `posting_records.csv` gains `Page_Places` (PeopleAdmin); a file without it reads with it blank.
  * Every request `edjobs_request()` builds is throttled per vendor (`httr2::req_throttle()`, realm = the vendor):
    at least 0.5 s between two requests to one vendor (option `edjobs.request_gap`; off under testthat). Chrome page
    loads aren't covered.
  * `weekly-run.yml`: the render step copies `posting_records.csv` into the day's saved results, and a re-run that
    reuses them restores it, so a failed attempt's page reads are kept (the gap noted with 0.197.0).

# edjobs 0.197.1

* `live_check_autofix_step()`: a PR body's issue references count only when bare (`#7`) or naming the PR's own
  repository (`owner/repo#7`). It read every `#n`, so `bostickmike/edjobs#214` in a state PR body was looked up as
  the state repo's issue 214. New internal `issue_refs_in_body()`; state PR bodies can cite edjobs PRs as
  `bostickmike/edjobs#n` again.

# edjobs 0.197.0

* Workday job records are read once (Mike 2026-12-13). Utah's 2026-12-12 run read Ensign College's 13 Workday
  records twice (attempt 1 at 16:46 MT, later cut off by the render cap; attempt 2, a full re-scrape, at 18:28), and
  the second time the tenant answered HTTP 429 at the 10th record, so 4 of its 13 postings kept only the list's dates (posted date 9 of
  13, 12 of 13 on 12-09), though all 13 were the postings read on 12-09. `fetch_workday_postings()` now carries a
  record read in an earlier run forward from `posting_records.csv` (`read_posting_records()`,
  `save_posting_records()`; new R/posting_records.R) and requests only postings not read before, 10 s apart (was 3).
  After a 429 the saved records still fill their rows; the unread ones are read next run. A board's records are pruned
  to the postings it still lists. The weekly run's scrape step sets `EDJOBS_POSTING_RECORDS` and commits the file;
  unset (tests, a Mac session), every record is requested and nothing is saved. Not seen any more: a later change to
  a saved record (closing date, pay); `Read_Date` is kept for a refresh rule if that matters. The first run on this
  version reads every record once (Ensign 13; BYU stays list-only, `UT_WORKDAY_LIST_ONLY`).

# edjobs 0.196.3

* `pr-tests.yml` and `weekly-run.yml`: the closed-proxy variables are set in lowercase only. Actions reads `env` keys
  case-insensitively, so 0.196.0 setting both `http_proxy` and `HTTP_PROXY` made both files invalid: every run that
  called them failed in 0 s (the states' `pin-0.196.2` PR checks, and edjobs' own pushes). curl reads all four
  lowercase names. A test now fails on any workflow `env` block that repeats a name in another case.

# edjobs 0.196.2

* `rehearse()` offline: `EDJOBS_OFFLINE` and the replay variables are exported on lines of their own. 0.196.1 put
  them before the command as `VAR=value cmd`, a bash syntax error before a step that starts with `for` or `if`, so
  those steps (the pre-run snapshot, the spells, the schema check, ...) failed in 0 s. A test now runs `bash -n` on
  every step's offline command.

# edjobs 0.196.1

* `rehearse()` offline: the test suites get the closed proxy but not `EDJOBS_OFFLINE`, which every other step still
  gets. The suites' tests build requests with `edjobs_request()` against mocked responses, and offline mode refused
  them (Utah's first offline rehearsal, 2026-12-12: `test-no-feed-pipeline.R` errored in both suites; behind the proxy
  alone the suite passes, 253 tests, with no request).

# edjobs 0.196.0

* Rehearsals make no requests (Mike 2026-12-12). `rehearse()` replays saved results by default
  (`replay = "latest"`: the newest `scrape-cache-*` artifact of the state's weekly runs, downloaded with `gh`; or a
  folder; `"none"` replays nothing, an offline smoke test of the steps after the render). The render takes them with
  `EDJOBS_SCRAPE_REPLAY_DATE` (the replayed run's date, so another day's results count). Every step runs offline:
  `EDJOBS_OFFLINE=true` makes `edjobs_request()` fail with class `edjobs_offline` ("Not requested: offline ..."),
  browser sessions started after edjobs loads use a proxy on a closed local port (`.onLoad`), and curl's proxy
  variables point there too. The API canary and the live corroboration are skipped; the log counts the sources the
  saved results lacked. `live = TRUE` scrapes for real, as before.
* CI makes no requests: the test-suite steps of `pr-tests.yml` and `weekly-run.yml` run with curl's proxy on a closed
  local port (loopback still connects for the app boot smoke), so a test that would reach a site fails. Measured
  2026-12-12 with every suite behind that proxy: edjobs, Montana and Utah made none; Wyoming's
  `test-pipeline-orchestration-dryrun.R` requested WyoTech's Paylocity board on every run (fixed there first).

# edjobs 0.195.0

* A re-run requests only what failed (Mike 2026-12-12: "reruns only rerun on the sites where the scrape failed").
  With `EDJOBS_SCRAPE_CACHE` set, `safe_scrape()` saves each source's result (ok or empty; an error is not saved),
  `check_posting_pages()` each page's status (a failed check is not saved) and `refresh_schoolspring_endings()` its
  table, as each finishes (`R/scrape_cache.R`; written to a temporary file and renamed, so a killed run leaves no
  partial entry). With `EDJOBS_SCRAPE_REUSE=true` they take today's saved result instead of requesting it again; an
  entry from another day is ignored. Utah's 12-12 re-run had sent 2,045 requests to 64 hosts a second time.
* `weekly-run.yml`: the render saves results to `/tmp/edjobs_scrape_cache` (that step only, so the test suite and the
  checks neither write nor read them), uploaded as `scrape-cache-<run id>-<attempt>` whether the render passed or
  not (3 days). A new step before the render restores the newest such artifact from today (Mountain date, same
  branch), from this run's earlier attempt or an earlier run, so "Re-run failed jobs" and the day's later cron after a
  failure request only the sources that errored or never ran. `full_scrape: true` requests everything.

# edjobs 0.194.0

* `perform_with_retry()` gives each attempt a 90 s timeout (`PERFORM_TIMEOUT_SECS`; the `timeout` argument, `NULL`
  for none) when the request sets none of its own; a caller's `req_timeout()` still wins. A server that stops
  answering now fails that board for the week instead of holding the update: Utah's 2026-12-12 update spent 977 s
  on Morgan School District's two pages (1 s on 12-09) and was stopped at the workflow's 40-minute cap, with nothing
  committed. The pages took 31 s each when timed that evening.

# edjobs 0.193.0

* The first HTTP 403 or 429 from a vendor (or from a host no vendor in `REQUEST_VENDORS` owns) stops it for the rest
  of the R process: the update's render, the presence check or the drift check. `edjobs_request()` then fails with
  an `edjobs_vendor_stopped` error ("Not requested: <vendor> refused an earlier request in this update (HTTP 429
  from <host>)."), which the readers log as that board's failure; it doesn't start "HTTP 403", so a skipped board
  isn't badged as refusing. One message names each stop. Measured on every update to 2026-12-11 (MT 19, WY 9, UT 5):
  each 403/429 came from a host serving one board, so no other board would have been lost; the one multi-board case
  is Workday, where BYU's 12-09 429 would have skipped Ensign College's board that day too.
* `edjobs_req_error()` replaces `httr2::req_error()` on edjobs requests (`req_error()` replaces the whole error policy,
  dropping the check); the six callers moved, and a test fails on any other `req_error(` in `R/`.
* `request_counts()` and the request log gain `Skipped` (requests not made because the vendor was stopped) and
  `Stopped_By`; `stopped_vendors()` lists the stops. Off under testthat unless `edjobs.stop_refused_vendors` is set.

# edjobs 0.192.0

* `BLOCKED_COVERAGE` is now "Board refused automated requests" (was "Board blocked automated requests in the latest
  update"), and `blocked_boards_note()` starts "The job boards of ... refused automated requests": a board a state no
  longer requests because it refused (Montana's `Paused` platform, 2026-12-11) gets the same badge, so the text no
  longer says when. The note still reads the earlier value in a profile file published before the next update.

# edjobs 0.191.0

* Every request edjobs builds goes through `edjobs_request()` (new, `R/request_guard.R`): it sends an honest
  User-Agent, `edjobs_user_agent()` ("Mozilla/5.0 (compatible; edjobs/<version>; +https://github.com/bostickmike/edjobs)"),
  and counts the request by host and vendor (`request_counts()`, `REQUEST_VENDORS`, `request_vendor()`). The fixed
  "Chrome 120 on Mac" string 18 readers sent (`POSTING_STATUS_UA`, removed) is what bot detection looks for in a curl
  connection; measured 2026-12-11 on GitHub Actions, all 130 boards read that way (MT 90, WY 9, UT 31, TedK12
  included) gave the same postings to the honest one. The aim: not pushing the job-board vendors many employers
  share into tightening access (no bursts, limits per site and vendor; pace limits next, set from these counts).
* With `EDJOBS_REQUEST_LOG` set, each R process appends its counts to that file at exit (`write_request_counts()`;
  not under testthat). `weekly-run.yml` and `presence.yml` set it and upload `request-log-<run id>`.

# edjobs 0.190.0

* New reader for Oracle Taleo career sections, for Nevada (`fetch_taleo_postings()`, `parse_taleo_jobs()`,
  `parse_taleo_portal_id()`; registry `Platform` "Taleo", Posting_Source "Taleo (direct district board)"). It reads a
  section's portal id from its page, then the public JSON list 25 jobs a page, 1 s apart, with the `tz` header the
  page itself sends (without it the endpoint answers 500). `Job_Link` (K-12) or `Feed_URL` (colleges) is one
  section's search page; `Platform_Key` lists the sections to read on that host. Clark County School District
  (309,394 students, 64% of Nevada's) lists 2 licensed, 3 support staff, 4 administrative/professional, 5
  substitute pools, 7 extra-duty; live 12-11: 202 + 169 + 16 + 3 + 477 jobs. Section 7 is 475 volunteer sign-ups
  (462 posted before 2026), so Clark's row reads "2 3 4 5". Taleo's `totalCount` can exceed the jobs it serves
  (section 2: 210 counted, 202 served, no repeats across pages). Clark's postings state no pay.

# edjobs 0.189.1

* NEOGOV: since 2026-12-10 schooljobs.com's redirect of an agency's list fragment to governmentjobs.com drops the
  query string, and governmentjobs.com answers with HTTP 400. Ogden-Weber Technical College (`otech`, Utah) and LCCC
  (`lcccwy`, Wyoming: 69 postings on 12-08) came back empty. `fetch_neogov_postings()` now reads the list on the
  domain the agency's careers page lands on (`neogov_agency_base()`): live 12-11, otech 7 postings, lcccwy 71 (67 of
  them the 12-08 archive's links); the other ten agencies stay on schooljobs.com. Found in Utah's rehearsal.

# edjobs 0.189.0

* Registry rows take `Title_Pattern` (keep only postings whose title matches) and `Title_Exclude` (drop them), on any
  platform, through [keep_title_postings()] in `run_scraper_call()` (the weekly run, the presence check, live checks).
  For a school whose jobs are posted on another employer's board: Utah's Edith Bowen Laboratory School, a public
  charter (NCES 4900070) run by Utah State University, posts on USU's iCIMS portal; its K-12 row keeps the titles
  naming it, USU's college row drops them, so each job is counted once (Mike, 2026-12-10). The iCIMS spec reads a K-12
  row's `Job_Link` when it has no `Feed_URL`.
* A college's children's teachers (campus preschools and child centers: "Preschool Teacher", "Teacher, Early
  Childhood", "Elementary Teacher") are Support Services, not faculty; a college's own "Substitute Teacher" stays
  faculty. Afterschool and youth educators ("Afterschool Educator", "Part-Time Youth and Family Educator") are
  Extension/Outreach, like 4-H. Archive replay over all three states: 7 HE titles change job type, 7 change category.

# edjobs 0.188.0

* Faculty Language rule matched pieces of words and place names: "Screenwriting" ("cree"), "Montezuma Creek",
  "History- Cheyenne Wyoming", "Electrical Apprenticeship (Cheyenne)", "Crowd Manager". A tribal language name
  (`HE_TRIBAL_LANGUAGE`, now also Navajo, Diné, Ute, Paiute, Goshute) counts only as a whole word within a few words of
  "language"; "Latin American" is not Latin. A laboratory school is Education (USU's Edith Bowen Laboratory School was
  Science). Archive replay over all three states: 13 HE titles move, each intended; K-12 none. Committed faculty
  postings: Utah 4 (16 rows), Wyoming 4 (46 rows), Montana none.

# edjobs 0.187.0

* Games teaching is computing (Mike, 2026-12-10): a faculty title naming games, esports, or game design,
  engineering, development, programming, art or studies is CTE - Business & Computing, ahead of The Arts' "design" and
  Trades' "engineering". "Games and Human Values" is Humanities. Read from the University of Utah's Division of Games
  postings: five of six ask for a computer science degree or game-engine scripting, and Human Values a philosophy
  PhD. Moves: Utah 6 postings (30 rows: 3 from Uncategorized, 2 from The Arts, 1 from Trades & Engineering); Montana
  and Wyoming none.

# edjobs 0.186.1

* "Ski Area Operations" (Northwest College) is Physical Education: 0.186.0's department reading put it in Health from
  its division, "Life & Health Science". Found in Wyoming's 0.186.0 reclassify (9 rows).

# edjobs 0.186.0

* Utah's faculty postings: Uncategorized 4.3% -> 2.3% (14 of 598), each move checked against the posting's own page.
  `classify_he_faculty_category()` gains `institution`: a college that teaches only health fields ("University of
  Nursing", "University of Health Professions", "College of Osteopathic Medicine" in its name) puts its
  discipline-less postings in CTE - Health Sciences. The University of Utah's college codes in a department are
  spelled out (`HE_DEPARTMENT_CODES`: CON and HSSAL nursing, CSW social work, SOD dentistry). Title rules: SUU's
  Family Life & Human Development ("FLHD") is Human Services, its aviation "FW/RW Line Instructor" Trades; a
  "learning community" is Education. `build_he_history()` and the data-quality check pass `Institution`. Moves:
  Utah 12 postings (40 rows).
* Montana and Wyoming: Uncategorized 4.2% -> 2.8% (MT, 8 of 288) and 3.7% -> 2.0% (WY, 10 of 490). An uncoded
  department in Location is read when it has no comma and names a unit (`HE_NAMED_DEPARTMENT`: "Metallurgical &
  Materials Engineering", "Educational Theory & Practices"); a place never is ("Cheyenne, WY" would hit Language).
  Title rules: a bare "Teacher"/"Lead Teacher"/"Substitute Teacher" (LCCC's Children's Discovery Center), "ACES"
  (LCCC adult basic education), "HSE", "Career & Readiness" are Education; "Essential Systems" Trades; "Outdoor
  Adventure" Physical Education. Moves: MT 4 postings (8 rows), WY 8 postings (92 rows). What stays Uncategorized
  is general pools ("Adjunct Faculty Pool", "All Departments"), non-credit/community-interest classes and postings
  that name no field.

# edjobs 0.185.1

* Weekly run: `district_towns.csv` is committed (`refresh_district_towns()` rewrites it every run; when CCD gained
  BIE rows the file changed, stayed unstaged, and `git pull --rebase` refused: Montana's 2026-12-10 run pushed
  nothing). The rebase now uses `--autostash`, and a tracked file the run changed but doesn't commit is named in a
  warning, so one unlisted file can't cost a run's data again. Utah starts committing its `district_towns.csv`.

# edjobs 0.185.0

* Faculty categories for Utah's titles: 23.1% of Utah's faculty postings were Uncategorized (MT 4.2%, WY 3.7%), now
  4.3%. `classify_he_faculty_category()` gains medical specialties, nursing degrees (BSN, MSN, PN), dentistry,
  veterinary surgery (Science), automation/mechatronics/nail technology (Trades), fashion/illustration/performing arts,
  afterschool and student-teaching titles, Portuguese, crime scene investigation and city planning. New optional
  `department` argument: where the title names no discipline ("Assistant Professor"), a coded department in the
  posting's Location ("00196 - Health & Kinesiology", the University of Utah's and Weber State's boards) decides.
  `build_he_history()` and the weekly data-quality check pass `Location`. Fixes: "environmental health" no longer
  matches Human Services' "mental health". Listing Duration rows (`listing_duration_rows()`) still classify by title
  only: posting spells carry no Location.
* Moves: Montana 1 posting ("Nurse Education Instructor", Education -> CTE - Health Sciences, 13 rows); Wyoming none;
  Utah 114 postings (482 rows), each state's reclassify step on its next pin.

# edjobs 0.184.3

* Credits Mark Perkins, whose Wyoming Education Jobs Dashboard the package grew out of: a README "Credits" section,
  `DESCRIPTION` (contributor and copyright holder) and his copyright line in `LICENSE`, as the Wyoming repository
  already has. No code changes.

# edjobs 0.184.2

* Maintainer email is now the personal address (`DESCRIPTION`; also the old Connect spike's manifest). No code
  changes.

# edjobs 0.184.1

* Documentation only: the README, DESCRIPTION, package help page and `vignette("edjobs")` now name Montana, Wyoming
  and Utah, link each live dashboard, and state the direction (more Mountain West states, then national coverage).
  The README's file table lists every file in `R/` (51 were missing), and its workflow notes cover the `data` and
  `deploy` branches, `live-check.yml`, `upkeep.yml` and `claude-autofix.yml`. The vignette's "Adding a state" now
  describes how Utah was added. No code changes.

# edjobs 0.184.0

* CCD's district and school directories (`find_latest_ccd_directory_year()`, `fetch_ccd_school_directory()`) also give
  the Bureau of Indian Education schools located in the state. CCD files them under their own code (FIPS 59), so a
  state's request left them out; a BIE school in a registry (St. Stephens Indian School, WY, from 0.183.0) now gets
  its CCD towns, enrollment, teacher FTE and lunch share like a district. Live 2026-12-10 (CCD 2024): WY 1 (St.
  Stephens), UT 2 (Aneth, Naa Tsis'aan), MT 2 (Northern Cheyenne, Two Eagle River). `district_towns.csv` gains the
  state's BIE rows; teacher FTE and lunch share are taken only for the ids a state asks for, so a BIE school not in
  its registry changes nothing there. A failed BIE request leaves the state's rows, with a message.

# edjobs 0.183.0

Bureau of Indian Education schools (Mike, 2026-12-10, option A of the workspace's
`claude-notes/2026-12-10_tribal-bie-schools/DECISION_tribal-bie-schools.md`).

* `fetch_bie_vacancies()`, `parse_bie_vacancies()`: BIE's national current-vacancies page (`bie.edu/current-vacancies`),
  both its USAJOBS listings (`usajobs:<job number>`; a vacancy listed twice, once per way to apply, is kept once) and
  the schools' own announcements (`bie:<announcement number>`), with open and closing dates and posted pay (unit read
  from the amount: under $200 an hour, $10,000 or more a year). A school's registry row keeps its town's jobs: the
  town, a regular expression, in `Platform_Key`.
* Default scraper spec `BIE`; source label "Bureau of Indian Education (BIE job board)"; `bie:` and `usajobs:` IDs
  are platform job numbers (`K12_NUMBERED_LINK_ID_RX`).

# edjobs 0.182.1

* `parse_ipeds_he_pell_share()` leaves a Pell recipient share over 1 blank and names the college. FSA counts a school's
  recipients under its main campus's OPEID, so a main campus can carry its branches' recipients over its own
  enrollment: Eagle Gate College-Murray (OPEID 021785-00, with Layton's -01) came to 1.44 in Utah's 2026-12-09
  rehearsal, failing its data-quality sweep.

# edjobs 0.182.0

Readers for the private colleges (Mike, 2026-12-09: every degree-granting college with a campus in the state, nonprofit
or for-profit, except online-only schools; measured in the workspace's
`claude-notes/2026-12-09_private-colleges/DECISION_private-colleges.md`).

* `fetch_workday_postings()`, `parse_workday_jobs()`, `parse_workday_job()`: a Workday job site's list
  (`/wday/cxs/<tenant>/<site>/jobs`) and each job's record (posted and closing dates, posted pay from the
  description). Several sites of one employer in one `Feed_URL`, separated by spaces (BYU's staff and faculty sites).
  Workday refuses (HTTP 429) more than a few requests in a short time from one address, so every list is read first,
  then the records 3 s apart, and the first refusal stops the records for the run (the list's rows stay, dated from
  its "Posted 3 Days Ago").
* `fetch_paylocity_postings()`, `parse_paylocity_jobs()`: a Paylocity board's `window.pageData` (WyoTech, Joyce
  University).
* `fetch_smartrecruiters_postings()`, `parse_smartrecruiters_groups()`: a SmartRecruiters careers page's location
  groups and each group's remaining jobs (Unitek Learning: Eagle Gate and Provo College). The Posting API is not used:
  its robots.txt disallows every agent but LinkedInBot.
* `fetch_adp_workforcenow_postings()` and `fetch_jazzhr_postings()` move from Montana's `direct_api_scrapers.R`,
  unchanged except that JazzHR's Highlands College split is now an argument (`department_institutions`), passed by
  Montana's registry spec.
* Default scraper specs for `Workday`, `Paylocity`, `SmartRecruiters`, `AdpWorkforceNow` and `JazzHR`.
* A registry row's `Location_Pattern`, on a platform other than SharesBoard, keeps only the postings whose Location
  matches (`keep_location_postings()`, applied in `run_scraper_call()`, so the weekly run, live check and repro script
  agree): a board listing several states' jobs is read for the state's own. Montana's patterns are all on SharesBoard
  rows and Wyoming's are blank, so neither changes.

# edjobs 0.181.0

The apps' remaining shared data loading (2026-12-09; step 5 of the workspace's
`claude-notes/2026-12-09_common-code-scan/README.md`).

* `k12_postings_table()`: the Jobs tab's K-12 rows from `combinedclean.csv`, which each app.R built the same way
  (optional columns, schema check, Posted Pay and BLS columns, the Home tables' job-type flag, the presence check's key
  and run date, posted / first-seen dates, link HTML, display names). Options for what differed: `link_key = "posting_id"`
  (Utah keys "Last seen" by its stable Posting_ID), `keep_source` with `feed_name` (MT keeps each posting's board and
  identity method, one row per posting, "also on OPI"), and `old_feed` / `old_feed_label` (MT's "may be filled" on old
  OPI postings). Each state's apps give identical objects through the K-12 data with it (MT 47, WY 39, Utah 37
  objects, on their committed data).
* `k12_history_tables()` also returns `k12sum`, the K-12 trend lines from `allsum.csv` (short labels, "Other" left
  out, the week's last run, zero-filled), merged under `relabel` as the other tables are. The short-label map is one
  constant (`K12_SHORT_CATEGORY_LABELS`).

# edjobs 0.180.0

The states' CI setup moves into the package (2026-12-09; step 4 of the workspace's
`claude-notes/2026-12-09_common-code-scan/README.md`).

* `.github/actions/setup-r-env`: R, system libraries, the state pipeline's packages, edjobs at the state's
  `EDJOBS_VERSION`, and Chrome; was a copy in each state (WY's and Utah's lists lacked `tibble`, MT's had it). The apt
  mirror fallback is a step inside it. A state's `copilot-setup-steps.yml` checks edjobs out at its pin and uses it
  from there; so do the workflows below (a reusable workflow's `./` paths are the caller's checkout).
* `.github/workflows/pr-tests.yml` (reusable): the state's full suite on every PR, plus the live re-run of an auto-fix
  PR's scraper when the state has `.github/scripts/live_check_autofix.R`. The states' `pr-tests.yml` become callers.
* `.github/workflows/claude-autofix.yml` (reusable): MT's and WY's identical 172-line workflow; the state's file keeps
  the `workflow_dispatch` trigger and passes the issue number, its `allowed_paths` and `secrets: inherit`.
* `stale_edjobs_refs()`: every `bostickmike/edjobs/...@ref` in a state's `.github/` must be its pinned tag. MT and WY
  had presence, live-check and upkeep at November tags (identical files to main, so nothing was lost) and Utah
  presence at 0.172.0; the states' workflow-ref test now covers every reference.

# edjobs 0.179.0

The states' maintenance scripts move into the package (2026-12-09; scan of the code still shared between the state
repos: workspace `claude-notes/2026-12-09_common-code-scan/README.md`). Each state keeps a short script of the same
name that calls the function, so the commands in the docs are unchanged.

* `probe_district()` (`probe_page()` reads a fetched page): the states' identical `scripts/probe_district.R`. Same
  report as the script on all 86 saved HTML fixtures; the scaffold commands are printed only where the state repo has
  those scripts.
* `classifier_archive_diff()` and `classifier_moves()`: the states' identical `scripts/classifier_archive_diff.R`.
  Same output as the script over the MT, WY and Utah archives (v0.120.0 -> working tree). New `new_ref` compares
  two tags.
* `reclassify_committed_data()`: Utah's design for every state. The previous pin (temporary library) must reproduce
  the committed history files, then the new pin rebuilds them; both run the state's own
  `scripts/rebuild_history_from_archive.R --rds` in a child process, so a state keeps its own archive readers (MT's
  OPI rule, WY's stale flags). The archived-title review runs when an edjobs checkout is at `../edjobs`;
  `after_apply` runs a state's spell refreshers. The guard's child gets this version's rebuild-entry functions
  (`REBUILD_ENTRY_FUNCTIONS`), so it runs under a pin older than 0.179.0. MT and WY change from comparing the
  pinned tag with an edjobs working tree to comparing the previous pin with the new one, as Utah already did.
* `rebuild_history_main()`, `committed_history_files()`, `in_committed_order()`: the rebuild entry and writer the
  three states' scripts shared.
* `k12_job_duration_spells()`, `he_job_duration_spells()` and `write_job_duration_spells()`: the states'
  `scripts/generate_job_duration_spells.R` and `scripts/generate_he_job_duration_spells.R` (the Vacancy Spells files;
  same in both states but the app folder and the file giving each district's LEAID). Byte-identical to the scripts'
  output on MT's and WY's committed data (MT 830 + 268 spells, WY 1,917 + 742).
* `repro_scraper()`: MT's and WY's `scripts/repro_scraper.R`, which had drifted apart, merged: any source the drift
  check names (WY's), the `fetch_*` line and registry-free URL lookup, fixture tests by the scraper's function names
  (MT's) or its stem (WY's). Same tests and live results as each state's script (MT Box Elder, WY Casper College and
  Niobrara 1); only label lines differ.
* `script_arg()`, `script_args()`, `script_flag()`: `--flag value` arguments for the states' command-line scripts.
* `css_board_rules()` and `text_board_rules()` read the state's `css_board_rules.csv` / `text_board_rules.csv` by
  default (found from the repo root or below), so a state's spec is `css_board_spec(css_board_rules, ...)` and MT's
  and Utah's one-line reader wrappers go.

# edjobs 0.178.0

* `weekly-run.yml`'s guard skips a scheduled run that GitHub started on a later day (in the state's `timezone`) than
  its cron was due (Mike, 2026-12-09: an update belongs to its scheduled weekday). GitHub starts scheduled runs up to
  ~26 h late: Utah's Wednesday 2026-12-02 run started Thursday 02:03 MST and wrote a Thursday update. It reads the cron
  that fired (`github.event.schedule`), finds when that cron was last due, and compares the two days; a cron it can't
  read lets the run go ahead. States add backup crons later on their run days, so a late first one is covered; the
  existing guard skips those once the day's update is on main. Tested on the workflow's own code
  (`test-weekly-run-guard.R`, cases from the 12-02..12-08 runs). New GitHub-only step in `rehearsal_github_only_steps()`.

# edjobs 0.177.0

* `is_placeholder_posting()` drops a board entry titled just "test" (any case): a draft left live on Montana's Box
  Elder AppliTrack board (`boxelder`, 2026-12-08). Titles that only contain the word ("Test Preparation Teacher")
  stay. No MT, WY or Utah CSV had such a title on 2026-12-08.

# edjobs 0.176.0

* Extra boards (Mike, 2026-12-08, option A of the workspace's `claude-notes/2026-12-08_second-boards/
  DECISION_second-boards.md`): a district that posts on a second board, such as Utah's Wasatch School District
  (classified jobs on ERPLinq, teaching jobs on Teachers-Teachers), gets a row in the state's optional
  `k12_extra_boards.csv` (`Board`, `District`, `Platform`, `Platform_Key`, `Job_Link`; list rules optional).
  `read_k12_extra_boards()` returns each as its district's registry row on that board, plus `Board`, with the board's
  name as `Posting_Source`. `scrape_k12()` reads them (argument `extra_boards`, by default the state's file; none
  without it) after the registry's rows, each logged under its `Board` name and its postings filed under its
  district; `scrape_registry_platforms()` does the same when given `extra_boards`. `k12_extra_boards_source()` makes
  them a scraper source, so the live check, the auto-fix, the daily presence check and `resolve_scraper_call()` find
  each board by name; the presence check files a board's sightings under its district. The drift check's default
  source names (`k12_source_names_with_extra_boards()`) give an extra board's archived rows the board's name, as the
  scrape log does. The registry keeps one row per district. A state without the file is unchanged.
* Tests: the toy-state helpers moved to `tests/testthat/helper-toy-state.R`.

# edjobs 0.175.0

* CSS boards read more than one page per source: the rules' new optional `More_Pages` column lists other pages
  (`url | place` entries separated by `;`), read with the same selectors after the registry's page, each page's
  postings given that page's place (blank: the registry's). For Utah's Freedom Preparatory Academy, which lists its
  openings on a Provo page and a St. George page (2026-12-08). A page that fails fails the source, as a one-page board
  does. The registry keeps one page per district; the daily presence check runs the same reader, so it reads every
  page. States whose rules files lack the column are unchanged.

# edjobs 0.174.0

* An app reads its data from the set the weekly run publishes on the state repo's `data` branch (Mike, 2026-12-06,
  decision 1: separate the app from the data). `weekly-run.yml` takes a `data_branch` input: after the data push it
  commits every tracked .csv and .xlsx at the top of the app folder, with `published_manifest.csv` (sizes, MD5s, run
  date; `write_published_manifest()`), to that branch, before the deploy move. `published_app_dir()`, called once at
  the top of `app.R`, downloads the set into a temporary folder and returns it, or returns the app's own folder when
  the set can't be used (a failed or garbled download, a set lacking a bundled data file, or one older than the
  bundled copy): all or nothing, never a mix of two runs. `published_data_note()` is the footer line then ("Showing
  data from <date>; the latest update couldn't be loaded."). `dashboard_server_shared()`'s download buttons read
  `data$DATA_DIR`. Under testthat, or with `EDJOBS_APP_DATA=bundled`, the bundled copy is read without the network,
  so the state tests and the data-quality sweep (which sets it) check the working tree's files.

# edjobs 0.173.0

* `weekly-run.yml` takes a `deploy_branch` input. When a state sets it, the run's last step moves that branch up to
  main's tip (fast-forward only), after the data push. Connect Cloud then deploys the app from that branch instead of
  main (Mike, 2026-12-06), so the app redeploys once a run, plus whenever main is pushed to it by hand, instead of on
  every push to main (~44 a week on MT, 2026-10-11 to 12-06). A state without the input is unchanged.

# edjobs 0.172.0

* The silent-source check (`check_silent_sources_step()`) reads `coverage_calendar.csv`: a source with no rows of its
  own in the last weekly runs whose own board read postings (`ok`, rows > 0) in each of them is listed apart, in one
  line, not as needing a look (`silent_sources_read_rows()`; Mike chose option A, 2026-12-05). Wyoming's Sheridan
  County SD 3 read 2 postings every run since 11-13, all also on WSBA, whose copy is kept, so it was flagged as silent
  (drift #4). A source on a shared board (Missoula College on UM's boards) doesn't count: its board's rows say nothing
  about its own. The section with only such sources is a summary section, left out of the drift issue's at-a-glance
  block. Replayed on 12-05: WY lists nothing as needing a look; MT unchanged.

# edjobs 0.171.0

* The daily presence check keys a posting as `k12_posting_identity()` does: the link's job number, else the fetcher's
  own `Posting_ID`, else the posting's own page, and not a key two titles share on the board (the rule is now
  `drop_board_page_ids()`, used by both). Before, only the link's job number counted, so only AppliTrack, SchoolSpring,
  TedK12, Tyler Portico and Red Rover boards could be tracked; their keys are unchanged. For Utah (Mike 2026-12-05,
  option A's second step) this adds Canyons, dsdjobs, ERPLinq, Nimble, Teachers-Teachers, Paycom, BambooHR and Edlio:
  their links held in 888 of 889 consecutive sightings over the 12-01 to 12-05 updates.
  `posting_presence_key()` gives an app's `.Link_Key` from `Posting_ID`.

# edjobs 0.170.1

* `rehearse()` no longer copies a working-tree `scrape_log.csv` (gitignored, so GitHub's checkout starts every run
  without one). The rehearsal's scrape log now holds only its own run's rows, as on GitHub.

# edjobs 0.170.0

* "Board unchanged since" (Mike 2026-12-05, option B of the workspace's
  `claude-notes/2026-12-05_stale-boards-triage.md`). The K-12 run step (`build_k12()`, every state) now sets
  `Board_Unchanged_Since` in `combinedclean.csv` on postings that give no posted date and come from a board whose
  whole posting set hasn't changed in `BOARD_UNCHANGED_MIN_WEEKS` (8) weeks and still hasn't
  (`add_board_unchanged_since()`, from `board_unchanged_since()` over `frozen_board_runs()`; archives without
  `Posting_Source` are skipped, and "at least" marks a stretch that starts at the first archive read). Nothing stops
  counting. Apps add it after the date in "Posted / listed" with `note_board_unchanged()` and explain it with
  `board_unchanged_note()`. On MT's 12-03 postings: 125 of 1,253 rows on 33 boards (Scobey's 13 since 08-25); WY and
  Utah none yet (too few archives with `Posting_Source`).

# edjobs 0.169.1

* `corroborate_drift_step()` no longer stops when a flagged source's page has no body text. Chromote's
  `document.body.innerText` came back undefined (NULL in R) for one page in MT's 2026-12-03 run, and
  `score_page_text_for_job_signal()` failed on `is.na(NULL) || ...` ("missing value where TRUE/FALSE needed"), so the
  sources after it went unchecked. The renderer now returns NA for anything but one string, and the scorer calls
  NULL, NA, empty or multi-string input "inconclusive".

# edjobs 0.169.0

* `rehearse(repo_dir)`: a local rehearsal of a state's weekly data refresh, for any state (Mike 12-04: "make it
  generic in edjobs and rehearse Utah"). It runs `rehearsal_steps()`, the data steps of `weekly-run.yml` with the
  workflow's own skips (a state without the duration-spells scripts, as Utah, skips that step instead of failing), and
  reads the state's `app_dir`, `rmd`, `timezone` and `state_checks` from its `weekly-scrape.yml`
  (`read_weekly_inputs()`, needs yaml). The scratch copy keeps `.git`, so the posting-spells step fetches the presence
  branch and the salary check compares with HEAD, as on GitHub. Checks that the installed edjobs is the repo's pin
  installed with pak, clears last rehearsal's files in /tmp, runs the first test suite alongside the render, runs
  every step after a failure, and writes the log, `steps.csv` and the drift report next to the scratch copy.
  `test-rehearsal.R` fails when a named step of `weekly-run.yml` is neither rehearsed nor in
  `rehearsal_github_only_steps()`, or when the two disagree on order or on which steps block. Replaces the workspace's
  `claude-notes/dryrun.sh`.

# edjobs 0.168.0

* "Last seen on its board" in the K-12 Jobs table (Mike 12-04: show the date, don't hide postings between runs).
  `dashboard_server_shared(presence_repo = "owner/repo")` reads the state's daily presence sightings from its
  `presence` branch when the table is drawn (`read_published_presence_sightings()`, kept 3 hours for every visitor, 5 s
  timeout) and shows `posting_last_seen()`: the later of the run date and the daily check's last sighting. Needs
  `.Link_Key` (`k12_link_posting_id()` of the link) and `.Run_Date` (`Archive_Date`) on the K-12 postings, both now in
  `HIDDEN_COLS`. If GitHub can't be reached, the run date. `jobs_tab_panel(last_seen = TRUE)` adds a line on how
  fresh the date is (`LAST_SEEN_NOTE`). First step of reading data at load instead of bundling it (Mike 12-04:
  separate the app from the data); `read_published_csv()` is the general reader. Measured before building
  (workspace `claude-notes/2026-12-04_presence-last-seen/`): 1.1% (MT) and 2.4% (WY) of tracked postings shown open
  the day before a run had left their boards. Live read of WY's branch: 0.48 s, then 0.004 s from the cache.

# edjobs 0.167.0

* `classify_k12_position()`: deterministic rules for Utah's Other titles (Mike 12-04: rules, no LLM second opinion).
  New Paraprofessional words (Educational Assistant, Assessment Assistant, District Tester, ML Assistant, TA,
  Planning/PLC Assistant, Transition Assistant, Intervener, Classroom Facilitator), Support Services (Campus
  Safety/Supervision/Supervisor, In-School Suspension, Mental Health School Navigator, Computer Specialist,
  Application Specialist (SIS)), Staff (Office Staff Assistant, Office Specialist), Custodial/Maintenance
  (Facilities Manager, Building Controls), Activities (Stage Crew), Child Care ("Afterschool"), and Teacher for
  grade-only titles ("05 Grade"), level-named candidate pools and Clinical Faculty Associates.
  `is_placeholder_posting()` also drops a bare "General Application". Replayed over every archived MT, WY and Utah
  title (workspace `claude-notes/2026-12-04_utah-other-titles/`): 37 K-12 titles move, all intended (2 Administration
  -> Support Services, 33 out of Other, 2 TA titles to Paraprofessional); Utah's 12-03 archive goes from 41 Other
  rows of 1,329 to 10 of 1,328 (MT 31 -> 30, WY 4 -> 4). The 37 titles are now golden-set rows.

# edjobs 0.166.0

* `feed_shared_page_pairs()`: pairs a statewide feed's row with one posting on a district page that several postings
  share, for use after the exact, near and same-link matches (Mike 12-04). The feed row pairs when exactly one of
  the page's postings in its district passes `feed_near_duplicate_pairs()`'s word tests (dates not used) after grade
  words (`FEED_GRADE_WORD_PATTERN`: "K-12", "PreK", "4th", "Grade") are set aside from a title whose partner has none,
  one-to-one. Measured on the WY archives from 2026-11-13 (workspace `claude-notes/2026-12-04_niobrara-shared-page/`):
  it pairs Niobrara #1's "K-12 Band Teacher" (WSBA) with "Music/Band Teacher" (district site, no date) in all 6
  runs and nothing else; Uinta #4's page pairs nothing.

# edjobs 0.165.0

* `feed_same_link_pairs()`: pairs a statewide feed's row with a district posting that has the identical link when
  posted dates are missing, for use after the exact and near matches (Mike 12-04). A pair needs the same district, a
  link on no other board row and no other feed row in that district (a shared job-list page names no one posting),
  and titles that pass `feed_near_duplicate_pairs()`'s word tests. Measured on the WY archives from 2026-11-13, the
  first whose feed rows carry their own links (workspace `claude-notes/2026-12-04_weston-same-link/`): it pairs Weston
  #1's "Head Middle School Girls Soccer Coach" (WSBA) with "MS Head Girls Soccer Coach" (district site, no date) in
  all 5 runs and nothing else; Niobrara #1's and Uinta #4's shared pages pair nothing. The near rule's word tests are
  now one internal helper both functions use; `feed_near_duplicate_pairs()` is unchanged.

# edjobs 0.164.1

* `feed_near_duplicate_pairs()` reads only ISO posted dates; any other text is NA (no pair) instead of an error. A
  live WY check on 12-04, run on the scraped frames before `standardize_date()`, stopped on "05/07/2026"-style
  dates. `build_k12()` standardizes dates before the feed step, so the weekly update would not have hit this.

# edjobs 0.164.0

* `feed_near_duplicate_pairs()`: pairs a statewide feed's rows with district postings that are the same job worded
  differently, for use after the exact match (Mike 12-04). A pair needs the same district, posted dates within
  `max_days` (3), one title's words the other's in another order or a subset of them (stop words dropped; the
  shorter title has 2+ words), no role word among the extra words (`FEED_NEAR_ROLE_WORDS`: "Speech-Language
  Pathologist" vs "...Assistant" stays two jobs), the same last role word in both ("Teacher Assistant" vs
  "Assistant Teacher" stays two jobs), and a one-to-one pair. `title_key` takes the state's title
  normalizer. Replayed on all 128 WY archives (workspace `claude-notes/2026-12-04_wy-near-duplicates/`): on 12-02 it
  pairs Park #16's counselor and Big Horn #3's industrial arts teacher, each counted twice before, and nothing else;
  a subset rule without the date and one-to-one conditions paired different jobs (Laramie #1's 4th grade DLI vs 4th
  grade teacher, Sweetwater #1's resource teachers).

# edjobs 0.163.1

* CyberSchool text boards: when a page has no list items, the reader reads CyberSchool's newer text module
  (`.text-module__content`). Lavina (MT) moved to the newer page builder between the 12-01 and 12-03 updates and
  came back empty on 12-03 (its two coaching vacancies were still posted). Same titles as before, so the postings
  keep their IDs; the 12-03 spells were censored ("source empty"), not ended. New real fixture
  `cyberschool_lavina_text_2026-12-03.html`.

# edjobs 0.163.0

* Listing Duration tabs on the posting spells, behind a switch that stays off (Mike 12-03: build now, turn on only
  when the agreed checks pass, ~12-15). `k12_spells_panel()` / `he_spells_panel()` take `durations_live`
  (default FALSE: the tab is unchanged) and `dashboard_server_shared()` takes the same flag. When TRUE, the tab
  reads `listing_durations_k12.csv` / `listing_durations_he.csv` from the app folder (`listing_duration_rows()`,
  one row per posting from `build_posting_spells()`; loaded by `read_dashboard_tables()`, NULL when missing) and
  `listing_durations_server()` shows the Kaplan-Meier median days listed with its 95% interval
  (`listing_duration_medians()`, `summarize_posting_durations()` over the filtered rows: the same numbers as
  `posting_durations_*.csv`; checked equal on both states' 12-03 data), medians by position, the share still listed
  by days since posted (`listing_duration_curve()`), and the postings table, which hides standing ads and pools
  unless asked (Mike 11-14). The old KPI boxes mixed still-listed postings in as if they had ended. The reusable
  weekly workflow commits the two new app files.

# edjobs 0.162.0

* Posting spells read the daily presence check (phase 1 of the presence plan). `build_posting_spells()` takes
  `presence` (`list(checks, sightings)`, from the new `read_presence_branch()`, which reads both files off the
  `presence` branch with `git show`; NULL keeps today's behavior). For a posting on a daily-checked board, the
  ending is the midpoint from its last daily sighting to its board's next answered check (or the stated closing
  date in that window); a posting the daily check saw the morning of the run that found it gone ended that day. A
  return within `PRESENCE_RETURN_DAYS` (3) missing days is the same stretch. An ending a source error had censored
  counts when the daily check dates it; a posting the next run missed but its board still lists is
  "censored: still on its board (daily check)". New columns in `POSTING_SPELL_COLUMNS`: `End_Precision` ("day",
  "run", or NA when censored) and `Last_Seen_Day`. Measured on Montana's data from 11-14 to 12-03 before building
  (workspace `claude-notes/2026-12-03_presence-phase1/`): 63 endings dated to the day, the ending window 3.3 days
  -> 1.1 on average, no median moved more than a day, no weekly ending contradicted.

# edjobs 0.161.0

* A district whose students per teacher isn't comparable with the others' (Wyoming: Weston County SD 7, 859
  students over 24 teacher FTE in CCD 2024, 35.8 against a state median of 11.5; its enrollment counts a statewide
  online K-8 program enrolled through Upton Elementary and Upton Middle, whose teachers aren't in that FTE).
  `k12_map_rows()` takes `ratio_notes` (district name = the reason): those districts' `Students_Per_Teacher` is `NA`
  and the reason goes in the new shared column `Students_Per_Teacher_Note`. The map popup says the figure is not
  shown and why (enrollment still shown), the compare card reads "N/A: <reason>", and the Districts footnote names
  them. A name not on the map is an error. Measured in the workspace's
  `claude-notes/2026-12-03_weston7-students-per-teacher.md`.

# edjobs 0.160.0

* Job boards that block an update's request (2026-12-03: Montana's twelve Finalsite district sites and Whitewater
  answered every automated request with HTTP 403 and a Cloudflare challenge). `blocked_board_sources()` reads the
  update's `scrape_log.csv` for sources whose latest attempt that day failed with HTTP 403;
  `refresh_data_coverage()` (new argument `blocked`, by default those sources) gives each such district or college
  the tier `BLOCKED_COVERAGE` ("Board blocked automated requests in the latest update") in place of its usual one,
  so the map popup and the Districts table badge it; `blocked_boards_note()` writes the sentence naming them, with
  the state's own words for what is counted instead. The boards stay in the registry and are tried every update:
  the tier goes away on its own when a board answers again. Blocks are not worked around.

# edjobs 0.159.0

* The page frame and map rows every state's `app.R` still wrote out in full (app data-loading move, slice 4;
  measured in the workspace's `claude-notes/2026-12-03_slice4-what-is-still-state-specific.md`):
  `dashboard_page()` (the navbar page: id `sidebar_tabs`, "<State> Education Jobs", the theme, the dark navbar and
  `dashboard_head()`, the CSS and script header), `sources_footer()` (the job-postings line, the federal sources with
  their retrieval dates, the state's own paragraphs, the Census and BLS disclaimers and "Built with edjobs"; the
  Census Geocoder is named when the state has its retrieval date), `county_choices()` (`?dashboard_page`), and
  `k12_map_rows()` / `he_map_rows()` (`?dashboard_map_rows`: the joins and shared columns; `columns` keeps the
  state's own pay and finance columns, `vacancy_rate_shared`, `data_coverage` and `share_rate_by_salary_note` carry
  Montana's and Wyoming's settings). A map frame no longer carries the other segment's state columns as NA; the
  `bind_rows()` in `map_scales()` fills them. Replay on the three states' committed data (2026-12-03), each app.R
  before and after in its own process: every server-data object identical (`combined_map_data` with its columns in
  the old order; nothing reads them by position); Montana's and Wyoming's page identical, CSS head included; Utah's
  identical once whitespace and CSS comments are set aside, except its USBE source line, which now follows the
  federal sources as in the other states.

# edjobs 0.158.0

* The app code Wyoming's and Utah's `app.R` had alike and Montana's had in an older form (`?dashboard_state_frames`;
  app data-loading move, slice 3): `relative_posted_label()`, `first_seen_date()`, `format_he_estimate()` (a salary
  book's median when the source ends in "salary book", else the college's IPEDS average), `he_jobs_table()` (the
  college Jobs table from `hedata.xlsx`, read with every row guessing column types), `k12_history_tables()` (the K-12
  weekly totals, duration spells, current category sums, history and teacher counts; `relabel` merges employers, as
  Montana's tribal schools) and `he_campus_map_rows()` (`data_coverage`, `vacancy_rate_shared`). The college Jobs
  table's estimate column is "Typical pay (est.)" in every state (Mike, 2026-12-03; Montana's was "Typical pay (IPEDS
  est.)"). Teacher counts are postings with a distinct `Posting_ID` (Montana's rule; Wyoming's and Utah's counted
  rows, the same numbers on all three states' data). Replay on the three states' committed data, each app.R before
  and after in its own process: Wyoming and Utah identical (every app object, the 32 server-data objects, the UI with
  ids masked); Montana differs only by the renamed column (in the data and the Jobs-tab note) and
  `k12_teacher_current_counts` being a data frame instead of a tibble (same values).

# edjobs 0.157.0

* The frames every state's `app.R` derived from its own tables with the same code (`?dashboard_derived_frames`):
  `place_he_campuses()` (`.Map_Name`, `he_campus_points`, `he_unplaced_n`), `he_salary_lookup_table()`,
  `trend_aggregates()` (`last_refreshed_date`, `k12sum_agg`, `hesum_he_agg`), `k12_map_counts()` and
  `he_map_counts()` (current counts, sample titles and new-this-week per map dot), `he_county_context_table()`,
  `add_he_campus_dots()`, `map_scales()` (`combined_map_data`, `vacancy_rate_domain`, `vacancy_rate_palette`) and
  `dashboard_theme()`. Each is that code as it was in Montana's, Wyoming's and Utah's `app.R` (identical in all
  three). Replay on the three states' committed data (2026-12-03), each app.R before and after in its own process:
  every app object and the 32 objects passed to `dashboard_server_shared()` are identical; the UI is identical
  once Shiny's random element ids are masked.
* `WINDOW_WEEKS`, `VACANCY_RATE_MIN_FTE` and `IPEDS_SALARY_SOURCE_URL` join the exported `?dashboard_constants`
  (same values as the apps' copies), so `check_data_quality()` fails when an `app.R` still defines one.

# edjobs 0.156.0

* `read_dashboard_tables()`: reads the 14 app tables whose loading code was the same in every state's `app.R`
  (`first_seen_table`, `qcew_school_pay`, the HE institution and job-type weekly totals, `data_dictionary`,
  `he_job_duration_spells`, `henowsum_he`, `he_history`, `k12_recent`/`he_recent`, `he_new_this_week`,
  `he_faculty_current_counts`, `source_dates`). Replay on Montana's, Wyoming's and Utah's committed data
  (2026-12-03), each app.R before and after the change in its own process: the 32 objects passed to
  `dashboard_server_shared()` and every other app object are identical (the UI and `app_theme` differ only as two
  runs of the same app do).
* `R/app_constants.R` notes how the category palettes are built (from Wyoming's app.R).

# edjobs 0.155.0

* The dashboard constants every state's `app.R` had the same copy of are exported (`?dashboard_constants`): the
  category collapse maps (`k12_collapse_map`, `he_collapse_map`), the trend palettes (`BASE8`, `EXT_HUES`,
  `K12_/HE_CATEGORY_COLORS_AGG/DETAIL`), `HIDDEN_COLS` and `NOT_MARKED_SHOWING`/`_HE`. Each is `identical()` to the
  copies in Montana's, Wyoming's and Utah's `app.R` (2026-12-03); delete those copies when pinning this version.
* `check_data_quality()`: the app-category check finds the palettes through the attached package, and a new row
  fails when `app.R` still defines one of these constants (a copy would mask the package's).
* `is_placeholder_posting()` docs: "[Internal]" was rendered as a broken link.

# edjobs 0.154.0

* `parse_peopleadmin_posting_pay()`: University of Utah's "Pay Rate Range" is a pay field
  (`PEOPLEADMIN_PAY_LABELS`), and a pay field's figure written without "$" ("241,000-259,000", "20/hr") is read.
  Before, UU pages fell back to all their text, and 34 of 313 postings with pay showed "$25,000 a year" from the
  benefits text's life-insurance line. Replay on the 756 live UU pages (2026-12-02): pay 313 -> 426 postings, all
  with a unit (was 282); 54 amounts corrected to the field's; 3 lose pay (fields "Depends on Experience"/"DOQ": one
  was the $25,000 misread, two had an "Expected Pay Range" in the description).

# edjobs 0.153.0

* `extract_posted_pay()`: a pay field holding only a $7.25-$60 amount or range ("$18.91-$20.51", Canyons' payrate;
  "$18.69", ERPLinq's Salary) is hourly. Over the MT, WY and UT archives, 1,155 of 1,157 amounts in that range with a
  stated unit were hourly (the other two misreads), and all 21 bare ones. Replay on 2,029 distinct archived pay
  snippets: 54 change, all from no unit to hourly; no amount changes.

# edjobs 0.152.0

* `check_pay_coverage_step()` also flags colleges whose postings lost the Location they usually carry
  (`build_location_coverage_report_markdown()`: `flag_pay_coverage_drop()` on postings with a Location, same weekly
  history and thresholds). Replayed on the archives: 2 flags in 122 WY weeks, both real (Western Wyoming Community
  College, 2025-09-19 and 09-26), 0 in MT's 18 weeks.
* `fetch_neogov_postings()` no longer warns when no posting has a Location: Utah's otech, utahtech and uvu cards
  never carry one (their postings sit at the main campus); the check above replaces it.

# edjobs 0.151.0

* `classify_he_job_type()`: rules for Utah college titles (physicians and other clinicians, "UU Student" and other
  student jobs, tenure-track and endowed-chair faculty, department chairs, stage and costume crews, trainers,
  gardeners, representatives); Utah's committed `hedata.xlsx` Other 196 -> 17 of 1,465. A bare "Management" counts
  as Management only without Specialist/Analyst/Intern, and work-study child care stays a student job. MT+WY archive
  diff against 0.150.0: 10 HE titles move, no K-12 titles.
* `classify_k12_position()`: `\bMedia\b` in the Teacher rules (a "Cook - Harris/Young Intermediate" was a Teacher);
  custodial interns are Custodial/Maintenance.
* `extract_posted_pay()` reads "$17.55/h" as hourly; pay with no unit below $7 is implausible (a "+$2.50"
  differential is not base pay).
* `K12_PLATFORM_SOURCE_LABELS`: `GoogleDoc` and `GoogleSites`.
* `combine_he_frames()` accepts a frame without `Posted_Date`.
* A test now requires a NEWS.md heading for the DESCRIPTION version (0.148.0-0.150.0 shipped without one).

# edjobs 0.150.0

* Paycom (`fetch_paycom_postings()`), BambooHR (`fetch_bamboohr_postings()`) and Tyler Munis ESS
  (`fetch_tylermunis_postings()`, chromote All-rows view) K-12 readers, with fixtures.
* `perform_with_retry()` retries on failure and falls back to HTTP/1.1 on HTTP/2 framing errors or empty replies.

# edjobs 0.149.0

* TeachersTeachers `Platform_Key` may be `<widget_id>|<employer>` (aliases separated by `;`), so a shared
  multi-employer widget is filtered to one employer.

# edjobs 0.148.0

* `check_posting_pages()` stops trying a host after 3 consecutive fetch errors (its remaining pages are `unknown`).

# edjobs 0.147.0

* `parse_ccd_teacher_fte()` includes independent charter agencies (`agency_type == 7`, with `number_of_schools >= 1`)
  alongside regular school districts (`agency_type == 1`), so `fetch_ccd_teacher_fte()` populates `Teachers_Total_FTE`
  and `Enrollment` for states whose charter schools are independent LEAs in CCD. MT and WY remain unchanged.

# edjobs 0.146.0

* `check_data_quality()` and `data_quality_spec()`: shared Tier-2 data-quality invariant sweep covering the union
  of Montana's and Wyoming's `test-weekly-data-quality.R` checks (NaN/Inf, count signs, salary/staffing/census bands,
  salary-source consistency, proportion bounds, state bounding box, duplicate/ID integrity, registry membership,
  `Data_Coverage` and identity-method enums, K-12/HE classifier parity, `Other` ceiling, placeholder titles, spell and
  duration-dummy consistency, app category palette coverage, temporal sanity, posted pay and reference tables). Missing
  optional files (e.g. spell files or single-week histories on a first run) skip cleanly; replayed across committed MT
  (32/32 pass), WY (32/32 pass) and Utah (28 pass / 4 skip) datasets with zero failures.

# edjobs 0.145.0

* `fetch_text_board_postings()` accepts semicolon-separated URLs in `url` (like `GoogleDoc` multi-doc entries).
* `fetch_text_board_chrome_postings()` and `parse_text_board_lines()` (plus `text_board_spec(..., session = TRUE)`)
  read text-board pages that require headless Chrome rendering (`document.body.innerText`, e.g., Fastly-challenged
  Apptegy pages with custom text rules).
* `K12_PLATFORM_SOURCE_LABELS` gains `TextBoardChrome` and `CSSBoard` (`"District site (direct board)"`).

# edjobs 0.144.0

* `K12_PLATFORM_SOURCE_LABELS` gains `Joomla = "Joomla district site (direct board)"` and
  `TextBoard = "District site (direct board)"`. `scrape_k12()` labels rows by platform, so Utah's Wayne (Joomla) and
  Murray and Morgan (TextBoard) fell back to `"<platform> (direct board)"` with a warning (Utah's first run,
  2026-12-01: "No Posting_Source label for platform: Joomla"). Montana reads its TextBoard districts through
  `scrape_registry_platforms()`, which takes the registry's `Posting_Source` column: no change.

# edjobs 0.143.0

* `weekly-run.yml`'s commit step adds only the shared output files, state files and archives that exist, with a
  `::warning::` naming each missing one. Utah's first weekly run (2026-12-01) scraped and checked everything, then
  failed at `git add` ("pathspec 'Ut_Ed_Jobs/ipeds_staff_salaries.csv' did not match any files": 0.133.0 skips that
  file on a first run) and committed nothing. MT and WY write every file: no change.

# edjobs 0.142.0

* `classify_k12_position()`: Utah's aide wording is Paraprofessional ("Classroom Assistant", "Inst Asst", "Instruction
  Assistant", "Title One Assistant", "MTSS Assistant", "Multilingual (ML) Assistant", "Classroom/Literacy Staff
  Assistant", "Preschool Assistant", "Child Development Assistant", "Reading Assistant(s)", "Rotation Assistant"), and a
  "Playground (Staff) Assistant" is Support Services like a playground aide. On Utah's 2026-12-01 rehearsal (1,047
  openings after 0.141.0's drops), Other goes from 63 to 21: 36 Other and 2 Support Services rows become
  Paraprofessional, 6 Other become Support Services, and 8 rows counted as Teacher (Provo's "Inst Asst ... Special
  Ed", Canyons' "Title One Assistant - Interventionist") become Paraprofessional. `classifier_archive_diff.R` over MT's
  and WY's archives (8,073 K-12 and 3,853 college titles): no title changes bucket.

# edjobs 0.141.0

* `is_placeholder_posting()` drops volunteer sign-up forms ("Volunteer Application", "Volunteer Applications"),
  general application forms ("Generic Classified Application", "Certified Application"; Utah's Sevier SD) and postings
  marked "[Internal]" (current employees only; 2 of Weber SD's), as it drops other board entries that aren't job
  openings a candidate can apply to. Utah's Jordan School District lists a volunteer form per school: 68 of its
  153 board entries in the 2026-12-01 rehearsal ("2026-2027 Volunteer Application - Copper Hills High"), all
  classified Other. Paid roles with "volunteer" in the title ("Head Coach - Boys - Volunteer with Nominal Stipend",
  "Volunteer Coordinator") stay. MT and WY: 0 titles of any of these kinds in the current data and in every K-12 archive
  (22 MT, 127 WY files): no change.

# edjobs 0.140.0

* `corroborate_drift_step()`: a flagged college read from another's board (`SharesBoard` in the college registry)
  is judged "looks_genuinely_empty", with a note, when its board owner's latest `scrape_log.csv` entry this run is
  "ok": the board was read and the drop is the board's own. Before, the shared page was rendered and, since it lists
  the owner's postings too, the college looked broken: MT's Helena College (2 of UM's 35 postings) was filed for an
  auto-fix twice (MT #181, #185, both closed as real declines). When the owner's scrape failed, the college is
  rendered as before. WY has no `SharesBoard` rows: no change.

# edjobs 0.139.0

* `fetch_teachersteachers_postings()` / `parse_teachersteachers_jobs()`, registry platform `TeachersTeachers`
  (`Platform_Key` = the employer's widget id): a teachers-teachers.com employer page's jobs, from the widget's own
  `api.teachers-teachers.com/api/JobsWidget/GetJobs` call (www robots.txt allows everything; the api host has none).
  Title, town(s), posted date, position area, the job's page; no pay or closing date. First employer: Beaver County
  School District (Utah; widget 519, 17 jobs on 2026-12-01), which lists only on k12jobspot and here. Fixture: that
  response. MT and WY have no `TeachersTeachers` rows: no change.

# edjobs 0.138.0

* `fetch_ukgready_postings()` / `parse_ukgready_requisitions()`, college registry platform `UKGReady` (`Feed_URL` =
  the careers page, `https://<host>/ta/<company id>.careers?CareersSearch`): the page's own
  `rest/ui/recruitment/companies/|<id>/job-requisitions` call, paged to its total; robots.txt disallows only `/---`.
  Four Utah technical colleges on 2026-12-01: Bridgerland 16, Uintah Basin 14, Southwest 5, Tooele 2. Title, "City,
  ST", employee type, posted pay (`base_pay_from`/`base_pay_to`, `base_pay_frequency`); no dates anywhere in the
  portal's records (first update that found the job). Fixtures: Bridgerland and Southwest, descriptions and the
  portal's messages removed. MT and WY have no `UKGReady` rows: no change.

# edjobs 0.137.0

* `fetch_applicantpro_postings()` / `parse_applicantpro_jobs()`, college registry platform `ApplicantPro`
  (`Feed_URL` = the board's address): the board page's `domainId`, then `/core/jobs/<domainId>`, the call the page
  makes (robots.txt disallows only the internal-job paths). Title, "City, ST", posted date (`startDateRef`), closing
  date unless open until filled, posted pay from `minSalary`/`maxSalary` and `payTypeFrame`. First board: Dixie
  Technical College (Utah), 9 jobs on 2026-12-01, all with pay. Fixture: that response. MT and WY have no
  `ApplicantPro` rows: no change.

# edjobs 0.136.0

* `fetch_icims_postings()` / `parse_icims_search()`, college registry platform `iCIMS` (`Feed_URL` = the portal's
  address): iCIMS careers portals' own search pages, 20 cards a page, read to the last page one second apart;
  robots.txt allows them. First portal: Utah State University (`careers-usu.icims.com`, 10 pages on 2026-12-01, 187
  cards, 75 with posted pay). Each card's title, posted date, location ("US-UT-Price" written "Price, UT", several joined with "; "),
  campus name, position type and Advertised Salary (posted pay through `extract_posted_pay()`). Fixtures: pages 1 and
  10, 2026-12-01. MT and WY have no `iCIMS` rows: no change.

# edjobs 0.135.0

* `fetch_canyons_postings()`, registry platform `Canyons`: Canyons School District's two boards
  (jobs.canyonsdistrict.org; Utah, 33,196 students), read through the calls their own pages make; no robots.txt.
  Licensed jobs from the `/hr/` table's server-side source (22 on 2026-12-01: title, category, location, job type,
  posting and closing dates); classified jobs from `/human-resources/index.cfm/job/list` (104, paged to its count:
  title, pay rate, open and close times, location, category). 126 rows, all with a posted date, 104 with posted pay
  (the board names no unit except the two "per day" substitute rows). `parse_canyons_licensed()`,
  `parse_canyons_classified()`. Fixtures: both boards, 2026-12-01, classified rows cut to the fields read (no staff
  emails). MT and WY have no `Canyons` rows: no change.

# edjobs 0.134.0

* `fetch_erplinq_postings()`, registry platform `ERPLinq`: EMS LINQ applicant portals (six Utah districts: Carbon,
  Kane, Millard, North Sanpete, Provo, Wasatch; 33,615 students). Each portal's RSS feed (`search_rss.php`) lists every
  open job (checked against the search page: Carbon 4 of 4, Millard 6 of 6); each job's detail page adds the
  published date, closing date and Salary field, read one second apart (75 pages across the six on 2026-12-01: all
  75 with a published date, 37 with a closing date, 37 with pay). The Salary field is pay by definition, so a bare
  amount ("17.59/hr.", "23.78") is read as one; a unit is set only when the text names one. A bare "&" in a feed
  (Provo) is escaped before parsing. `parse_erplinq_rss()`, `parse_erplinq_detail()`, `add_erplinq_details()`.
  Fixtures: Carbon's feed and 4 detail pages, Provo's feed and 3 detail pages, 2026-12-01. MT and WY have no
  `ERPLinq` rows: no change.

# edjobs 0.133.0

* `refresh_ipeds_staff_pay()` skips, with a message, when the colleges' profile file (`salarymap.csv`) doesn't exist
  yet or has no `IPEDS_UNITID` column: a new state's first run. `refresh_he_context()` calls it before it writes that
  file, so Utah's first rehearsal (2026-12-01) stopped there ("cannot open file 'Ut_Ed_Jobs/salarymap.csv'"). The
  next run reads the file and fills `ipeds_staff_salaries.csv`. MT and WY have the file: no change.

# edjobs 0.132.0

* `fetch_nimble_postings()` / `parse_nimble_postings()`, registry platform `Nimble`: Nimble job boards
  (app.hirenimble.com/jobs/<slug>; Nebo School District, Utah, 44,446 students). The same two calls the public board
  page makes (`api/jobboards/<slug>/`, then `api/search/roles/` for that board and district: all roles at once, 46
  for Nebo on 2026-12-01); robots.txt allows them. Posted pay from `salary_min`/`salary_max`/`salary_type` (31 of 46
  roles; units from Nimble's own code: 1 hour, 2 week, 3 month, 4 year, 5 day), school, and the deadline's date in
  Mountain time; no posted date (first update that found the role). Internal-only roles are dropped. Nebo's bus
  attendant at $17.81 "per year" is the board's own slip and `drop_implausible_pay()` blanks it. The endings check
  doesn't visit these pages. Fixtures: Nebo's board record (signed logo URL removed) and roles, 2026-12-01. MT and
  WY have no `Nimble` rows: no change.

# edjobs 0.131.0

* `fetch_dsdjobs_postings()` / `parse_dsdjobs_postings()`, registry platform `DSDJobs`: Davis School District's own
  board (dsdjobs.net, Utah's largest unread district, 72,499 students). One request per 50 announcements to the
  board's `Jobs/GetList` (69 on 2026-12-01 = 2 requests), `delay = 30` seconds apart for its robots.txt
  `Crawl-delay: 30`, no quick retry. Title, location, closing date and the board's category; no posted date on the
  list (shown as the first update that found the posting) and no pay (none on the one detail page read). In-house
  announcements are dropped (outside candidates can't apply). The endings check doesn't visit these pages. Fixtures:
  both list pages, 2026-12-01. MT and WY have no `DSDJobs` rows: no change.

# edjobs 0.130.0

* `weekly-run.yml`: the per-source auto-fix step runs last, after the commit and push, with a 15-minute limit, and
  the scrape job's limit goes from 60 to 120 minutes. On 2026-11-30 MT's run was at 55 minutes when it reached the
  auto-fix step (IPEDS was answering HTTP 524 slowly); the step waited 5 minutes for a Copilot PR (out of AI
  credits), the job hit 60 and was cancelled before the commit, so that update's data was lost. MT's runs take 38-43
  minutes, WY's 19-31 (last 10 runs each). No R change.

# edjobs 0.129.0

* A new state's first weekly run works (Utah, 2026-12-01). `weekly-run.yml` saves the pre-run baseline only for the
  files that exist, and `check_run_row_counts()` skips with a message when there's no baseline. The steps that need
  a state's own script run only when it has one: the two duration-spell scripts, `build_posting_spells.R` and
  `check_rebuild_parity.R` (skipped with a line in the log), and the schema and data-quality gates (skipped with a
  `::warning::` naming the missing file, since those are blocking gates). The presence-age check skips a repo with
  no `presence` branch. MT and WY have every file and the branch: no change.

# edjobs 0.128.0

* `refresh_data_coverage()` takes `key` (default `"District"`), so a state can set colleges' `Data_Coverage` in
  `salarymap.csv` with `key = "Name"`: Utah marks the 7 of its 16 colleges whose boards aren't read yet with
  `NOT_READ_COVERAGE`, as it does districts (Mike, 2026-12-01). Only `key` and `Data_Coverage` are joined from
  `tiers`; a file without the `key` column is an error. MT and WY pass `District` / `Data_Coverage` tiers on
  `salarymap2.csv`: no change.

# edjobs 0.127.0

* The drift and pay-coverage checks read each archived week's counted rows: `counted_archive_rows()` restates an
  archive written before the stale-ad rule (`stale_flags_for_archive()`, with that run's date; feed rows not judged
  by their dates) and leaves stale rows out, as `combinedclean.csv` does. Before, the history kept the old board ads
  and this update's rows didn't, so MT's Poplar (5 of its 6 archived postings with pay were old ads; its 3 counted
  postings state none) was flagged as a pay drop in every update from 2026-11-28. Replayed on both states' archives
  (MT 11-26, WY 11-27): the Poplar flag goes; drift flags are the same before and after (MT 3, WY 0).

# edjobs 0.126.0

* `NOT_READ_COVERAGE` ("Postings not read yet"): a `Data_Coverage` tier for a district whose job board nothing reads
  (a state with no statewide feed; Utah, Decision 3, 2026-11-30). `dashboard_server_shared()` blanks such a
  district's `CurrentCount`, `WeeklyNew` and `Vacancy_Rate` (`mask_not_read_counts()`), so the map keeps its dot
  (smallest size, no vacancy color) with the badge, careers link and context lines, but no openings, new postings,
  vacancy rate, sample titles or "View all jobs" link; the District Summary table and compare cards show `NA` /
  "N/A" rather than 0, and the map's "Showing N of M active locations" counts only read districts. A search or a
  posting-volume filter leaves not-read dots out. States without the tier see no change.

# edjobs 0.125.0

* Tyler Portico / Tyler Employee Access boards move into the package from Montana's `direct_api_scrapers.R`:
  `fetch_tylerportico_postings(tenant_subdomain, institution_name, board_url = NULL)`,
  `parse_tylerportico_positions()` and `tylerportico_close_date()`, with a `TylerPortico` entry in
  `default_scraper_specs()`. `board_url` (the registry's `Job_Link`) may name either the legacy
  `*.tylerportico.com/tess/citizen` host or `*.employeeaccess.tylerapp.com/resident` (Utah's Juab), and
  `k12_link_posting_id()` reads both hosts. The parser now also returns posted pay from Tyler's `salaryRange`
  through `extract_posted_pay()` (on 2026-11-29: Bozeman 6 of 49 postings, Juab 5 of 7). Fixtures are saved live
  responses (Kalispell, Bozeman, Juab).
* `evaluate_run_expectations()` returns a 0-row table, rather than failing, when the expectations table is empty.

# edjobs 0.124.0

* Toyland (`inst/toystate/`) now covers colleges (`he_institution_registry.csv`, `places.csv`, `toy_he_run()` using
  `scrape_he()` + `run_he()`, PeopleAdmin + NEOGOV fixtures) and the "no statewide feed" (`feed = NULL`) weekly
  checks in package CI (`test-toy-state.R`).
* `check_drift_step()` and `corroborate_drift_step()` skip `summarize_central_safety_net()` and the `"Statewide
  feed:"` line when `state_config(feed = NULL)` is set (`build_drift_report_markdown()` also guards a NULL
  `feed_short_name`), and `location_town()` skips state-abbreviation matching when `state_abbrev` is `NA`.
* `ccd_district_towns()` and `fill_k12_locations()` use `pad_nces_id()` rather than `as.integer()` so leading-zero
  7-digit NCES LEAIDs pad without coercion warnings or `"     NA"` strings, and `test-toy-state.R` also exercises
  `run_expectations_step()`, `salary_drift_step()`, `check_census_step()`, and `refresh_posting_status()` with `feed = NULL`.

# edjobs 0.123.0

* `build_k12(frames, config, registry, run_date)`: the weekly K-12 build as one call (Utah phase 0, gap 3 slice 4),
  on `run_he()`'s pattern (`state_config(k12 = k12_config(...))`): standardizes `date_posted` per frame, flags stale
  board ads (`flag_stale_board_postings()`, leaving statewide-feed rows unflagged), runs `feed_step` (or binds
  `frames`), repairs text encoding on `text_cols`, fills district towns (`fill_k12_locations()`, optionally correcting
  feed towns via `correct_feed_locations`), trims title detail (`move_title_detail()`), assigns posting identity
  (`identity`) and runs `after_identity`, writes the raw archive, refreshes SchoolSpring endings, builds
  `combinedclean.csv` (`combinedclean` hook or `build_k12_combinedclean()`), and appends the history files
  (`write_k12_history()`). Toyland (`inst/toystate/pipeline.R`) runs through `scrape_k12()` + `build_k12()`, and both
  states' recorded-archive replays match their old combine chunks cell for cell.

# edjobs 0.122.0

* `k12_salarymap2_rows(salarymap2, registry, extra_entities)`: salarymap2.csv's rows and fixed columns (`NCES_LEAID`
  as an integer, `County`, `Latitude`, `Longitude`, `Job_Link`) from the K-12 registry plus the state's extra map
  entities (Wyoming's WSBA-listed employers with no registry row), additions and removals named; other columns and
  their order kept (gap 3 slice 3). Wyoming's `refresh_k12_static_columns()` generalized; Montana's inline join did the
  same. On both states' files today: Wyoming byte-identical, Montana every value identical.

# edjobs 0.121.0

* `scrape_k12(config)` and `k12_config()`: the weekly K-12 board scrape as one call (Utah phase 0, gap 3 slice 2), on
  slice 1a's pattern (`state_config(k12 = k12_config(...))`): each registry row on the state's board platforms fetched
  with its scraper spec (the caller's `safe_scrape()`), the platform's `after` hook (SchoolSpring's details), one raw
  row per posting (`k12_raw_rows()`, with the platform's `extra` columns), then the extra sources; one frame per group
  in `frame_order`, each with the group's `keep` columns. Unlike `scrape_registry_platforms(shape = "k12")` (seven
  columns and pay, for the district-site groups) it keeps `k12_raw_rows()`'s full columns. On the toy state it gives
  the boards the rows the toy's own per-row loop gives.

# edjobs 0.120.0

* `refresh_he_context(unitid_map)`: the college context as one call (gap 3 slice 1b): IPEDS staff pay, the state's
  `he_config(refresh_extra =)` step (Wyoming's UW salary book), salarymap.csv's rows and fixed columns, IPEDS
  salaries, fall enrollment and its trend, the Pell share and the Census county context, logged under the state's
  abbreviation.
* `he_salarymap_rows()`: the college registry is salarymap.csv's list (Mike, 2026-11-28, Montana's way): a new
  registry college gets a row, a removed one goes, each named in a message; `County`/`Latitude`/`Longitude`/`Link`
  from the registry, other columns and their order kept. A college with no IPEDS unit ID is named too (the IPEDS
  refreshes left-join, so a misspelled name would otherwise just get blank columns), less `he_config(ipeds_gaps =)`.
  Replaces Montana's inline join and Wyoming's `refresh_he_static_columns()` (which stopped the run when the lists
  differed); on both states' files today the written salarymap.csv is byte-identical to theirs.

# edjobs 0.119.0

* `scrape_he()` and `run_he(frames)`: the weekly college run (Utah phase 0, gap 3 slice 1a). `scrape_he()` scrapes
  every registry college and the state's extra sources in the state's order; `run_he()` binds ([combine_he_frames()]), place ([place_he_postings()]), write the raw archive, the
  dashboard rows ([finish_he_rows()] then the state's `after_finish`) and the history ([write_he_history()], canonical
  names). The state's differences are `state_config(he = he_config(...))`: platform groups, per-platform expected
  columns and `after` hooks, extra sources (`function(registry, scrape)`, `scrape` being the caller's `safe_scrape()`), the frames' order, the places and campus
  departments files, the institution-name function, `after_finish` (Mike's option A, 2026-11-28: data plus named
  hooks, not stages a state swaps). Posting status and the coverage calendar read the K-12 side too and stay outside.
  `writexl` (Suggests) is needed to run it.

# edjobs 0.118.0

* `k12_page_posting_id()`: a posting's own page or file as its ID, `"url:<link>"` (a PDF, a Trakstar posting, a slug
  page, a page keyed by `?id=`), moved from Montana's `is_stable_posting_url()`. `k12_posting_identity()` uses it after
  the job-number link and the fetcher's ID; held by two titles in one run it is a board page (fallback). Mike's
  decision 2 (2026-11-28): measured on both states' updates since 2026-08-01, of the same district + title held once
  in consecutive updates (MT 353, WY 96) the link changed in none, while the fallback key would give a re-dated posting
  a new ID. `k12_link_posting_id()` is unchanged (the presence check and the WSBA dedupe read job numbers only).

# edjobs 0.117.0

* `k12_posting_identity()`: a platform job-number link (`applitrack:`, `schoolspring:`, `paylocity:`, `redrover:`,
  `tedk12:`, `tylerportico:`) held by two titles in one run stays the posting's ID. The shared-link rule (two titles,
  one link: a board page) is for other links. Measured on WY's archives since 2026-08-01: the rule fired 124 times on
  job numbers, in 62 groups, and every one was one posting under two wordings (a WSBA copy with "Closes 1/24" added,
  a title edited between SchoolSpring's two link forms, one Red Rover opening listed twice); each became two
  fallback IDs and counted twice. MT: 0.

# edjobs 0.116.0

* `k12_posting_identity()` joins a fallback ID's parts with `" | "` (`"fb | <district> | <board> | <title> |
  <posted>#<n>"`), not a control character: the states write the weekly ID to their published files, where Wyoming
  keeps IDs printable. The same rows group together.
* `k12_source_posting_id()` reads a stored `"fb | ..."` ID as no ID, as it did Wyoming's `"fallback | ..."`, so a
  rebuild from the archives builds the fallback again from the fields.

# edjobs 0.115.0

* `k12_posting_identity(rows, run = NULL)`: one ID per posting per run, the same rule in every state (Utah phase 0,
  gap 2). A posting's own link ([k12_link_posting_id()], else the fetcher's `posting_id`) is its ID, unless two titles
  share that link in one run (a board page); otherwise **district + board + title + posted date, numbered within the
  run**. Mike chose this key on 2026-11-28 from a replay of every update since 2026-08-01: 65 split postings in
  Montana and 3 in Wyoming (all from a changed posted date), against 591 / 168 for Montana's key (source label +
  district + title + location + posted date) and 213 / 74 for Wyoming's weekly key, which also merged and dropped 993
  rows. It is Wyoming's Listing Duration rule (`assign_posting_identity()`), with the posted date written `YYYY-MM-DD`
  instead of a day count (the same rows group together).
* `k12_posting_board()` (Wyoming's `k12_posting_source()`, with a statewide feed's page as the `feeds` argument) and
  `k12_source_posting_id()` (from Wyoming), which it uses.
* The toy state no longer defines `toy_posting_identity()`: its gap list is `toy_k12_run()` alone.

# edjobs 0.114.0

* `k12_raw_rows(df, registry_row)`: one raw row per posting from any board fetcher's output (Utah phase 0, gap 1), in
  `K12_RAW_ROW_COLUMNS` (`title`, `date_posted`, `position`, `location`, `url`, `posting_id`, `District`,
  `Posting_Source`, `Close_Date`, `Job_Status`, posted pay), plus `extra` columns as text. It replaces each state's
  per-platform mapping (WY's registry-loop `switch()`, MT's per-platform blocks). AppliTrack's url is the posting's
  own page from its job ID and its `posting_id` `"applitrack:<tenant>:<job_id>"`, the tenant being the registry's
  `Platform_Key` (equal to the tenant in `Job_Link` for all 23 MT and 21 WY AppliTrack rows); other boards'
  `posting_id` is the fetcher's. Two rules Mike chose on 2026-11-28 from measurements: the board's own `position` is
  kept (WY and the toy did, MT dropped AppliTrack's; the published tables recompute it from the title, so only MT's
  raw archive changes), and a blank `location` takes the registry row's `City` on every platform (MT's Red Rover rows
  did this; WY's `City` is blank in every row, so no WY change).
* `K12_PLATFORM_SOURCE_LABELS` and `k12_posting_source_label()` (moved from Wyoming, Tyler Portico added from Montana):
  the `Posting_Source` wording both states' archives already carry.
* `scrape_registry_platforms(shape = "k12")` maps each registry row's postings through `k12_raw_rows()` (a blank place
  takes the row's `City`), returning the same columns as before.
* The toy state no longer defines `toy_raw_rows()`: the gap list in `test-toy-state.R` is two functions. Its rows now
  carry the platforms' labels in `Posting_Source`.

# edjobs 0.113.0

* `read_k12_registry()` and `read_he_registry()`: read a state's registry the same way in every state (Utah phase 0,
  gap 4). Every column text with blanks as `""`, `Latitude`/`Longitude` numbers, `NCES_LEAID` 7-digit zero-padded text;
  stops naming any missing column of `K12_REGISTRY_COLUMNS` / `HE_REGISTRY_COLUMNS`. The default path is the state's
  file name; a relative path not in the working directory is looked for in its parents (both states did this with
  `here::here()`, so their tests can read the registry from `tests/testthat`). Measured on both states' real
  registries (now test fixtures): Montana's values are what its plain `read.csv()` gives, apart from `NCES_LEAID` as
  text instead of integer; Wyoming's are what its own reader gives, apart from `City` (blank in all 52 rows), now `""`
  instead of logical `NA`. The package's dispatch reads both the same (`registry_text()`).
* `scraper_registry()` given a CSV path reads it this way (was a plain `read.csv()`; neither state passes a path).
* The toy state no longer defines `toy_registry()`: the gap list in `test-toy-state.R` is three functions.

# edjobs 0.112.0

* CCD matching pads NCES ids (`pad_nces_id()`, internal): a state with FIPS 01-09 whose crosswalk is read as numbers
  loses the leading zero (`0800001` -> `800001`) and matched nothing in `parse_ccd_teacher_fte()`,
  `parse_ccd_frl_share()` and `parse_ccd_school_staffing()` (full review 2026-11-27, 2.5). Urban's API gives padded
  strings (checked for Colorado), so Montana and Wyoming are unchanged.
* `parse_neogov_html()` builds links with `xml2::url_absolute()`, so an absolute `href` is kept as it is.
* `.Rbuildignore` leaves out `.git` (a worktree's `.git` file gave an R CMD check NOTE).

# edjobs 0.111.0

* `built_with_edjobs()`: a "Built with edjobs" line, with a link to the package on GitHub, for each state's data-sources
  footer (Mike 2026-11-27). The Data tab's citation card adds that edjobs is open source and another state can start
  from it and its worked example state.
* `LICENSE` holds the full MIT text (was the two-line R stub plus `LICENSE.md`), so GitHub labels the repository MIT
  instead of "Other". R CMD check --as-cran gives a NOTE for it ("License stub is invalid DCF"), not a warning.

# edjobs 0.110.0

* Listing Duration text: days listed run to halfway to the next update once a posting is gone, not a flat 7 days
  (full review 2026-11-27; Mike's call). The states' duration scripts change with it: the +7 assumed weekly updates,
  and both states update twice a week since 2026-11-17. The same end the posting spells use (midpoint to the next
  run). Measured: ended listings' median MT K-12 35 -> 32 days, WY 28 -> 25; still-listed ones get nothing added.

# edjobs 0.109.0

* `k12_link_posting_id()` reads SchoolSpring's `?jobid=` links and Paylocity's `Details/<id>` links (with or without
  the trailing slug), the forms WSBA links to. WY's WSBA dedupe matches by that ID, so 7 postings on 2026-11-27
  counted twice (WSBA and the district's board, same job ID; the full review found 3: Campbell #1's two and Laramie
  Montessori's counselor; the other 4 have WSBA's wording of the title) count once from WY's next update. WY's posting
  spells, replayed: 13,073 -> 13,063 (10 pieces now joined by ID), medians unchanged. The review's two other pairs
  (Carbon #2, Sweetwater #1) link WSBA to a category page with no job ID and stay as they are (Mike, 11-27: censor,
  don't link).

# edjobs 0.108.0

* College tables count branch campuses in their college (full review 2026-11-27; Mike's call). The Institution
  Summary and the comparator listed each branch-campus map dot as a college of its own (MT 10 extra rows, WY 14), with
  0 faculty openings and no IPEDS figures, while the main row's Current Openings left those postings out and its
  Faculty and Adjunct columns counted them. `he_institution_rows()`: one row per college, its campuses' current and
  new-this-week counts added. The map keeps a dot per campus.

# edjobs 0.107.0

* "New This Week" covers every role (full review 2026-11-27; Mike's call). It compared the teaching (K-12) and faculty
  (college) history files only, so the Jobs tabs' button on an all-roles table dropped every new paraprofessional,
  custodian, coach or staff posting, and the map's and summary tables' "New This Week" counted teachers and faculty
  only. `write_k12_history()` and `write_he_history()` now also keep `k12_recent_postings.csv` and
  `he_recent_postings.csv` in the app folder (`write_recent_postings()`: the last two weeks' latest updates, every
  role, only the columns compared), which the reusable weekly workflow commits. The K-12 rule is unchanged
  (`find_k12_new_postings()`, rule A); the college rule both apps had is now `find_he_new_postings()` (title,
  location, institution), and the college Jobs filter matches on all three (it left out location).

# edjobs 0.106.0

* Posted pay (full review 2026-11-27): a monthly amount counts from $50 (was $300), so UW's real $100-a-month
  resident-assistant stipend isn't blanked; over both states' archives it and one misread hourly range (which the
  parser no longer makes) were the only monthly amounts under $300. Weekly pay has a range ($100-$10,000) instead of
  being blanked as an unknown unit, and JSON-LD `unitText` spellings HOURLY, DAILY, WEEKLY, MONTHLY, YEARLY, ANNUAL
  map to their units. The review's other two pay cases (WY Carbon #1's "$23.8512 month", MT Missoula's "2/hour
  minimum") already parse right since 0.99.0; the archived values were written by older versions.

# edjobs 0.105.0

* Dashboard fixes from the 2026-11-27 full review. Home "Last 12 Weeks" sparklines count a week a district, college
  or job type had no postings as 0 instead of skipping it and reaching further back (`group_weekly_series()`; WY's
  Fremont County SD 25 skipped 10-09 and 10-16). Clickable names with an apostrophe work: the Home tables and map
  popups escaped `'` as `&#39;`, which the browser decodes before the JS runs, so MT's "St Mary's School" link
  failed (`js_attr_string()`). Compare cards no longer read "Gallatin County County" or "Albany County, Wyoming
  County" (`county_subtitle()`). The K-12 and college trends plots show about 8 date ticks, labeled "Jan 2026" when a month or more apart and
  "Nov 09" when closer, instead of a tick on each of WY's 121 run dates with no year (K-12).

# edjobs 0.104.0

* Stale board ads, restated: `stale_flags_for_archive()` gives an archive written before the rule its flags, judged
  with that run's own date (the cutoff moves with each run), and leaves an archive the rule wrote as it is. A state's
  archive reader calls it before `drop_stale_rows()`, so every week shown is counted under one rule instead of the
  rule's first run dropping the old ads all at once. Measured (both states' archives, 2026-11-26): MT -1.0% to -4.0%
  of counted rows a week since 08-06 (about 23 of 328 teaching postings on 11-23); WY 0.3% to 3.2% a week since
  2024-08-02 (up to 10 teaching postings a week; 264 of the 291 flagged teaching rows over all weeks are Fremont County SD 38 ads).

# edjobs 0.103.0

* Filled postings by public record: `filled_record()` reads and checks a state's table of postings a public record
  shows as filled (district, title, optional posted date, evidence without names, source URL, the record's date, and an
  `Until` date), and `filled_record_reason()` gives each matching row its reason, for `Stale_Reason` or a feed's drop
  reason. One posting at a time, each with its source; an entry expires so a job advertised again next year counts.
  Built for MT's spring-postings check of 2026-11-26 (Custer's board still listing a PE and a Vo-Ag job its board
  agendas record as hired).

# edjobs 0.102.0

* `check_drift_step(skip_platforms = )`: K-12 districts whose registry Platform has no board (MT's "OPIOnly") aren't
  judged, as `check_silent_sources_step()` already does. A district moved to one kept its old board's baseline and read as
  a scraper gone quiet: MT's Lodge Grass (OPI only since 11-22) filed auto-fix issue #156 on 11-26. Replayed on MT's
  11-26 data: 4 flagged without it, 3 with it (Lodge Grass out, the rest unchanged).

# edjobs 0.101.0

* CSS boards: `Pay_Page_CSS` (rules column) reads posted pay from each posting's own page, the text of the elements it
  names, for a board whose cards cut the pay off or leave it out (`css_board_page_pay()`). Only links that are their own
  web page are fetched (not the board, not a PDF or image); a page that can't be fetched leaves that posting without pay.
  Measured on MT's 11-23 archive: 7 of 12 such postings (Charlo 2, Rocky Mountain College 5) state their pay there.

# edjobs 0.100.0

* K-12 places from CCD: `fetch_ccd_district_towns()` / `ccd_district_towns()` give each district's office town and its
  schools' towns, `refresh_district_towns()` keeps them in the app folder's `district_towns.csv` (a reference table: a
  failed refresh keeps the file), and `fill_k12_locations()` gives a posting with no place its district's town when all
  the district's schools are in one town, and corrects a statewide feed's town that is none of the district's to its
  office town.

# edjobs 0.99.0

* Text boards (review step 8): `fetch_text_board_postings()` / `parse_text_board()` read a job page with no useful markup
  by rules on its lines of text (`text_board_rules()`: section start and stop, which lines are titles, what to strip,
  which lines state pay), one row or more per source in the state's own file; `text_board_spec()` is its dispatch spec. A
  missing start or stop line is an error rather than an empty board. Posted pay is read from the lines a rule names.
* CSS boards: `Strip_Regex` (removed from titles) and `Link_CSS = "@item"` (an item that is itself the link).
* `extract_posted_pay()` reads "$16.97 per hour to $20.04 per hour" as a range (it read the low end only).

# edjobs 0.98.0

* Reference and salary stages (review step 5, slice E): `refresh_pay_benchmarks()` (BLS OEWS and QCEW),
  `refresh_ipeds_staff_pay()`, `refresh_ipeds_he_salaries()` (with the prior-year columns, `widen_salary_trend()`),
  `refresh_ccd_teacher_fte()` and `refresh_data_coverage()`, the blocks both states' Rmds wrote out the same way. The salary
  trend is still fetched only when the current salaries came back. The state's own sources (DLI, WSBA, UW's salary
  book) stay with the state.

# edjobs 0.97.0

* The higher-ed stage after the scrapes (review step 5, slice D): `combine_he_frames()` (scraped frames to one table),
  `finish_he_rows()` (placeholders out, implausible pay blanked, IPEDS staff estimates) and `build_he_history()` /
  `write_he_history()` (faculty rows, institution and job-type weekly totals, `allsum_he`, `allnow_he`), built one way by
  the weekly run and the from-archive rebuild. `HE_FACULTY_COLUMNS` names `facultydata.csv`'s columns. Placing on the map,
  a college's own salary book and the institution spellings stay with the state. Both states' old steps replay identically on
  the newest committed archives (tables identical, 5 of 5 history files byte for byte).

# edjobs 0.96.0

* `build_k12_history()` and `write_k12_history()` (review step 5, slice C1): the five K-12 history tables from counted
  postings (`k12jobanalysis`, district and job-type weekly totals, `allsum`, `allnow`), built one way by the weekly
  run and the from-archive rebuild. `id_col` keeps each state's counting (MT distinct `Posting_ID`, WY rows). Every file's
  append is checked before any is written. Both states' old steps replay byte for byte (5 of 5 files, same-day re-run and
  a new run date). The toy state uses it.

# edjobs 0.95.0

* `scrape_registry_platforms(platforms = NULL)`: every registry row is its own group, in the registry's order, named by
  its name column (Wyoming's nine colleges keep their file order through it). Wyoming's higher-ed chunk replays
  identically (9 of 9 frames, same log order).

# edjobs 0.94.0

* **Direct-board stage, higher ed** (review step 5, slice B): `scrape_registry_platforms(shape = "raw")` keeps each
  scraper's own columns and adds the registry's name column (`Institution`) unless the scraper set it (JazzHR's parser
  splits Montana Tech and Highlands College). `after` runs a hook per platform on a non-empty result (NEOGOV's shared
  board assigned to campuses). `source` may name a registry by its `where` ("he_institution_registry.csv"), and
  `expected_cols` may be a list by platform. Montana's higher-ed chunk (12 platforms) replays identically through it.

# edjobs 0.93.0

* **Trends tabs (K-12 and higher ed):** the multi-year plot's legend sits under the date axis, anchored left, titled
  "Category" above its items (`trends_plotly()`, internal). `ggplotly()`'s own horizontal legend put the raw column
  name to the left of the items, so on a full-width plot the title was clipped ("road_Category") and the last item
  ran off the right edge ("Librai"). Checked by screenshot on both states' committed data.

# edjobs 0.92.0

* **K-12 direct-board stage** (2026-11-17 review, step 5): `scrape_registry_platforms(registry, platforms)` scrapes
  every registry row on the listed platforms through its `scraper_spec()` (the call the live check and repro script
  already make), under `safe_scrape()` with the district as the source, and returns one K-12 frame per platform
  group. `registry_posting_source()` labels a row from the registry's new optional `Posting_Source` column (blank:
  "<District> site (direct board)"). Each group's dates are parsed together, because `standardize_date()` picks
  formats from the whole vector. Montana's Rmd replaces 46 per-platform blocks with one call; a stub replay of
  the old blocks gives identical frames.
* The default `CyberSchool` spec passes the mode ("items") and the registry list rules, as the Rmds did, so a rule
  added to a CyberSchool row is read by the live check too.
* `resolve_scraper_call()`'s per-row lookup is now `scraper_call_for_row()` (internal), shared with the stage.

# edjobs 0.91.0

* **K-12 Trends tab:** `k12_trends_panel(counting_note = )` is now a footnote at the bottom of the tab (small muted
  text, above the site's data-sources footer) instead of a box under the multi-year plot, where it covered the plot's
  date axis. Cause: the server draws both Trends plots 500px tall (`ggplotly(height = 500)`) while their containers
  were plotly's default 400px, so the axis and legend spilled onto what came next. Both containers (K-12 and higher
  ed) are now 500px.
* K-12 Trends help popovers (Current and Multi-Year) now say what the counts leave out: "Counts full teaching
  positions only: part-time teacher, substitute and coaching postings are not included." The charts count postings
  classified Teacher; Part-Time Teacher, Substitute and Athletics are separate classes (Montana 2026-11-23: 318 Teacher
  postings counted; 15 part-time teacher, 264 substitute and 183 athletics postings not).

# edjobs 0.90.0

* **Stale board ads** (`flag_stale_board_postings()`, `stale_board_rule()`, `stale_board_reason()`,
  `stale_cutoff_date()`, `mark_stale_feed_rows()`, `drop_stale_rows()`, `is_stale_flagged()`; Mike, 2026-11-24).
  A board platform keeps an ad listed, and takes applications for it, until the district deactivates it, whatever its
  dates: AppliTrack's "Closing Date" is free text the district types. A dated board posting whose posted date, or a
  stated closing date that parses as a date, is before the start of the previous school year (with the defaults the
  July 1 that began it: 2025-07-01 during 2026-27) is flagged in `Stale_Reason` and not counted. Never flagged:
  standing pools (`STANDING_POOL_PATTERN`), ongoing roles (`STALE_ONGOING_ROLE_PATTERN`: bus drivers and aides,
  paraprofessionals and aides, custodians and maintenance, food service) and athletic coaches
  (`STALE_ATHLETIC_COACH_PATTERN`; an instructional, academic or literacy coach is judged by its dates). The
  school-year start, how many years back the cutoff is, and the exempt titles are a `stale_board_rule()`, set per
  state with `state_config(stale_rule = )`. It works for any source with a posted or closing date (AppliTrack,
  SchoolSpring, Tyler Portico, Red Rover, TedK12, dated district pages). Flag, don't delete: the raw archive keeps
  the rows, and `drop_stale_rows()` leaves them out of what is counted; an archive without the column is unchanged.
  A feed row that is the same ad as a flagged board posting is marked with `mark_stale_feed_rows()` (the match is
  the state's own). The toy state runs it. Replayed on the latest archives: 43 of 1,164 Montana board rows on
  2026-11-23 (2 of them placeholders already not counted), releasing the 5 OPI postings matched to them; 6 of 688
  Wyoming board rows on 2026-11-20. Measured in the workspace's `claude-notes/2026-11-24_stale-ats-ads/README.md`
  (option C).

# edjobs 0.89.0

* **`scraper_spec(parse_fn = )`**: a platform's dispatch entry can name its parser when it isn't the fetch
  function's `parse_*` twin. `resolve_scraper_call()` returns it, and the auto-fix evidence
  (`gather_autofix_evidence()`, `fixtures_by = "tests"`) finds a source's fixtures from the tests of the fetch
  function and of that parser. Until now the parser was always guessed by swapping `fetch_` for `parse_`, which
  for `fetch_css_board_postings()` gave `parse_css_board_postings` (no such function), so a test block titled
  `parse_css_board: <source>` gave the issue no fixtures. Named: `css_board_spec()` (`parse_css_board`),
  AppliTrack (`parse_applitrack_output`), SchoolSpring (`parse_schoolspring_json`), Red Rover
  (`parse_redrover_json`), NEOGOV (`parse_neogov_html`), Trakstar (`parse_trakstar_list`). A test checks every
  default spec's parser exists and is the one its fetch function calls.

# edjobs 0.88.0

* **SmartSites (ParentSquare) district pages** (`fetch_smartsites_postings(url, location)`,
  `parse_smartsites_postings()`, spec `SmartSites` on `Job_Link` and `City`). One reader for the site family's
  three posting widgets, each read wherever it appears on the page: the document list (title in `data-searchText`,
  date "added YYYY-MM-DD" in the link's label), the image gallery (each flyer's alt text, no date) and posts (title
  and "July 10, 2026" date). SmartSites renders them the same way on every site, so there are no per-district
  rules. Application forms and "logo" images are dropped; Link is the page. A SmartSites page with no widget reads
  as zero rows; a page with no SmartSites markup at all is an error (the site has moved), so it isn't logged as an
  empty board. Replaces three state scrapers: one board on each widget (measured 2026-11-23: on their fixtures and
  that day's pages the reader gives the same rows, titles, dates and links as the old parsers). Free text typed
  into an editor block isn't read (`parse_css_board()` reads that with a per-source selector).

# edjobs 0.87.0

* **CSS boards** (`parse_css_board()`, `fetch_css_board_postings()`, `css_board_rules()`, `css_board_rule()`,
  `css_board_spec()`; package review step 8, slice 4). One reader for job pages with no platform behind them whose
  one-off parsers differed only in their selectors. Each source's selectors are a row of the state's own
  `css_board_rules.csv`, keyed by its registry name: `Title_CSS`, optional `Item_CSS` (one element per posting; its
  title, link and location are read inside it), `Link_CSS` (blank: the page; `@title`: the title's own `href`; or a
  selector in the item), `Location_CSS` (falls back to the registry's place), `Board_CSS` (an element the board
  always has: missing, the scrape stops with an error instead of reporting no postings), `Exclude_Regex`,
  `Include_Regex`, `Max_Title_Chars` and `Max_Tries`. Links are made absolute against the page; titles are trimmed
  and blanks dropped; repeated titles are kept. A state's registry rows use `Platform = CSSBoard` and
  `css_board_spec(rules, url_col, place_col, name_col)` in its `scraper_specs()`. First used for five Montana
  college pages, whose old parsers give the same rows on every captured fixture.

# edjobs 0.86.0

* **Live dashboard check** (`live_check_step()`, `check_live_dashboard()`; reusable workflow
  `.github/workflows/live-check.yml`). Connect Cloud redeploys a state's app on every push to main, and every other
  check runs before that push. This one reads the live page's "Refreshed on" date, from the HTML the server sends,
  until it equals the latest `Archive_Date` in main's `allsum.csv` and `allsum_he.csv`. It reads again while
  the page is Connect Cloud's "Loading..." page or still shows the previous date, for up to 40 minutes. A failure
  (`stale`, `no_app`, `unreachable`) files one issue, or comments on the open one, and fails the run. A pass closes
  that issue. On 2026-11-23 both live dashboards passed (MT November 23, WY November 20, the dates on their mains).
  It checks the date only. After a change to code alone the date doesn't move, so a pass then shows the page loads
  with the right data, not that it runs the new code.

# edjobs 0.85.0

* **Trakstar Hire boards** (`fetch_trakstar_postings()`, spec `Trakstar` on `Job_Link`; first used for St. Labre
  Indian School, MT, 2026-11-23). Reads the list pages (`?p=2`, ... until a page has no cards) and each posting's
  page for its posted date (the JobPosting block's `datePosted`), closing date (`validThrough`, none on St. Labre's
  board) and pay (the description text). Titles come from the list cards. Posting_ID is `trakstar:<org>:<id>`.
* **`parse_jobposting_jsonld()` reads blocks with raw line breaks in their strings.** Strict JSON forbids them and
  Trakstar writes them on every posting page; a block that fails to parse is retried with them read as spaces. Only
  NEOGOV used the function before; its blocks parse on the first try, so nothing changes there.
* **A pay grade's low-mid-high steps read as first to last** (`extract_posted_pay()`): "Salary Grade: 13A
  ($100,323-$125,404-$150,812)/yr" is $100,323-$150,812, not $100,323-$125,404. Only a rising chain whose top is at
  most twice the middle counts ("$20 - $25 - $3,000 signing bonus" stays $20-$25). No archived text in either
  state has such a chain (787 pay texts in 145 archives compared with 0.84.0: none changed).

# edjobs 0.84.0

* **One week rule, not two.** 0.83.0's `latest_run_per_week()` repeated `latest_snapshot_per_week()`, which the
  weekly-totals downloads already used (the latest snapshot in each ISO week). The sparklines now call that function
  and take the last 12 rows; `latest_run_per_week()` is removed (no state used it). Same points as 0.83.0.

# edjobs 0.83.0

* **"Last 12 Weeks" sparklines plot one point per week** (`latest_run_per_week()`; Mike, 2026-11-23). The Home
  tab's top-districts, top-colleges and top-job-type tables and the Trends tabs' current tables took the last 12
  runs; since both states update twice a week (2026-11-17) that covered about 6 weeks (69 days in MT on 11-23), and
  an extra manual run added a point. Each sparkline now takes the latest count in each of the last 12 ISO weeks.
* **Plain time words in the dashboard text.** "This week's scrape", "weekly scrapes" and "scraped weekly" read
  "the latest update", "each of the last 12 weeks (the latest count each week)", "read twice a week"; the Listing
  Duration notes and the Data tab's download sources no longer say "scrape" (Mike: visitors don't know what a run
  or a scrape is; units are days, weeks, months).

# edjobs 0.82.0

* **An acknowledged silent source must still read as empty** (`check_ack_empty_text()`, `page_visible_text()`,
  used by `check_silent_sources_step()`; MT step 8 finding 1, 2026-11-22). `silent_sources_acknowledged.csv` takes an
  optional `Empty_Text` column: a pattern (Perl regex, case-insensitive) the board's visible text matches while it
  is empty ("There are currently no job openings", or a heading running straight into the footer for a blank page).
  Each run fetches the board (`Job_Link` in the registry) and checks it; a page that no longer matches, fails to
  load, or has no link brings the source back in the drift report as "needs a look". Without the column, or with it
  blank, an acknowledgement holds as before (while the scrape doesn't error). The fetch retries gateway errors
  like the scrapers do and caps a server-asked wait at 60 s, and the workflow step has a 10-minute timeout. The
  visible text drops zero-width characters and folds thin and non-breaking spaces. Write a pattern that runs from
  the board's heading to its footer, so a posting added anywhere in between breaks it (review, 2026-11-22: a bare
  "no openings" sentence still matched with a posting typed beside it).

# edjobs 0.81.0

* **A feed title that names no job gives way to the description's** (`feed_description_title()`, used by
  `build_k12_combinedclean()` for feed rows; MT drift triage, 2026-11-22). OPI Jobs for Teachers' title is its
  category field, and "Other" / "Administrative - Other" name no job: a cook, a district clerk, St. Labre's band,
  theology and VoAg teachers. For those two titles the row's `title` becomes the job named in the description: a
  labeled title ("Job Title: Band Teacher", "POSITION: CULTURE TEACHER"), else the role after "looking for",
  "seeking", "recruiting" or "accepting applications for", without leading adjectives; a name that classifies as
  "Other" is not used. `Posting_ID` is set before and doesn't change. Measured on the 18 distinct generic-titled OPI
  postings in MT's archives (hand-labeled): position and subject right for 16, was 9, none made worse; on 224 OPI
  postings with specific titles (held out) the extracted name never disagreed with the title's bucket, and no
  specific title changes. WY's feed has no descriptions: no change there. A labeled name that is only a building
  ("Position: HC - Davis Elementary") is not used (review, 2026-11-22). The archive diff and
  `reclassify_committed_data.R`'s guard see only `R/k12_he_classification.R`; this change is in
  `build_k12_combinedclean()`, so restate a state's history with 0.81.0 installed (rebuild, then `--skip-guard`).
* **"Family Consumer Science", "Family & Consumer Science" and "Family – Consumer Science" are their subject** (`classify_k12_subject()`), not
  Science Education. Archive diff, both states: 9 titles move, all to Family and Consumer Science.

# edjobs 0.80.0

* **An acknowledged drift item covers only what was checked** (`classify_drift_repeats()`, `parse_drift_report()`,
  `build_drift_glance_markdown()`; MT drift triage, 2026-11-22). `drift_acknowledged.csv` takes an optional `Details`
  column: what the report listed when a person checked it, "; "-separated (the postings at a district, as "Title
  (posted YYYY-MM-DD)", or the figure flagged). Such an entry acknowledges the item only while every "; "-separated
  part of the bullet's text after its name is one of those. A new posting at an acknowledged district, or a changed
  figure, brings the item back under "New this run", naming what isn't checked yet (`unchecked`). Without `Details`,
  or with it empty, an entry covers the whole item, as before. `parse_drift_report()` items gain a `details` column.
  This keeps an acknowledgement from hiding a later scraper miss at the same district.
  A line with no details of its own (postings on nested lines) is not acknowledged by a `Details` entry, and an en
  dash after the name is stripped like a colon (review, 2026-11-22).

# edjobs 0.79.0

* **A "$"-less number below a pay amount no longer makes a range** (`extract_posted_pay()`; MT drift triage,
  2026-11-22). Missoula County's "$24.00/hour - 2/hour minimum" (a two-hour minimum shift) read as $2-$24 an hour,
  which `drop_implausible_pay()` then blanked, so the posting showed no pay. A high end written without "$" that is
  smaller than the low end is now dropped: $24 an hour. Replayed on every archived `Pay_Text` in both states
  (1,095 distinct): this is the only change.

# edjobs 0.78.0

* **The drift issue says what is new and what keeps coming back** (`mark_drift_repeats_step()`,
  `classify_drift_repeats()`, `parse_drift_report()`, `drift_report_items()`, `build_drift_glance_markdown()`;
  test-kit plan item 3, Mike's option B, 2026-11-22). Before commenting, the weekly workflow reads the issue's earlier
  automated reports (its body and the workflow's own comments, the last 30) and puts a block at the top of this
  run's report: items not there on the last run day ("New this run") and items flagged on 3 or more run days in a
  row ("Still unresolved", with the count and the first date). The full report below is unchanged; if the step
  fails the report is filed as before.
  - An item is a top-level `- **Name**` bullet keyed by its section and name, so its numbers can change from run to
    run. Summary sections (feed totals, the safety-net summary) are not items. Sections that flag something without
    per-source bullets (rebuild parity, run expectations, a crashed monitoring step, keyword conflicts) are named
    in an "Also in this report" line, so "0 new" can't hide them.
  - Run days, not reports: of the earlier reports only the last on each date counts, and today's earlier re-runs or
    test dispatches are left out. A report without the item's section (a crashed check) or with it cut short ("...
    and N more", MT's 15-district OPI list) neither extends nor breaks an item's run.
  - A state's `drift_acknowledged.csv` (Section, Item, Reason, Acknowledged) takes items a person accepts out of both
    lists. A report too long for GitHub's comment limit is filed without the block.
* Replayed on MT drift issue #11's 10 run comments and WY #4's 6 (`claude-notes/2026-11-22_drift-repeats/`; the
  workflow also reads the issue body, MT's 10-27 report, which the replay doesn't): the last MT report would open with
  0 new and 23 still unresolved, led by 10 items flagged on all 6 run days since 11-03 (8 "on OPI but not on our
  scrape", Frontier's empty board, Swan River's DLI salary) and 5 on 5 run days (3 more OPI misses, Ulm's notice,
  OPI's own title lint); WY with Carbon 1's blanked pay.

# edjobs 0.77.0

* **A classic CyberSchool page with no jobs list is an error, not an empty board** (`parse_cyberschool_postings()`;
  test-kit plan item 6, 2026-11-22). An empty classic board keeps its list container (`div.pageData >
  div.listItem_list`: MT's Frontier, Saco, Montana City, Denton and Clancy); a classic page (generator
  `IESAres404`) without it, read in mode "items", is a non-jobs page or a changed site, so it stops and the scrape
  log records an error. Mode "text" and the newer IES layout (no marker when empty) are not checked. Live check
  11-22 on all 12 MT CyberSchool boards: no new errors (5 empty boards 0 rows, the other 7 unchanged).
  In drift corroboration this error (`PAGE_CHANGED_ERROR_PATTERN`) is not `confirmed_broken`: the page is still
  rendered, and the source is `likely_broken`, so it can get an auto-fix issue (a redesign needs a code or registry
  fix; a site failure doesn't).
* `attach_scrape_log_errors()` ignores scrape-log rows that aren't a source's own scrape (`LLMExtract: ...`, MT's
  shadow pilot; `Reference: ...`): a Gemini error was matched to the district (review of this release).
* **The silent-source check reads this run's scrape log** (`check_silent_sources_step(scrape_log_path = )`). A
  source with no rows in its last runs whose latest scrape errored is listed with the error even when
  `silent_sources_acknowledged.csv` lists it: the acknowledgement says the board is empty, not that it may break.
  Without this the CyberSchool error above would not show for the five acknowledged boards (an always-empty source
  has no drift baseline). On MT's archives today the list is unchanged (9 listed, 6 acknowledged).
* Fixed: with no statewide feed configured, `check_silent_sources_step()` dropped every K-12 row (`x != NULL` is
  `logical(0)`), so every K-12 source looked silent. Both states have a feed; a third state might not.
* Text-family boards (Edlio, WordPress, Google Sites, ...) get no "board found" signal: on MT's fixtures only
  Cottonwood's page says it has no openings, and the near-empty shells (Sun River Valley, Fishtail, Nye: 68-83
  characters) are too close to a real one-posting page (Billings, 117) for a length rule
  (`claude-notes/2026-11-22_board-found/`).

# edjobs 0.76.0

* **The drift report names sources judged genuinely empty** (`build_drift_report_markdown(judged_empty = )`,
  `corroborate_drift_step()`; test-kit plan item 7, 2026-11-22). A flagged source whose live page reads as having
  no openings (`looks_genuinely_empty`) used to be dropped from the report, so a source could fall to 0 and appear
  in no drift comment (MT's University of Providence, 4 rows on 11-03, 0 from 11-10). They are now listed last,
  under "Judged genuinely empty", and counted in the opening line; a run where every flagged source is judged
  empty still writes the report, with its own opening line. A source stays listed every run it is flagged. No
  verdict changes, and judged-empty sources still get no auto-fix issue.

# edjobs 0.75.0

* **Title lint: "document, not a job"** (`lint_title_shape()`, `TITLE_DOCUMENT_PATTERN`; test-kit plan item 2,
  2026-11-21). A title naming a notice, notification, handbook, lunch or breakfast menu, minutes, agenda,
  newsletter, calendar, checklist, a Title I parent letter or an enrollment or application form, or a title that is
  a heading or a no-openings line ("Job Description", "Requirements:", "Summary:", "Click here", "No open/current
  ..."), goes into the drift report's title section. MT's Ulm counted a Title I parent notice as a posting from 11-03
  to 11-19. The lint only reports; no row is dropped.
* Replayed on every distinct archived title in both states (14,749 source-title pairs, all K-12 and HE archives):
  5 newly flagged, all real non-jobs: Deer Lodge "No current openings", Terry "No open positions at this time",
  Fair-Mont-Egan "Job Description", Ennis's "Summary: ..." paragraph and Stone Child College's "H1 B Hiring
  Notification". Ulm's notice and Judith Gap's "Requirements: ..." were already flagged by other rules. Words that
  hit real jobs in the replay are left out: "policy", "I-9", "W-4", "registration", a bare "menu", and "Job
  Description" with a job after it ("Job Description - Music Teacher K12").

# edjobs 0.74.0

* **New weekly check: sources with no rows in their last weekly runs** (`check_silent_sources_step()`,
  `find_silent_sources()`, `build_silent_sources_report_markdown()`; test-kit plan item 1, 2026-11-21). A K-12
  registry district or HE institution with no rows in any of the last 4 weekly runs (one per week, the week's last
  run, today's included) goes into the drift report, unless it is listed with a reason in the repo's
  `silent_sources_acknowledged.csv` (`Type`, `Source`, `Reason`, `Acknowledged`). The drift check judges a source
  against its own average, so a source that never had rows was never flagged: MT's Ulm read a parent notice for
  weeks, and five CyberSchool parsers were written against empty boards. K-12 counts the board's rows, not the
  statewide feed's; an archive without `Posting_Source` counts every row under its district (it can only make a
  source look less silent). `skip_platforms` leaves out registry rows with no board (MT's `OPIOnly`). The weekly
  workflow runs it after the title-quality check when the repo has `.github/scripts/check_silent_sources.R`, and
  the self-check lists it if it crashes.
* Measured on the archives (2026-11-22): MT 14 K-12 districts and Missoula College (the review's list A, less the
  three districts now `OPIOnly`); WY none yet. Its archives before 11-13 have no `Posting_Source`, so WSBA rows
  still count for Sheridan County SD 3 in two of the four runs; it can be listed from WY's fourth labeled run.

# edjobs 0.73.0

* **HE faculty category fixes** (`classify_he_faculty_category()`), from the University of Montana's Interfolio faculty
  titles (MT, 2026-11-21), 6 of whose 19 were mislabeled:
  * "Clinical" as a faculty rank ("Clinical Assistant Professor, Communication Studies") no longer makes a title
    Health Sciences; the field decides. Clinical instructors, labs and medicine stay Health Sciences.
  * "Speech, Language, Hearing" (not only "speech-language") is Health Sciences, not Humanities.
  * Forestry, forest management and silviculture are Science, ahead of Business's "management"; the biological
    sciences and biological stations are Science, ahead of Health's "biomed".
  * The Wyoming Institute for Disabilities is Health Sciences (an academic unit of UW's College of Health Sciences,
    uwyo.edu/wind), not Education from "disabilit".
* Replayed over every archived title in both states (3,804 HE titles, 141 archives): 15 move, all WY. 14 Wyoming
  Institute for Disabilities titles go from Education to Health Sciences, and "Clinical Assistant Professor -
  Educational Health Center of Wyoming" (UW College of Education's clinic) goes from Health Sciences to Education.
  No MT archived title moves; MT's UM Interfolio titles are first archived 2026-11-23.

# edjobs 0.72.0

* **Coverage calendar: an entity can have more than one source** (`build_coverage_calendar()` /
  `refresh_coverage_calendar()`, new argument `extra_sources`: entity -> the other names it logs under). Montana's
  University of Montana gets its faculty jobs from Interfolio as well as its staff jobs from NEOGOV. An entity is
  healthy only when every one of its sources is, so a failed Interfolio scrape leaves those postings' ends unknown
  (censored) instead of reading them as closed. The row's Status is the first unhealthy one (own source first),
  Source joins the logged names with "; ", N_Rows is their total, and Error the first error. Institutions on its
  board (`shared_boards`: Missoula College, Helena College, UM Western) take the combined status. With no
  `extra_sources`, rows are as before.
* **Posted pay: an amount in millions or billions is not pay** (`extract_posted_pay()`). UM's Flathead Lake
  Biological Station director posting mentions "the $1M Jessie Bierman endowment", which was read as pay of $1. An
  amount followed by M, MM, mil, million, billion or B is now skipped like a bonus or fee, so a salary in the same
  posting is still read. "$45,000 MA degree" and "$18.50 per hour M-F" are unaffected. No archived posting in
  either state has a Pay_Text with such an amount (4,338 archived rows with pay, 2026-11-21), so no committed value
  changes.

# edjobs 0.71.0

* **`dashboard_server_shared()` takes the Districts tab and the map markers** (step 7 slice 3, part 3;
  `R/app_server_districts.R`): the District Summary table and its footnote, the compare cards, the compare salary
  plot, and the map marker observer (hover labels and popups). What differed between the states, their pay and
  budget columns and those columns' source notes, now comes in through a new required argument, `district_spec`:
  * `district_spec()`: the columns, the popup pay lines, the compare plot's bars and y-axis title, the footnote's
    source paragraphs, the poverty paragraph's state sentences, an optional extra footnote paragraph, the table's
    page length, and an optional remark for a vacancy rate reported for two colleges together
    (`Vacancy_Rate_Shared`).
  * `district_column()`: a table column (dollar amount or a low-high range), its header with a year label from a
    column (or the school year before it), and its compare-card row (above Enrollment or below Students / Teacher).
  * `district_popup_line()` and `district_source_note()`: a popup pay line and a footnote source paragraph.
  * `dashboard_server_shared()` checks that every column the spec names is in `combined_map_data`.
* The builders are exported for tests: `district_summary_df()`, `district_summary_footnote()`,
  `district_compare_cards()`, `district_compare_salary_plot()`. `prior_school_year_label()` (from Wyoming's `app.R`).
* Both states' outputs were compared with their old `app.R` code on the committed data: the table data and widget,
  the footnote, the cards and plot (none, four and two districts selected) and every popup and label of the opening
  and a search view are identical. One rule changed: a popup pay line's " &middot; year" is left out when the year
  is missing (it printed "NA"; no row in either state's data has a pay amount without its year).
* `data` now also needs `qcew_school_pay`.

# edjobs 0.70.0

* **One "new this week" rule for K-12, `find_k12_new_postings()`** (step 7 slice 3, part 2; Mike chose rule A in
  its paired form, 2026-11-21): a posting is new when its `Posting_ID` was not in the previous weekly snapshot,
  except an ID change: a new ID taking the place, one for one, of a previous posting with the same title, location
  and district whose ID is gone. Montana counted every new `Posting_ID` (ID churn showed as new: MT 11-03, 159
  postings); Wyoming a new title + location + district (a title edit showed as new: WY 11-13, 5; a second same-title
  opening did not), and its Jobs filter also kept every current posting sharing a new one's title and district
  (198 rows over the archive). Over the archives: MT 889 by ID -> 578, WY 2,371 by its rule -> 2,439.
* `output$k12_jobs` (the K-12 Jobs table) moves into `dashboard_server_shared()`, filtering "new this week" by
  `Posting_ID`. `data` now also needs `k12_new_this_week`, and `combineddata` needs `Posting_ID`.

# edjobs 0.69.0

* **`dashboard_server_shared()` takes the server blocks that differed only by a setting** (step 7 slice 3, part 1;
  `R/app_server_configured.R`): the map's basemaps, legend and opening view (`map_view`, also where "All counties"
  returns), the county zoom, the Institution Summary table (`he_page_length`, and `he_shared_salary_note` for
  Wyoming's `Note` column), the HE timeline slider's opening range, and both slider labels. New arguments
  `map_view` and `he_page_length` are required. `data` now also needs `vacancy_rate_domain`,
  `vacancy_rate_palette` and `WINDOW_WEEKS`.
* `bounded_timeline_value()` and `timeline_history_note()` (from Montana's `app.R`): a slider's opening range bounded
  by the archive's first date, and a note when the archive covers under a year. Wyoming's HE slider now uses them:
  on its data the opening range is the same, and the note is empty.
* The Feedback form's report time takes the state's time zone: `dashboard_server_shared(timezone = )` and
  `feedback_server(timezone = )` (required; both states pass "America/Denver", so the issue text is unchanged).
  `app_feedback.R` named the zone since 0.60.0; `test-no-state-names.R` caught it, but only from source
  (`devtools::test()`): under R CMD check the test skips, which is why CI passed.
* `output$he_new_table` removed: no tab in either app showed it (its `he_new_appointment` filter had no input).

# edjobs 0.68.0

* **`k12_districts_panel()`: the K-12 Districts tab's UI** (step 7 slice 2b, the last tab). Both states' `app.R`
  had the same District Directory and Head-to-Head Comparator; the state passes its text (Openings note, the
  directory's pay/finance/county paragraphs and source, the comparator blurb, the openings source), the comparator's
  districts and opening pair, and its salary chart's card.

# edjobs 0.67.0

* **`home_tab_panel()`: the Home tab's UI** (step 7 slice 2b). Both states' `app.R` had the same KPI cards, switch
  and four "top this week" tables. The state passes its name, its K-12 source line, the refreshed date, the credit
  line and an optional card of its own (`extra`; Montana's K-12 coverage card). The switch label and the two notes on
  what it leaves out move here from both states' `app.R`, where only Home used them.

# edjobs 0.66.0

* **`k12_trends_panel()`: the K-12 Trends tab's UI** (step 7 slice 2b). Both states' `app.R` had the same Current and
  Multi-Year Trends sub-tabs. The state passes `k12nowsum`, `k12sum` and the slider's opening window; Montana also
  turns on its slider label (`slider_label = TRUE`) and passes its note on how postings are counted
  (`counting_note`).

# edjobs 0.65.0

* **`he_colleges_panel()`: the Higher Ed Colleges tab's UI** (step 7 slice 2b). Both states' `app.R` had the same
  Institution Directory and Head-to-Head Comparator; the state passes the comparator's institutions and opening pair,
  and what its directory's Salaries and County columns hold.

# edjobs 0.64.0

* **`he_trends_panel()`: the Higher Ed Trends tab's UI** (step 7 slice 2b). Both states' `app.R` had the same
  Current and Multi-Year Trends sub-tabs; only the timeline slider's opening window differed, so the state passes it
  (`timeline_value`; the default is the last 365 days, Wyoming's). The state also passes `henowsum` and `hesum`.

# edjobs 0.63.0

* **`jobs_tab_panel()`: the K-12 and Higher Ed Jobs tabs' UI** (step 7 slice 2b). Both Jobs tabs were the same
  `nav_panel()` in both states' `app.R`: quick filter, filter status, pay line and table; Higher Ed adds the
  Appointment filter. The state passes the level and its "About the pay columns" note.

# edjobs 0.62.0

* **`map_tab_panel()`: the Map tab's UI** (step 7 slice 2b, second tab). Both states' `app.R` had the same filters
  and map; the state passes its card title (`state_name`), the "About this map" paragraphs before the shared one on
  vacancy rates, what its red "Partial" badge means, the note under the map, and the county choices, `PAY_BANDS`
  and college placement note it already builds. leaflet joins the Suggests. Each state's page HTML is the same as
  before (`ui_parity.R`).

# edjobs 0.61.0

* **`data_tab_panel()`: the Data tab's UI** (package review step 7, slice 2b; Mike, 2026-11-21: the package builds
  each tab and the state passes its text, one tab per PR, Data first). Both states' `app.R` had this `nav_panel()`
  with the same layout and per-state prose. The package keeps the layout and the text both states shared; each
  `app.R` passes its own tiles (`data_tile()`: fields it leaves out take the shared default for that download),
  provenance rows (`data_provenance_row()`, four shared rows by key), table title, intro, headers and class, and its
  citation and repository. Each state's page HTML is the same as before (checked with the workspace's
  `claude-notes/2026-11-21_step7-slice2b-data/ui_parity.R`).
* `download_rows()` and `rows_phrase()`: the row count a download hands out, as " (8,400+ records)", so the Data
  tiles' counts come from the files at app start. The hand-written ones had gone stale: Montana's tiles said 3,200+
  K-12 history records and 3,700+ weekly observations for downloads of 8,401 and 2,891 rows; Wyoming's said 76,000+
  K-12 and 29,000+ higher ed records for 13,513 and 18,532.

# edjobs 0.60.0

* **`dashboard_server_shared()`: the dashboard server code both states share** (package review step 7, slice 1;
  Mike's choice A, 2026-11-20: one package server function with state hooks). It holds the 101 server blocks that
  were identical in both states' `app.R` (90) or differed only by the state's name (11): the Home KPIs and tables,
  the map filters, the Jobs tables, Trends, both Listing Duration tabs, Higher Ed Jobs, most of Higher Ed Colleges,
  the downloads and the Feedback form. Generated from Montana's `app.R` (script in the workspace's
  `claude-notes/2026-11-21_step7-slice1/`): calls into other packages are written `pkg::fn()`, the download file
  names take `state_name`, and the 27 app-level objects it reads come in as `data`
  (`dashboard_server_data_names()`). The 14 blocks that differ by state (district pay and finance columns, the map
  center, the timeline labels, WY's WDE staff download, and `outputOptions()` on the state's map) stay in each
  `app.R` and read 7 of the reactives it returns.
* The UI helpers `spells_footnote()`, `kpi_value_box()`, `dash_card()`, `help_popover()`, `info_popover()`,
  `download_tile()` and the Feedback form (`feedback_nav_item()`, `feedback_server()`; was each app's `feedback.R`,
  identical in both) move here (phase 6's slice 3; unchanged but for `pkg::fn()` calls and `\u` escapes for
  non-ASCII characters in strings). shiny, bslib, DT, plotly, ggplot2, shinyWidgets, grid, curl and codetools
  are Suggests (Mike, 11-17 "B"): the apps load them already, and jobs that install edjobs without drawing a
  page (auto-fix, Copilot setup) don't need them. The Feedback tests moved here.
* `k12_spells_panel()` and `he_spells_panel()`: the two Listing Duration tabs' UI, identical in both states' `app.R`
  (step 7 slice 2a; generated the same way, `make_ui_spells.R`). shinycssloaders joins the Suggests.
* `extract_posted_pay()` splits an amount run into the next number after its cents. Carbon County SD 1 (WY) posts
  "Hourly Rate: $18.85-$23.8512 month work year"; it was read as $23.851 a month and blanked as implausible every
  run since 11-11. Now $18.85-$23.85 an hour. Replayed on all 669 distinct archived pay snippets in both states: this
  is the only one that changes (and the only 4+ decimal amount in either state's archives).

# edjobs 0.59.0

* **`.github/workflows/weekly-run.yml`: the states' weekly data refresh as one reusable workflow** (package review
  step 6, second half). Both states' `weekly-scrape.yml` had the same 37 steps in the same order and differed only in
  state data (the app folder, the Rmd, one extra package, whether the pipeline gets `GEMINI_API_KEY`, the state's own
  check, its commit files), which are now inputs; each state keeps a short caller with its cron, `concurrency`,
  `permissions` and secrets. Secrets are passed one by one (GitHub documents `secrets: inherit` for organizations
  only), and `AUTOFIX_ENGINE` and the time zone are inputs. The state's own checks run in one step, each even if one
  before it crashed, and a crash is named in the drift issue. No R code changed. Montana's test dispatch on a branch
  (run 44675428576) gave the same step outcomes as its 11-19 run and a commit dated in Mountain time.

# edjobs 0.58.0

* **A salary value range can be per unit of another column.** `salary_checks(bounds = )` takes optional `per` (divide
  `column` by this column; rows without a positive value are skipped) and `unless` (skip rows with a value in this
  column, so a dollar range covers only what a `per` range can't). Montana's general-fund floor of $500k, set when its
  smallest of 32 districts spent $2.1M, flagged 13 real districts of 4-46 students every week since the 11-10 registry
  growth; per enrolled student ($3k-$60k) it flags none in any committed version and catches a misread digit at any
  district size. Report amounts are whole dollars with commas ("$5e+05" and "$211,032.2" before).

# edjobs 0.57.0

* **`salary_drift_step()`: the weekly salary-source check, with coverage against last run's committed file** (package
  review step 6, slice 7). The states' `check_salary_drift.R` compared each source with a count typed into the
  script, and the counts had gone stale as the registries grew: Montana expected 32 districts with CCD and OPI
  finance figures against 201 in the file, and 25-27 with DLI's against 149; Wyoming counted WSBA's rows (57 >= 48)
  with 10 districts lacking a base salary. Each source in `state_config(salary_checks = salary_checks(...))` is now
  compared with the same file in git's HEAD (`committed_salary_file()`, or the folder `EDJOBS_SALARY_BASELINE` names
  for a rehearsal copy without `.git`), and a drop names the districts or colleges that lost a value
  (`compare_salary_coverage()`). No per-state gap lists to keep. Replayed on every committed version of both states'
  salary maps (75 commits): no false flags. A drop is flagged once: after that run's commit it is the baseline. The
  value bounds, year-over-year outliers and reference-table status are unchanged and configured per state; a state's
  own check (Wyoming's Sheridan/Gillette split watch) is the `extra` hook.

# edjobs 0.56.0

* **A drift corroboration with no LLM reading no longer drops a source from the report.** `llm_titles_from_page_text()`
  returned `character(0)` both when the model read the page and found nothing and when no reading happened (no
  `GEMINI_API_KEY`, a blank page, a failed or quota-limited call, a count the guardrails reject), and
  `combine_verdict_with_llm()` turned every such "inconclusive" page into "looks_genuinely_empty" ("an LLM read no
  postings off the live page either"), which the drift report leaves out. A Gemini outage on a run day would have
  hidden every inconclusive source, and with no key the step was not the no-op it is documented as. It now returns
  NULL when no reading happened, and `combine_verdict_with_llm()` leaves the verdict as it was. A real empty reading
  still downgrades. (MT's 11-19 run had one such note, University of Providence; which case it was can't be told
  from the log.)

# edjobs 0.55.0

* **The drift corroboration as a function (2026-11-17 package review, step 6, slice 6).** `corroborate_drift_step()`
  replaces the states' `corroborate_drift.R`: each flagged source's live page rendered and scored, the LLM title read
  when `GEMINI_API_KEY` is set, the statewide-feed override, `/tmp/drift_results.csv` and the drift report. What
  differed by state is `state_config()` data: the app folder, `k12_source_names`, the feed, `direct_registry`, and
  two new fields, `canonical_source_name` (Wyoming's registry links are keyed by raw spellings the drift check
  corrects) and `drift_intro` (the report's opening text). The page renderer can be passed in (`render =`).

# edjobs 0.54.0

* **The auto-fix issue step as a function (2026-11-17 package review, step 6, slice 5).** `file_autofix_issues_step()`
  replaces the states' `file_autofix_issues.R`, which differed only in comments and in the scraper files they sourced
  (the state sources them before the call; `resolve_scraper_call()` needs them). The unused registry read is gone.
  Parity: five scenarios per state (Claude dispatch; Copilot assignment and its PR; an edjobs companion issue;
  escalation to Claude; Copilot refusing; recovery closes with the companion; a confirmed_broken comment; no results
  file; the cap) through a fake `gh` that logs every call: the old script and the function make identical calls,
  bodies and tokens, and print the same lines.

# edjobs 0.53.0

* **The Census check and the auto-fix PR's live check as functions (2026-11-17 package review, step 6, slice 4).**
  `check_census_step()` replaces the states' `check_census_drift.R`, and `live_check_autofix_step()` their
  `live_check_autofix.R` (the state sources its scraper files first; `gh` and the browser session can be stubbed).
* **The Census coverage check's expected counts come from the files.** The scripts hard-coded them, and they had gone
  stale as the registries grew: Montana expected 19 counties and SAIPE for 32 districts against 56 and 201 in
  `salarymap2.csv` (2026-11-19), and Wyoming 48 districts against 57, so a source could lose most of its coverage
  before the check fired. Now every county in `salarymap2.csv` / `salarymap.csv` should have ACS context and every
  district a SAIPE rate, except `state_config(saipe_gaps = )` (new: districts SAIPE has no rate for by design). A
  flagged SAIPE count lists the districts missing one. On both states' committed data the output is unchanged
  (healthy); on a copy with two SAIPE rates blanked, the old Montana script passed and the new check flags both.

# edjobs 0.52.0

* **The pre-flight canary and the rebuild-parity report as functions (2026-11-17 package review, step 6, slice 3).**
  `canary_step()` / `run_canaries()` / `check_endpoint()` and the validators (`validate_urban_ipeds()`,
  `validate_urban_ccd()`, `validate_census()`, `validate_feed_page()`) replace the states' `canary_api_check.R`;
  the FIPS code and feed come from `state_config()`, with two optional feed fields: `signature` (words the feed's
  page must show; default its short name and the state's name) and `cainfo` (a CA bundle for a feed server whose
  chain the runner lacks). `report_rebuild_parity(k12, he)` is the compare-and-report half of
  `check_rebuild_parity.R`; the rebuild itself stays state code. The canary's failure message for the feed now reads
  the same in every state ("did not match the OPI page's signature (TeacherSearch / Montana)"); otherwise output is
  the scripts' own.

# edjobs 0.51.0

* **The drift-family checks as functions (2026-11-17 package review, step 6, slice 2):** `check_drift_step()`,
  `check_pay_coverage_step()` and `check_title_quality_step()`, the states' `check_drift.R`, `check_pay_coverage.R`
  and `check_title_quality.R`. What differed between the states is now `state_config()` data:
  `k12_source_names` (how a K-12 row's source is named: Montana collapses its statewide feed's rows into one source
  and leaves out archives from before `Posting_Source`, Wyoming canonicalizes district names; NULL uses `District`;
  `state_k12_source_names()` applies it), `drift_min_mean` (the drift floor, default 3) and `direct_registry` (the
  registry the feed section counts). The title-quality script's `montana <- app == "Mt_Ed_Jobs"` branch is gone. On
  both states' committed data and archives each function prints and writes exactly what the script did.

# edjobs 0.50.0

* **The weekly run's checks as functions (2026-11-17 package review, step 6, slice 1).** Four `.github/scripts`
  that were the same in both states apart from the app folder: `check_run_row_counts()` (the sanity check: stop when
  K-12 or college rows fell by more than half), `check_app_schemas(csv_schemas, xlsx_schemas)` (the blocking schema
  check), `run_expectations_step()` and `render_with_stack(rmd)`. The app folder comes from `state_config()`. Output
  and failure messages are the scripts' own: run on both states' committed data, each prints exactly what the
  script printed (and writes the same expectations table and drift-report section).

# edjobs 0.49.0

* `refresh_file_columns(then = , relationship = )`: a step after the join, before the write (`add_saipe_range()`, a
  source label), and the join's `relationship` ("many-to-one"). Needed for MT's K-12 SAIPE, district finance and
  free/reduced lunch blocks (step 5, slice 3); a test replays the SAIPE block byte for byte. No change without them.

# edjobs 0.48.0

* **Pipeline stages, slice 2 (review step 5).** `refresh_file_columns(file, source_name, fetch, expected_cols, by)`:
  the fetch-then-swap-columns step most context chunks repeat. The fetch runs through `safe_scrape()`; on rows, the
  file's `replace` columns (the fetch's own, by default) are dropped and the new ones joined by `by`; on a failure the
  file is left alone. First uses: IPEDS enrollment and its 5-year trend, FSA Pell share (both states' HE chunks).
  `refresh_county_context()` is now one call to it (same output; slice 1's byte-for-byte tests still pass).

# edjobs 0.47.0

* **Pipeline stages, slice 1 (2026-11-17 package review, step 5).** The chunks both weekly Rmds wrote out the same
  way, as functions taking the state's config: `refresh_county_context(file, source_name)` (the Census ACS county
  context into salarymap2.csv or salarymap.csv; a failed fetch leaves the file untouched; returns the context for
  later joins) and `refresh_source_record_links()` (CCD/IPEDS links, last). `join_county_context()` and
  `COUNTY_CONTEXT_COLUMNS` are the pure part. `state_config(county_suffix = )`: what Census county names end with
  that the state's files leave off (MT ", Montana"; NULL keeps Census's name). Tests check each stage writes byte
  for byte what the chunk it replaces wrote.

# edjobs 0.46.0

* **Package-held scraper specs (2026-11-17 package review, step 4).** `default_scraper_specs()`: one `scraper_spec()`
  for each platform this package scrapes (AppliTrack, SchoolSpring, TedK12, RedRoverK12, CyberSchool,
  CyberSchoolText, GoogleDoc, Apptegy, ApptegyPageBuilder, GoogleSites, Finalsite, WordPress, Edlio, Joomla,
  PeopleAdmin, Neogov), reading the shared registry schema. A state passes `scraper_specs(...)` to
  `scraper_registry(specs = )`, naming only its own scrapers and any default it replaces (`NULL` removes one), so a
  district on a known platform is one registry row. `registry_text(col)`: a registry column as text, NA when blank
  (the list rules, City). `scraper_registry()` now stops on a platform with two specs (`c()` of two spec lists
  kept both and the lookup silently took the first). The toy state uses the defaults for AppliTrack, SchoolSpring
  and TedK12. Dispatch parity: MT 224 of 224 sources resolve to the same call; WY 59 of 61, and the other two
  (Edlio) add `skip_section = NA`, the function's own default. These specs drive the live check, the repro script
  and the auto-fix issue, not the weekly pipelines.

# edjobs 0.45.0

* **A toy state (`inst/toystate/`, `test-toy-state.R`; 2026-11-17 package review, step 3).** Toyland: four made-up
  districts, one each on AppliTrack, SchoolSpring, TedK12 and Apptegy, run end to end as a third state would run it:
  dispatch from its registry and `state_config()`, archive, `build_k12_combinedclean()`, teacher rows, totals and the
  accumulated files, two runs and a same-day re-run, then its own run expectations. HTTP comes from real captured
  fixtures (`httr2::local_mocked_responses()`), Apptegy from a stand-in browser session; it sees only the package's
  exports. Its README lists what a new state still writes as code: `toy_raw_rows()` (each fetcher's own columns to
  one raw row), `toy_posting_identity()` (the fallback id), `toy_k12_run()` (the stages), `toy_registry()`; the test
  fails when that list changes. Not yet in it: colleges, a statewide feed, spells, federal context, the app.
* `state_config(oews_areas = )`: a state's own BLS OEWS area rows, added to the package's
  `oews_area_definitions.csv` by `oews_area_definitions()`. Found by the toy state: `build_k12_combinedclean()`
  stopped for any state the package's CSV didn't list, so a new state had to change the package. MT and WY are
  unchanged (their rows are in the package; NULL adds nothing).

# edjobs 0.44.0

Hardening release from the 2026-11-17 package review (findings 4, 5 and 7; `claude-notes/2026-11-17_edjobs-package-review.md`).
No change to what the pipelines produce for MT or WY, except that Apptegy-style title lines with another state's
address are now dropped as addresses too.

* **Internal helpers (finding 4).** 170 exports that nothing outside the package names are now internal
  (`@keywords internal`, or only `@export` dropped where the name shares another function's help page; still
  documented, reachable as `edjobs:::name`): 0.43.0's 425 exports -> 256 (with the new `state_timezone()`). Searched: every
  tracked R, Rmd, YAML and shell file in both state repos (and MT's open `home-job-types` branch), the toolkit, the
  wayback repo, this package's workflows and `inst/`, and the states' CSV/JSON registries. `scraper_calls()` and
  `oews_area_definitions()` stay exported (the vignette uses them).
  **State change needed with the pin:** `scripts/reclassify_committed_data.R` compares the installed package with a
  checkout through `getExportedValue()`, which fails on an internal name; read `asNamespace("edjobs")` instead.
* **No state names in package code (finding 5).** New test `test-no-state-names.R` reads every string constant in
  `R/` (comments excluded) for a state name, a capitalized abbreviation, a statewide feed name or a US time zone;
  the stored `opi:` / `wsba:` presence key prefixes are the listed exceptions (renaming them would split the
  committed stretches). To pass it:
  - `state_config(timezone = )` and `state_timezone()` (new): `presence_today()` and the JSON-LD date reader default
    to the state's time zone instead of "America/Denver". **State change needed with the pin:** add
    `timezone = "America/Denver"` to each state's `state_config()`; without it `presence_today()` and NEOGOV's
    posting dates stop with "No state time zone set".
  - The Apptegy title filter's `\b(mt|montana) [0-9]{5}\b` is built from R's list of states (`US_STATE_ZIP_RX`).
    Every fixture line (11,238) and archived K-12 title (7,957, both states): 11 more lines dropped, all WY address
    lines ("Rawlins, WY 82301"); no title changes.
  - The presence README names "the state's `feed`" instead of MT's OPI and WY's WSBA.
* **Front matter (finding 7).** DESCRIPTION's Title and Description describe the package as it is; the README's
  file table lists all 38 files and its install line reads the state's `EDJOBS_VERSION`. Not changed: `Depends: R
  (>= 4.5.0)` (no older R has been tested) and `_pkgdown.yml` (needs a site URL; whether to publish a site is open).

# edjobs 0.43.0

The two postings that left MT's `k12_pay_has_unit` run expectation at 2 after 0.42.0 (both state their unit;
`claude-notes/2026-11-19_unitless-pay-browning-townsend.md`):

* `extract_posted_pay()` looks past a semicolon for pay words: "Salary: Hourly rate per Classified Salary Schedule,
  Lane 3/Step 0; $21.16" (Browning bus driver) is hourly. Bonus/fee words before a semicolon still don't veto the
  amount ("Hiring bonus available; $18/hour"). Replayed over every archived `Pay_Text` in both states (1,044
  distinct texts): only that posting changes (unit NA -> "hour").
* `continue_wrapped_pay()` (new): an Apptegy title line that ends partway through a pay range ("Custodian/Light
  Maintenance (immediate opening) - $13.52 -", with "$13.82/hour DOE." on the next line, Townsend) reads its pay
  from the line plus the next one, so the range keeps its high end and unit ($13.52-$13.82/hour). The title, its
  line, deadline and link matching are unchanged. The only such snippet in either state's archives.

# edjobs 0.42.0

* `extract_posted_pay()` reads a full or half day written before the amount as a day rate ("Full day/$100 and 1/2
  day/$50", Melstone 2026-11-17; MT's `k12_pay_has_unit` run expectation failed on it). Replayed over every archived
  `Pay_Text` in both states (1,044 distinct texts): only that posting changes (unit NA -> "day").
* `write_csv_keep_quoting()` and `csv_quoted_columns()` (new): write a data frame with the quoting an existing CSV
  file uses, so a file read with `colClasses = "character"` and written back changes only its changed rows. For the
  states' `reclassify_committed_data.R`, whose `write.csv()` quoted every date and number (MT PR 66 was patched by
  hand). Round-trip of the 9 files that script writes, both states: 18 of 18 byte-identical (plain `write.csv()`:
  14 of 18 differ).

# edjobs 0.41.0

* `classify_work_schedule()` (new): why a posting is clearly not a regular full-time job ("substitute", "extra
  duty", "part-time", "student job", "temporary or seasonal"), or `NA` when nothing marks it, for the Home page's
  job-type tables (Jobs_Dash_repos claude-notes `2026-11-17_home-job-types-plan.md`, piece A). Replayed over every
  archived title in both states (`2026-11-18_not-full-time/`). Open postings not marked: MT K-12 855 of 1,374,
  WY K-12 341 of 729; college (latest run) MT 256 of 380, WY 227 of 460. Applicant pools and a stipend pay unit
  are not reasons (pool titles say nothing about the schedule; `\bpool\b` also names swimming-pool jobs).
* `jobtype_run_totals()` (new): open postings per run by job type, all and not marked, for the new
  `k12_jobtype_weekly_totals.csv` / `he_jobtype_weekly_totals.csv` (plan piece B); one call for the pipeline and
  the archive rebuilds. Counts rows, or distinct `id_col` values (MT K-12 counts `Posting_ID`).
* `posting_run_totals()` (new): the same per-run `n` and `n_not_marked`, grouped by any column (district,
  institution), so the Home page's top district/college sparklines count on the same basis as their tables
  (`2026-11-18_sparkline-basis/PLAN.md`). `jobtype_run_totals()` is now this grouped by the type.
* `man/apptegy_passed_deadline.Rd` regenerated (0.40.0's roxygen change had not been written to it).

# edjobs 0.40.0

Classifier and pay fixes from the 2026-11-17 full review. Each was replayed over every archived title or pay
text in both states; every move listed is intended.

* Posted pay (bug 3): benefit words belong to their own amount; "K" and ".000" thousands; hourly "up to" ranges.
  1,007 archived texts with a $: 4 lost salaries recovered (Shelby, Cottonwood, Plevna, Hobson), nothing else moves.
* `PART_FTE_RX`: ".5 FTE", "0.50 FTE", "0.75 FTE" make a part-time teacher (3 archived titles).
* K-12 subjects (bug 10): school and place names (Woods Learning Center, Cheyenne East) don't pick a subject;
  "Second Language" isn't Elementary; Title I + math is Mathematics. 16 of 7,900 archived titles move.
* `classify_he_appointment()` (bug 9): "Part-time" makes an adjunct only beside a faculty word. Committed data:
  adjunct/part-time faculty MT 33 -> 28, WY 120 -> 102 (staff such as cooks and bus drivers leave the bucket).
* College job types (bug 11): chief officers -> Administration; campus police and security officers -> Support
  Services; pharmacy technicians -> Healthcare; library technicians/assistants/associates -> Support Services.
  24 archived college titles move.
* `apptegy_passed_deadline()` (item 4): "open until filled" postings, and first-review, priority or screening
  dates, are never a passed deadline.

# edjobs 0.39.0

Twice-weekly runs (2026-11-17): every history window and threshold that counted runs or files where weeks were
meant now counts days or ISO weeks, so it means the same with two full runs a week. On weekly runs each gives the
same result as before, except where an archive already holds two runs in one week (a re-run), which now count as
one week.

* `week_start()` (the Monday of a date's ISO week) and `last_run_each_week()` (each week's last run, from dates or
  dated file names).
* `build_historical_counts()` reads each week's last run, so `n_weeks` stays weeks and `mean_count` a weekly
  average. Callers of `flag_pay_coverage_drop()` and `flag_other_share_jump()` pass one history entry per week
  through `last_run_each_week()`.
* `recent_archive_files(days = 56)`: dated archives from the last `days` days; `recent_source_titles()` takes
  `days = 56` instead of the last 8 files.
* Frozen boards are counted in ISO weeks: `FROZEN_MIN_WEEKS` (12) replaces `FROZEN_MIN_RUNS`;
  `frozen_board_runs(min_weeks = )` adds a `Weeks` column and filters on it; `build_posting_spells(frozen_min_weeks
  = )`, and the spells column `Frozen_Weeks` replaces `Frozen_Runs`. The drift report's "for N weeks" prints weeks.
* Posting pages are re-checked for `POSTING_STATUS_RECHECK_DAYS` (28) days after the first check, replacing
  `POSTING_STATUS_MAX_CHECKS` (4); `posting_status_rechecks(run_date = )`.

# edjobs 0.38.0

Fixes from the 2026-11-17 full review (workspace `claude-notes/2026-11-17_edjobs-full-review.md`), each with a test.

* **Posting spells split at gaps, on the evidence** (Mike, 2026-11-17): `split_posting_gaps()`, run between
  `bridge_posting_ids()` and `use_earliest_posted_date()`. A title-identified posting missing for runs while its own
  board answered was one spell across the gap, usually two listings. Same posted date on both sides: one spell; a
  later posted date: split, the earlier piece ends; no date: split, the earlier piece censored ("censored: back
  after a gap"). Stable IDs never split. WY's archives: K-12 median 26.5 days (unchanged), college 59.5 -> 52.5;
  measured in the workspace's `claude-notes/2026-11-17_spells-gaps/`. Each state's `scripts/build_posting_spells.R`
  adds the call when it pins 0.38.0.
* `match_job_query()`: what a visitor types is literal text; "(" no longer breaks the map search.
* `validate_and_pad_schema()` and `build_k12_combinedclean()` pad missing columns on a zero-row frame.
* A 200 page with no HTML is a failed fetch in every family reader (Google Sites, Finalsite, WordPress, CyberSchool,
  as Edlio already did; shared `stop_if_no_html()`), so an outage is logged "error", not "empty".
* `fetch_peopleadmin_atom()`: a posting page with no HTML blanks only that posting's pay and dates.
* `parse_llm_extracted_postings()`: a model date like "March 20, 2023" is read instead of throwing.
* `attach_scrape_log_errors()`: a source matches its exact name or the name behind a platform prefix, not a
  substring ("... District 1" no longer takes "... District 14"'s error).
* `summarize_central_safety_net()`: the feed total comes from the feed's own log row (exact label, latest).
* Federal year searches (IPEDS staff and instructional salaries, the college directory, QCEW, ACS, SAIPE): only a
  year that isn't published yet (a 404, or no rows) moves the search back; a 5xx or timeout on the newest year now
  propagates, so the pipeline keeps last run's file and logs the failure instead of shipping an older year
  (`try_federal_year()`; each API's answer for 2027 checked 2026-11-17).
* `reference_table_problem()`: a refresh whose newest `year_col` is older than the current file's is rejected.
* `googledoc_preview_text()`: reads each value as a JSON string, so an escaped quote no longer cuts off the rest
  of the document and every escape (`\u0026`, `\"`) is decoded. Victor's preview reads identically.
* College places: a "Town, ST" title marker or page sentence counts only for the state being placed
  (`place_state_rx()`, from `place_he_postings(state_abbrev = )` or the state config), not MT/WY in either state; a
  third state's markers now read. Every archived MT and WY college title gives the same markers as before.
* Smaller: `merge_posting_status()` merges by column name; `parse_redrover_json()` reads a response whose every
  location is null; `safe_scrape()` logs a scraper that returns something other than a data frame as an error;
  `nces_district_url()` restores the leading zero a numeric LEAID loses (FIPS 01-09 states).

# edjobs 0.37.0

Package phase 6, slice 2: six more dashboard app helpers that both states' `app.R` defined identically but that read
an app global. The global becomes an argument; where both states set it to the same value, that value is the default.

* `validate_and_pad_schema(on_missing = )`: the apps pass a function that adds the message to their
  `DATA_LOAD_ISSUES` (the app copy assigned that global itself). Default: a warning.
* `in_pay_band(bands = )`: the state's `PAY_BANDS` (they differ by state).
* `dictionary_columns_help(dictionary = )` and `footer_retrieved(retrieved = )`: the app's data dictionary and
  `source_retrieved_dates.csv`.
* `relabel_spell_status(labels = )` and `map_marker_radius(min_radius = , max_radius = )`: defaults are both
  states' values ("Closed / Filled" shown as "No longer listed"; 6 and 24 px).

# edjobs 0.36.0

Package phase 6, slice 1: the dashboard apps' shared helpers. 22 functions both states' `app.R` defined identically
(measured in Jobs_Dash_repos claude-notes/2026-11-16_phase6/) move here with their code as it was; on both states'
committed data the package versions return identical output to the app copies (64 checks, 0 differences).

* `app_helpers.R`: `classify_he_appointment()`, `summarize_he_faculty_postings()`, `format_posted_or_listed_date()`,
  `fill_first_seen()`, `format_poverty_range()`, `format_moe_dollars()`, `format_moe_points()`,
  `indistinct_from_zero()`, `county_moe_summary()`, `format_posted_pay()`, `format_bls_estimate()`,
  `format_pay_estimate()`, `posting_pay_value()`, `make_sparkline_svg()`, `make_sparkline_svg_light()`,
  `build_current_trends_table()`, `latest_snapshot_per_week()`, `compute_wow_delta()`, `find_biggest_mover()`,
  `he_map_name()`, `match_job_query()`, `compute_vacancy_rate_domain()`.
* `fill_first_seen(lookup = )` is now required (the app's default was its own global table). The apps' copy of
  `first_seen_key()` is retired: it was already here.
* New Imports: htmltools, scales, tidyr (all already in the apps' deploy manifests).

# edjobs 0.35.0

A link to each district's and college's own page at its source (Mike 2026-11-16: "each row in each data set could
have a url link to its source whenever possible"; measured in Jobs_Dash_repos
claude-notes/2026-11-16_source-links-per-row.md). The posting files already link every posting.

* `nces_district_url()`: NCES CCD district page from a 7-digit `NCES_LEAID`.
* `college_navigator_url()`: IPEDS College Navigator page from a 6-digit `IPEDS_UNITID`.
* `add_source_record_links()`: adds `CCD_Link` / `IPEDS_Link` right after the id column; NA where the id is missing.
  Both NCES pages show NCES's newest year, which can be newer than the file's own year columns.

# edjobs 0.34.0

College postings at outreach sites and field offices, stage 2 (Mike 2026-11-16: "yes, build it"; measured on 360
live PeopleAdmin pages and MT's archives in claude-notes/2026-11-16_college-campus-locations.md, "Stage 2 measured").
Boards whose Location is a department (MSU's) or a fixed campus label (WY's four PeopleAdmin colleges) can now place
a posting from what the posting itself says.

* `place_he_postings(campus_departments = )`: an institution's Location value -> town (MT: MSU's research centers).
  The function now also reads the title's markers and the page's places, and a posting naming several towns stays at
  the main campus (`Place_Basis` "no_town"). The output columns are unchanged; `Page_Places` is dropped.
* `title_place_names()`: `*Havre, MT*`, `(Conrad, MT)`, `(Rock Springs Campus)`.
* `peopleadmin_page_places()`: only explicit phrases ("This position is located in <Town>, MT", "The Extension
  office is located in <Town>", "at the <Town> Campus|Center", "main campus"), never a bare town name.
* `fetch_peopleadmin_atom()` adds `Page_Places` from the pages it already reads for pay and dates (no new requests).

# edjobs 0.33.0

IPEDS faculty salary: the average over full-time instructional staff on 9- to 12-month contracts (Mike
2026-11-16), from `ipeds_avg_salary_9to12()`, for `Faculty_Avg_Salary`, `Faculty_Avg_Salary_Professor` and the
salary trend. The contract_length 99 "Total" row it replaces counts staff on contracts under 9 months, whose salaries
IPEDS doesn't collect, so it divided the others' pay by too many people: Blackfeet CC 2024 $25,621 -> $54,317 (28 of
53 under 9 months), University of Montana $93,938 -> $95,013 (5 of 442); the other 27 MT/WY colleges are unchanged.
`Faculty_Count` stays the Total row's count (all full-time instructional staff).

# edjobs 0.32.0

College postings at branch campuses and outreach sites (Mike 2026-11-16: "we need the locations to be accurate on
the map"; measured on both states' archives in claude-notes/2026-11-16_college-campus-locations.md).

* `place_he_postings(postings, institutions, places, state_abbrev)`: adds `Campus_Town`, `Campus_County`,
  `Campus_Latitude`, `Campus_Longitude` and `Place_Basis` ("main", "other_town", "out_of_state", "no_town"). A
  posting is placed at another town only when its Location writes a town in the state other than the institution's
  main campus town (the HE registry's new `Town` column); anything else stays at the main campus.
* `location_town()`: the town a Location writes (the whole value, before ", <ST>", after "US-<ST>-", either side of
  " - "); never a word inside other text, and never a name two places in the state share.
* `location_out_of_state()`, `read_state_places()` (a state's `places.csv`: every Census place, its internal point
  and county). New import: datasets (`state.abb`).
* `HE_PLACE_COLUMNS`: the columns `place_he_postings()` adds, for leaving them out of accumulated histories
  (facultydata.csv) the way the pay columns are.

# edjobs 0.31.0

One registry schema for both states (plan 2b gap 2; Mike 2026-11-16).

* `scraper_spec(fixture_prefix = )`: for fixtures named `<prefix>_<district>...` when the prefix isn't the
  lower-cased platform name. WY's own-fetcher platforms take CamelCase names (`EducationalNetworks`,
  `GoogleSitesBespoke`, ...) while their fixtures keep their names. `resolve_scraper_call()` returns it and
  `fixtures_named_for_source()` uses it.
* The auto-fix issue's new-fixture name (`autofix$fixture_example`'s `{platform}`) is that prefix too, else the
  lower-cased platform, so it names files the lookup finds (WY's `Apptegy` rows: `apptegy_<district>_...`).

# edjobs 0.30.0

Phase 5 close-out: the last pipeline helpers both states defined.

* `standardize_date()`: the posted-date parser from both states' pipeline Rmd (same code in both). New import:
  lubridate.
* `archive_k12_salary_snapshot(salarymap2, history_path, columns)` and `missing_k12_salary_snapshot_rows()`: the
  K-12 salary history, one row per district per salary year, with the state's salary `columns`. Takes MT's rule
  (append any district/year pair the archive lacks, which also repairs a partly written year); WY's rule appended
  only a new year. Measured 2026-11-16 on WY's committed files: 0 rows differ (48 of 48 districts archived).
  `needs_k12_salary_archive_update()` (WY's year check) is retired, not moved.

# edjobs 0.29.0

A retrieval date for every outside data source (Mike, 2026-11-16: BLS asks citations to give the date data were
accessed; show one for every source).

* `record_source_retrieved()`, `read_source_retrieved()`, `source_retrieved_path()`, `source_retrieved_label()`:
  one row per source in the app folder's `source_retrieved_dates.csv` (Source, Retrieved), and the footer text.
* `safe_scrape()` (with `app_dir`) and `write_reference_file()` take an optional `retrieved_source`: a kept,
  non-empty result records today. A failed, empty or rejected refresh keeps the earlier date, since the page still
  shows that data.
* `refresh_oews_wages()` passes it through only when it downloads a new year; "already on file" keeps the date of
  the download that produced the file.

# edjobs 0.28.0

Margins of error for the ACS county context (Mike's decision 2026-11-16, option B).

* `parse_census_income_rent_population()` adds Median_Household_Income_MOE and Median_Gross_Rent_MOE (Census's 90%
  MOEs, B19013_001M / B25064_001M); `parse_census_mining_employment_share()` adds Mining_Employment_Share_MOE from
  the new `acs_proportion_moe()` (ACS handbook 2020 formula (6), with its plus-sign fallback). The fetchers request
  the `_M` variables; an estimates-only response gives NA MOEs.
* No CV tiers: a figure whose MOE is at least its estimate is "not distinguishable from zero" (Census's CV > 0.61
  line). On 2024 data that is 19 of Montana's 56 county mining shares and nothing else in either state. County
  population totals are controlled to the population estimates, so the population change has no MOE.

# edjobs 0.27.0

Census's error band beside SAIPE child poverty (Mike's decision 2026-11-15, option A).

* `fetch_saipe_by_leaid()` also reads each district's total population (`SAEPOVALL_PT`) as `SAIPE_Population`;
  `parse_census_saipe_child_poverty()` and `surrounding_district_poverty()` carry it, a pair taking the larger
  district's (`pool_saipe_population()`).
* `SAIPE_RELATIVE_ERROR`, `saipe_relative_error()` and `add_saipe_range()`: Census publishes no margin of error for
  one district, only median relative errors by district size, "an approximate upper bound"; the approximate 90% range
  is rate x (1 -/+ 1.645 x CV) per Census's own rule, floored at 0 and capped at 1 (Child_Poverty_Low / _High).

# edjobs 0.26.0

Package phase 5, second slice: CCD staffing and SAIPE child poverty move from both states, matched by NCES id.

* New `R/ccd.R`: `fetch_ccd_teacher_fte(district_ids)` / `parse_ccd_teacher_fte()` (a district's LEAIDs summed),
  `find_latest_ccd_directory_year()`, and the functions both states already shared (free/reduced-price lunch share,
  school-level staffing, `geocode_school_district()`).
* New `R/saipe.R`: `fetch_saipe_by_leaid()` (every SAIPE district with its rate and both counts),
  `fetch_census_saipe_child_poverty(district_ids)`, `pool_child_poverty()` and `surrounding_district_poverty()`.
* `district_ids` replaces the states' name matching (MT's hand-written pairs, WY's name rewrites). On the 2024 data
  the figures are the same by id as by name for every district in both states.
* **Combined districts pool the counts** (Mike's decision 2026-11-15): a district made of an elementary and a high
  school district gets children in poverty / relevant children summed over both (the combined area's share),
  instead of MT's equal average of the two rates, which weighted the high school grades the same as K-8 (Census
  splits school-age children between such districts by grade range: SAIPE "2010 - 2024 Overview of School District
  Estimates"). On 2024 data MT's 90 combined districts move by a
  median 0.4 and at most 2.5 percentage points (Billings 7.5% -> 7.9%); single districts keep SAIPE's published rate.
  `surrounding_district_poverty()` pools a split town's districts the same way.

# edjobs 0.25.0

Package phase 5, first slice: the federal higher-ed and county context fetchers move from both states.

* New `R/ipeds_he.R`: IPEDS instructional staff salaries (`fetch_ipeds_he_salaries()`, `fetch_ipeds_he_salary_trend()`),
  fall enrollment FTE (`fetch_ipeds_he_enrollment()`, `fetch_ipeds_he_enrollment_trend()`), the FSA Pell recipient share
  (`fetch_ipeds_he_pell_share()`) and `find_latest_ipeds_directory_year()`, with their parse functions. Each takes the
  state's `unitid_map` (`unitid`, `Name`, optional `Salary_Note`, carried into the salary output) and `fips`.
* New `R/census_acs.R`: the ACS 5-year county context (`fetch_census_county_context()` and its parts). `county_suffix`
  strips text from Census's county name (MT passes ", Montana"; WY keeps "Albany County, Wyoming").
* New `state_fips()`: the current state config's FIPS code, the default `fips` for these fetchers.
* The states' copies differed only in the FIPS code, the map and the county suffix; on every state fixture the package
  output is identical to the old state functions' (18 comparisons). Tests and fixtures moved with the code.

# edjobs 0.24.0

WY's own-page districts on the CMS families (notes: `claude-notes/2026-11-14_wy-families/`).

* Apptegy: a posting whose own text gives an application deadline that has passed is left out (a candidate can no
  longer apply), with a message naming it. New `apptegy_passed_deadline()`; `fetch_apptegy_postings()` and
  `parse_apptegy_postings()` take `deadline_date` (default today; `NA` keeps every posting). A deadline needs a cue
  word and a full date with its year. Measured on every MT and WY Apptegy page (228 postings, 50 districts): it drops
  one, Weston County SD 7's School Maintenance Technician (closed 2026-10-29); no other page states a deadline
  (`claude-notes/2026-11-14_deadline-check/`).
* The shared title filter: a posting named by its job-description file keeps the job ("Speech Language Pathologist Job
  Description" -> "Speech Language Pathologist", "Job Description - Music Teacher K12" -> "Music Teacher K12"); a
  camel-case file name reads as words ("AssistantBoysSoccerCoach", "SubsMusicTeachingPosition.pdf"). On every cached
  live page (MT and WY, all families) this changes 4 titles: Weston 1's two (same postings, cleaner titles), Washakie
  2's "Music Teacher" (excluded there by a stop rule) and Fromberg's substitute music posting, which the Finalsite
  routine missed (Fromberg's own scraper reads it; with this fix the routine matches it).
* A "Substitute <job> Positions" line with nothing listed under it is a posting, not a section header (WY Sheridan 3's
  "Substitute Custodial Positions"); no other cached page changes.
* A numbered list item on its own line loses its number ("1. Maintenance/Custodial Supervisor", MT's Helena Flats).
  On every cached page, the only other change is Wolf Point read without its rules (2 junk lines fewer).
* `fetch/parse_cyberschool_postings(mode = "text", start, stop, skip_section)`: a CyberSchool page whose list is
  written as text in the item body (MT's Nashua, Frazer, Lavina, Hinsdale) is read with the shared title line filter;
  links come from the body only. Same titles as those districts' old parsers on fixtures and live pages.
* The shared title filter: childcare/daycare, "sciences", business education and world languages are job words; a
  coach's required trainings ("... course", "... certification", "... Clinic") and "are hired pending ..." are not
  titles; an all-caps "... VACANCIES" line is a header; a role line between a contact's name and phone is a contact.
  On every cached page these change only the four CyberSchool text pages above.
* `fetch/parse_googledoc_postings(doc_ids, location, link, start, stop, skip_section)` and `googledoc_preview_text()`:
  job lists kept in published Google Docs (MT's Victor, Superior, Bainville, Creston), read from the plain-text export
  or, for an uploaded file, the preview page; ids from the registry `Slug` (";" between docs). A doc's "updated
  M/D/YYYY" line is each posting's Posted_Date, as Victor's old scraper read it.
* The shared title filter: "Athletics/Coaching" is a header; "Substitutes for the following positions:" over a
  lowercase list is one "Substitutes" posting; "3 Paraprofessional positions" is "Paraprofessional"; "2026-27" alone is
  not a title. No other cached page changes.

# edjobs 0.23.0

Joomla district pages (notes: `claude-notes/2026-11-14_small-families/joomla/`).

* `fetch_joomla_postings()` / `parse_joomla_postings()`: the Edlio reading, on Joomla pages (5 MT districts).
* `district_page_text()`: each block end (table cell, list item, paragraph, div, heading, `<br>`) is a line break, so
  cells no longer run together ("CustodianFull Time Custodial ...", Roberts, Joliet); Joomla module menus and the
  UIkit/YOOtheme navigation, toolbar and footer are chrome. A body with no HTML ("site under maintenance") is an
  error, not zero postings.
* The shared title filter: an all-caps "X NEEDED" / "X WANTED" heading keeps the job ("BUS DRIVER NEEDED" -> "BUS DRIVER"); a
  sentence ending in "are NEEDED." is not cut to a title; lone "Online" link text, free/reduced-lunch headings and
  menus are not titles; "Job Descriptions (* requires a license):" opens a job-description section; "Click here"
  run onto a title is cut.

# edjobs 0.22.0

Edlio district pages (notes: `claude-notes/2026-11-14_small-families/edlio/`).

* `fetch_edlio_postings()` / `parse_edlio_postings()` (same arguments and output as the other page-text routines),
  on `district_page_text()`: the body without navigation, header, footer, sidebars, menus and scripts. Per-posting
  document links as the old scrapers had them.
* The shared title filter, with every earlier measure unchanged: an all-caps line naming no role is a section
  header (Livingston's school names); W-4 / I-9 forms and agreements are not titles; a document's file name reads
  as words without the school year ("Baker_Cook 2026 27" -> "Baker Cook"); cashier and dish(washer) are roles;
  "Position(s)" closes a header.

# edjobs 0.21.0

The fifth CMS-family routine: WordPress district pages (notes: `claude-notes/2026-11-14_wordpress-family/`).

* `fetch_wordpress_postings()` / `parse_wordpress_postings()` (same arguments and output as the Google Sites
  routine): the post/page content (`.entry-content`, else Divi's main area, `main`, `article`, `#content`) without
  navigation, header, footer, sidebars and widgets (`wordpress_page_text()`).
* The shared title filter, with every earlier measure unchanged: handbooks, CBAs, questions, job-duty lines
  ("Prep, cook and deliver breakfast"), "... wage" lines and "School District No. 38" names are not titles; "We are
  hiring X" and "Foundations Hiring for X" give X; "(PDF)" suffixes and "Name, Role" contacts with names like
  McAllister.

# edjobs 0.20.0

The fourth CMS-family routine: Finalsite district pages (notes: `claude-notes/2026-11-14_finalsite-family/`).

* `fetch_finalsite_postings()` / `parse_finalsite_postings()` (same arguments and output as the Google Sites
  routine): Finalsite's page content without the site chrome, tab navigation and hidden copies, element headers
  kept, resource links read by their `data-resource-title` (`finalsite_page_text()`).
* Both page-text routines now keep a title's own link when the title is a link on the page (a posting's document:
  Manhattan's and Hellgate's links as their old scrapers had them; new stable links at Shields Valley, Thompson
  Falls, Lincoln and Big Timber).
* The shared title filter, measured on Finalsite with every earlier measure unchanged: titles marked "Filled" go
  (open = a candidate can apply); closed notices ("We currently have NO ... positions") go; "(opens in new
  window/tab)", "Click Here ...", "(... open until filled)" and trailing "link"/"-" come off a title; a "Job
  Descriptions" section is skipped; a short "... Openings" line naming only a subject is a header; a line that only
  strings other titles together goes; more boilerplate (Load More, job-description field labels, Attn:, document
  file names, "Updated ..."), and "Role: Dr. Name" contacts.

# edjobs 0.19.0

The third CMS-family routine: Google Sites district pages (notes: `claude-notes/2026-11-14_googlesites-family/`).

* `fetch_googlesites_postings(url, location, start, stop, skip_section)` / `parse_googlesites_postings()`: a plain
  request, the page text without the site's menu, header, footer and Google's "Report abuse" footer
  (`googlesites_page_text()`), and the shared title line filter with the same optional per-district rules. Output
  as `parse_apptegy_postings()` (posted pay from each title's line).
* The shared title filter, measured on MT's Google Sites pages and WY's Apptegy pages with MT's Apptegy parity
  unchanged: titles inside a sentence ("... is accepting applications for a SPED Teacher."), unless the sentence
  restates a heading title just above; a long line ending in ":" is a sentence, not a header; "Role: First Last"
  and a bare name beside a contact line are contacts; ".pdf" names, a pay-stating aside and pay after the title
  come off a title; glued "<Word> Positions:" headers are split; single all-caps words and "X, Y, AND Z" lines
  are labels; state-neutral boilerplate (addresses, greetings, document and resource links). On WY's Apptegy
  pages this now matches WY's own parser on Niobrara 1 and Platte 2 and finds Weston 7's two postings it misses.

# edjobs 0.18.0

The second CMS-family routine: Apptegy district sites (notes: `claude-notes/2026-11-14_apptegy-family/`). Mike's
decision (11-13): the shared title line filter wins where it disagrees with a district's old parser; substitute
lines are kept; Shelby stays bespoke.

* `fetch_apptegy_postings(session, url, location, mode, start, stop, skip_section)` /
  `parse_apptegy_postings()`: one routine for the Apptegy district sites, through a chromote session. Mode "text"
  reads the rendered text; "pagebuilder" reads the page-builder JSON for pages whose jobs sit in collapsed
  accordions, buttons or cards. Returns `Title`, `Location`, `Posted_Date` (NA: Apptegy pages give none), `Link`
  and the posted pay columns, read from a title's own line ("Substitute Route Drivers (CDL): $23.00/hour").
* `apptegy_title_lines()`: the shared title line filter (filter_v14 as measured, plus title-keeping fixes found
  in the build's exact-title parity: a "Title - rest" line is cut only when the rest is details, never inside
  parentheses, so "Music - Instrumental" and "Music - Vocal", or "JH Football: Head Coach" and "...: Asst. Coach",
  stay separate postings; a "Job Title:" label is dropped; an all-caps title wrapped onto an "AND ..." line is
  joined; a line naming no role under a header that does takes the header's role, "Track Coach - High School -
  Head"). Optional per-district `start`, `stop` and `skip_section` regexes.
* `decode_apptegy_pagebuilder_nodes()`, `apptegy_html_fragment_to_lines()` (moved from MT) and
  `apptegy_pagebuilder_lines()`; `apptegy_split_line()`.
* Auto-fix evidence for a routine edjobs hosts: `scraper_reads_inner_text()` reads the package's own function when
  the state's scraper files don't define it, and `fixtures_used_by_tests(fetch_fn, test_files, source_name)` keeps
  only the test blocks that name the source when a family's per-district tests do ("parse_apptegy_postings: Lone
  Rock School District"), so the issue hands the agent that district's fixtures, not the whole family's.
* WY's own Apptegy parser is renamed `fetch/parse_wy_apptegy_postings()` in WY's pin-bump change (no output
  change); moving WY's three Apptegy districts onto this routine is a separate, measured decision.

# edjobs 0.17.0

The first CMS-family routine: CyberSchool (IES) district sites (notes: `claude-notes/2026-11-14_cyberschool-family/`;
plan: `2026-11-12_cms-families.md`). Mike, 11-14: grouping the district scrapers by site family is to be done "asap".

* `fetch_cyberschool_postings(url, location)` / `parse_cyberschool_postings()`: one routine for every district on
  IES's CyberSchool CMS, replacing a scraper per district. Reads both generations of the platform: classic
  CyberSchool 2.0 (`.listItem_holder` items with "Posted on" and "Deadline:") and IES's newer platform, which
  Vaughn moved to in 2026-11 (its `/District/Jobs/` now redirects to `/jobs`; each job is a list item linking to
  `/jobs/<slug>` with "Published: MM/DD/YYYY"). Returns `Title`, `Location`, `Posted_Date` and `Closing_Date` (ISO,
  or NA; "until filled" is NA) and `Link`. Links resolve against the page actually served (after a redirect).
* On the same pages it returns the same titles, links and locations as MT's Highwood, Power and Vaughn scrapers
  (fixtures and 11-14 live pages), adds posted dates for Power and Vaughn, and reads Vaughn's moved page, where the
  old scraper finds nothing. Pages that hold the whole list as text in one item (Nashua, Frazer, Lavina, Hinsdale)
  are not read here: they need the shared title line filter.

# edjobs 0.16.0

Drift check: an LLM's reading of a flagged page no longer counts titles the scraper already returned (Mike, 11-13).

* `combine_verdict_with_llm()` gains `current_titles` (this run's titles for the source): only a title the scraper
  missed promotes to "likely_broken"; if the LLM read nothing else, an inconclusive page becomes
  "looks_genuinely_empty". New helpers `drop_titles_already_scraped()` and `title_match_key()`.
* Why: WY's Sublette County SD 1 returned its one item, "Substitutes"; the LLM read the same "Substitutes", which
  made it "likely_broken" on 11-11 and 11-13 and sent an auto-fix issue (WY issue 7) to Copilot and Claude for a
  board that is just quiet. Replayed on every past flag with an LLM reading (8: MT 6, WY 2): the 6 MT flags are
  unchanged (each scraper returned 0), the 2 Sublette flags are no longer filed.
* States pass `current_titles` from `corroborate_drift.R` (combinedclean.csv / hedata.xlsx); without it, the old
  behaviour.

# edjobs 0.15.0

Statewide feeds in the daily presence check: MT's OPI and WY's WSBA (notes:
`claude-notes/2026-11-13_presence-redrover-opi-wsba.md`). Mike, 11-13: "look a bit harder at OPI and WSBA".

* `presence_feed(board, platform, fetch)`: a feed a state passes to `refresh_presence(feeds = )`; `fetch(known)` gets
  the feed's own stretches so far (to reuse keys without reading detail pages). The reusable workflow passes the
  setup files' `PRESENCE_FEEDS`, and installs the packages named in its new `packages` input. A new `checkout_ref` input (default `main`) lets a
  state test new setup files from a branch before they merge.
* The presence files gain `Board` (the board or feed a posting was seen on; for a district's own board, the
  district) and, in the sightings, `List_Key` (what a feed's list shows of the posting). `District` is the
  posting's district. Phase 0 had not started, so no file is converted.
* Fingerprints for feeds without posting IDs: `opi_posting_key()` (OPI detail page's district and school, title,
  posted date, the archived description excerpt) and `wsba_vacancy_key()` (district, title, WSBA's posted date),
  with `presence_occurrence_keys()` for repeats in one day's list, `presence_iso_date()` and `presence_norm()`. The
  weekly archives' columns give the same keys. Measured: OPI repeats within a week are only true double listings,
  and no description changed for the 324 postings listed both 11-03 and 11-10; WSBA repeats 2 in 47.
* Live, from the Mac (2026-11-13): MT's OPI feed read 353 detail pages on its first day (270 s) and 1 on a second
  (4 s; the other 353 keys reused); 336 of the 346 fingerprints in MT's 11-10 weekly archive were among the day's.
  WY with Red Rover and WSBA: 39 boards, all answered, 701 postings, all keyed; 46 of the 47 WSBA rows in WY's 11-13
  archive had the same key.
* Needs R 4.5 (`tools::md5sum(bytes = )`).

# edjobs 0.14.0

Red Rover through its API in both states (notes: `claude-notes/2026-11-13_presence-redrover-opi-wsba.md`).

* `fetch_redrover_postings(org_id, org_slug)`, `parse_redrover_json()`, `redrover_org_slug()` moved here from WY:
  the unauthenticated GraphQL API Red Rover's own board calls. MT switches from rendering its three boards in Chrome
  to this, which gives every posting its own `/opening/<n>` link (MT's Chrome scrape got one for 8 of Columbia
  Falls's 23 postings on 2026-11-10) and its posted pay.
* `parse_redrover_json()` drops the standing application forms (`REDROVER_PLACEHOLDER_TITLES`: "Classified
  Application", "Certified Application", "Volunteer Application"), as MT's Chrome parser did. St. Ignatius lists two;
  no WY archive has ever carried one.
* Tests and a real captured response (St. Ignatius, 2026-11-13) for the parser.

# edjobs 0.13.0

The daily presence check, phase 0 (shadow: written, read by nothing yet). Plan and scope:
`claude-notes/2026-11-09_daily-presence-check-plan.md`, `2026-11-12_twice-weekly-and-daily-presence-scope.md`.

* `refresh_presence()`: once a day, reads every board on the given registry platforms (list pages only, through
  each district's own `resolve_scraper_call()`, so the same call the weekly run makes) and updates
  `presence_checks.csv` (one row per board per day: ok / empty / error, postings, keyed postings, seconds) and
  `presence_sightings.csv` (one row per unbroken stretch of sightings of a posting). A stretch ends only when the
  board answered a check without the posting; a day it errored or the job didn't run doesn't break it. A second
  run the same day (Mountain time, `presence_today()`) does nothing. Parts: `run_presence_check()`,
  `presence_rows()`, `update_presence_sightings()`, `presence_summary_markdown()`.
* `k12_link_posting_id()` moved here from WY (`k12_he_classification.R`), so both states key postings the same
  way; it now also reads Tyler Portico links (`tylerportico:<tenant>:<id>`, the id a GUID or a number).
* New reusable workflow `.github/workflows/presence.yml`: runs the check from the caller's `main` and commits the
  two files to a side branch (`presence`, created on the first run), never `main`.
  `edjobs_ref` installs a branch instead of the caller's `EDJOBS_VERSION`, for testing before a tag. Tested from a
  WY branch (run 43510367152): first run created the branch and committed the files (2 min 16 s in all); a re-run the
  same day fetched it, found the day checked and committed nothing.
* First live run (2026-11-13, from the Mac): WY 30 boards (AppliTrack, SchoolSpring, TedK12), all answered, 528
  postings, all keyed, 43 s; MT 39 boards (adds Tyler Portico), all answered, 594 postings, all keyed, 64 s. Of
  WY's 530 keys on these boards in that morning's weekly archive, 523 were seen.

# edjobs 0.12.1

No R code changes.

* New reusable workflow `.github/workflows/upkeep.yml` for the state repos (self-sustaining checks 1 and 2 of
  `claude-notes/2026-11-12_twice-weekly-and-daily-presence-scope.md`): re-enables every active workflow through the
  API each run, so GitHub's 60-day inactivity rule can't silently stop a weekly schedule, and opens one issue per
  secret 30 days before its date in the caller's `.github/token-expiry.csv` (a PAT passed as `pat` is asked for its
  real expiry, which wins over the file).

# edjobs 0.12.0

Fixes from the phase 4 close-out review (2026-11-13, `claude-notes/2026-11-13_phase4-full-review.md`).

* `bridge_adjacent_runs()`: a stable ID that absorbed a fallback one no longer becomes movable, so it can't then be
  bridged into a different requisition number (fbA -> req:100 -> req:200 had become one spell). `Bridged_From` keeps
  the first ID a posting had.
* `bridge_posting_ids()`: a blank (`""`) posted date is no date; fallback rows never bridge on title alone.
* `use_earliest_posted_date()` and `build_posting_spells()` read dates as ISO only: card text ("Posted 3 weeks ago",
  which `fetch_neogov_postings()` keeps when a posting's page can't be read) is NA, never an error.
* `build_posting_spells(frozen_min_runs = )`: `Frozen_Board` uses the `min_runs` the frozen table was built with.
* `append_weekly_rows()`: an existing row with an NA date is kept as is (it had become an all-NA row).
* `build_historical_counts()` (drift baselines; Mike, 2026-11-13): a week a source had no rows counts as 0 between its
  first and last weeks with rows, so a district that posts only some weeks isn't judged against its busy weeks
  alone. Zero weeks after its last rows (an outage in progress) and weeks `failed =` names (new
  `failed_source_weeks()` of the coverage calendar: errored or not logged) are left out, so an outage never lowers
  its own baseline. Replayed since 09-01: WY 9 flags either way; MT 20 -> 19 (a Red Lodge false alarm).
* `build_k12_combinedclean()` says which `columns =` mappings found no column, and warns when no `state_config()`
  and no `feed_label` are given (feed rows would get no `Role_Hint`). `reference_table_status()` warns likewise.
* `fetch_neogov_postings()` / `fetch_schoolspring_postings()`: `max_pages` (default 40, with a warning) and a stop
  when a board repeats a page, instead of looping until the job's time limit.
* `parse_jobposting_jsonld()`: dates must be ISO; a date-time with a zone is read as the day in Mountain time
  (`2026-11-02T06:59:00Z` is 11-01). Other forms (`11/01/2026`, `20261101`) are NA.
* `check_posting_pages()` writes one line per page (platform, seconds, status, URL), so a weekly run's log shows
  where the time goes (the 2026-11-13 WY run hit its time limit in that step's chunk).
* `fixtures_named_for_source()`: "fremont1" no longer matches "fremont14_..." fixtures.
* Tests for `spell_text()`/`spell_key()`, `parse_stated_close_date()`, `source_health()`, `first_seen_lookup()`,
  `fetch_tedk12_postings()`.

# edjobs 0.11.0

Phase 4: the platform fetchers that still differed between the states, one version each.

* `fetch_neogov_postings(agency_slug)`: one NEOGOV platform for every state, reading the classic careers page
  (schooljobs.com / governmentjobs.com; NEOGOV redirects to the agency's own domain, so a registry needs only the
  slug). Measured 2026-11-12: every posting that only an Attract site listed (UM 11, Casper 1) had closed months
  earlier, and the classic page had none past its closing date, so MT's University of Montana moves off Attract.
  Each posting's own page is read for its exact posted date and closing date (`fetch_neogov_posting_details()`,
  `details = TRUE`): Posted_Date is exact where the page gives it, Close_Date the stated closing date or NA.
* `parse_jobposting_jsonld()`: a page's schema.org JobPosting block (dates, organization, address, pay) in the
  dashboards' terms. Built for NEOGOV; the same block appears on many district sites.
* `assign_shared_board_institutions()`: a board that carries several institutions' postings is registry data.
  Each covered institution's `SharesBoard` row names the board and a `Location_Pattern`; postings whose Location
  matches get that institution. Replaces MT's hard-coded street-address rule for UM's board.
* `fetch_schoolspring_postings()` / `parse_schoolspring_json()` (WY's: a `Posting_ID` column), `fetch_tedk12_postings()` /
  `parse_tedk12_postings()` (WY's: the board URL only where a row has no JobID link), `schoolspring_domain()`.
* `fetch_peopleadmin_atom()` / `parse_peopleadmin_atom()`: MT's (each entry's `<author>`, the department, as Location);
  `location_from_author = FALSE` keeps WY's single campus name per college.
* `NEOGOV_BASE`, `neogov_job_id()`, `parse_neogov_html()`, `parse_neogov_posting_page()`.
* Fixed before release (review, 2026-11-12): `parse_neogov_html()` reads each card's own Location and date, so a
  card missing one gives NA for that card only (matched by position, one card without its meta block blanked every
  Location on the page, which filed a shared board's other campuses under its owner); a card whose location line is
  missing gives NA, not its pay line. `fetch_neogov_postings()` warns when no posting on a board has a Location.
  `parse_jobposting_jsonld()` reads the text forms schema.org allows (a string `hiringOrganization` or address, a
  bare-number salary, an array `@type`, an `@graph` list) instead of erroring, and one block or page that still
  cannot be read gives NA for that page, not an error for the board.

# edjobs 0.10.0

Phase 4: the accumulated K-12 history, with one output schema for every state.

* `K12_POSTING_COLUMNS` (`combinedclean.csv`) and `K12_TEACHER_COLUMNS` (`k12jobanalysis.csv`): the columns every
  state writes, so the states' files stack. MT's `OPI_District` / `Also_On_OPI` are `Feed_District` /
  `Also_On_Feed`; WY's `posting_id` is `Posting_ID`, and WY gains `Posting_Source`, `Posting_Identity_Method`,
  `Feed_District`, `Also_On_Feed` and `Role_Hint` (NA where a state does not record one).
* `build_k12_combinedclean()` and `build_k12_teacher_rows()`: one builder. A state's raw rows and archives keep
  their own column names (`columns = `); feed counties, district-name corrections and the feed label come in as
  arguments. Posting ids are carried through, never rebuilt: the spell history bridges on their values.
* `append_weekly_rows()` (identical in both states) and `summarize_k12_posting_counts(id_col = )`.

# edjobs 0.9.0

Phase 4: scraper dispatch and the auto-fix issue body, the last drift-check functions MT and WY held differently.

* "Which function scrapes this source, with what arguments" is data. A state lists its sources in
  `state_config(scraper_sources = )`: `scraper_registry()` (a table with one row per source and a platform
  column, plus a `scraper_spec()` per platform: registry columns or functions of the row as arguments, an optional
  chromote session, a per-district dispatch map, a naming-convention fallback) and `scraper_calls()` (sources that
  are each one written-out call).
* `resolve_scraper_call(name)` looks a source up in them; `describe_scraper_call()` and `run_scraper_call()` follow.
  `build_source_url_lookup()` builds the corroboration step's name -> page lookup from the same sources and the feed.
* `gather_autofix_evidence()`, `autofix_evidence_markdown()` and `build_autofix_issue_body()`: one issue body for
  every state. `state_config(autofix = )` says which scraper files to read, how a source's fixtures are found
  (`"name"`: `fixtures_named_for_source()`; `"tests"`: `fixtures_used_by_tests()`) and what a new fixture is called.
* `collapse_statewide_feed_names()` (was MT's), reading the feed label from `state_config(feed = )`.
* The platform specs stay in the states for now: the two registries name platforms and arguments differently.
  Once they share a schema the package can hold the specs for the platforms it scrapes.

# edjobs 0.8.0

Phase 4: the drift-check functions MT and WY held differently, except dispatch and the auto-fix issue body (next).

* `build_historical_counts()`, `flag_drift()`, `summarize_central_safety_net()`, `build_drift_report_markdown()`,
  `summarize_live_check()` and `scraper_titles()` (WY's, which reads both `title` and `Title`).
* `state_config()` gains `feed` (the statewide feed's short name, label, URL and discrepancy file) and
  `drift_baseline_from` (the first archive that counts toward drift baselines; was each state's
  `BASELINE_VALID_FROM`). The drift functions default to them, so callers don't name the state's feed.
* `flag_drift(min_mean_count = 3)`: WY's noise floor is the default; MT keeps its own (0) by passing it.
* The default drift-report explanation is the shared sentence; WY passes its own longer one.

# edjobs 0.7.0

Phase 4: the two known places package code still named states.

* `state_config()`, `set_state_config()`, `current_state_config()`: a state's identity (name, FIPS, app folder)
  and its own reference tables, as data. `reference_table_rules()` gives the shared `REFERENCE_TABLE_RULES` plus the
  state's; `reference_rules_for()`, `write_reference_file()`, `log_reference_result()` and
  `reference_table_status()` use it. `REFERENCE_TABLE_RULES` keeps only the shared tables (BLS OEWS and QCEW, IPEDS
  staff pay); MT's district crosswalk and OPI district counties and WY's UW salary book move to the states'
  `state_config.R`. **Breaking for a state:** it must call `set_state_config()` before refreshing or checking one
  of its own tables.
* OEWS areas are data: `inst/extdata/oews_area_definitions.csv` (one row per county, keyed by state FIPS) and
  `oews_area_definitions()` replace the exported `OEWS_AREAS` list. `oews_state_areas()`,
  `oews_series_plan()` and `oews_area_for_county()` take a postal code or a FIPS code and return the same results
  as 0.6.0 for MT and WY.

* Documentation: README rewritten (where to start, what each `R/` file does, how to change and release), this
  NEWS file, `vignette("edjobs")` (how the package and the state repos fit together, adding a state) and
  `vignette("posting-spells")`, and a reference index grouped by topic (`_pkgdown.yml`). No code changes.

# edjobs 0.6.0 (2026-11-11)

Phase 4, first slice: posting spells.

* `R/posting_spells.R`: the posting-spells engine from both states. `bridge_posting_ids()` /
  `bridge_adjacent_runs()`, `build_posting_spells()`, `summarize_posting_durations()`, `use_earliest_posted_date()`,
  `frozen_board_runs()` and `build_frozen_board_report_markdown()`, `first_seen_key()` / `first_seen_lookup()`,
  `parse_board_posted_date()` (was WY's `parse_wy_posted_date()`), `parse_stated_close_date()`,
  `relisted_next_run()`, `spell_text()` / `spell_key()`.
* `spell_rules()`: what differed between the states is now a rules object (statewide-feed entity, feed rows in
  durations, the shared-title rule, partial-run and moved-board censoring, left-censoring after a gap, standing-ad
  and pool patterns). The defaults are WY's audited rules.
* Every rule set writes the same 36 columns, `POSTING_SPELL_COLUMNS`, so states' spells stack.
* New import: survival.

# edjobs 0.5.0 (2026-11-11)

Phase 3: shared platform scrapers.

* `R/platform_scrapers.R`: the 21 definitions both states held identically (AppliTrack fetch/parse and posting
  URLs, SchoolSpring posting details and ending reasons, PeopleAdmin page pay and dates, NEOGOV card pay,
  `format_pay_amount()`), with their tests and fixtures.
* Copilot setup steps and instructions, so a scraper auto-fix issue can be worked here.

# edjobs 0.4.0 (2026-11-11)

Phase 2: the classifier and shared checks (0.3.0 was never tagged; its changes are in this release).

* `R/k12_he_classification.R`: the 22 classifier definitions both states held identically (position, subject,
  broad category, HE job type and faculty category, role hint, title repair, title detail, posted pay and its
  plausibility range, placeholder postings). Each state keeps its own name corrections and posting identity.
* `R/ipeds_staff_salaries.R`.
* `R/drift_check.R`: 41 shared drift, data-quality and auto-fix definitions. `check_file_schema()`,
  `check_total_matches_parts()`, `rebuild_parity_row()`.
* CI on R 'release' with an apt-mirror fallback.

# edjobs 0.2.0 (2026-11-11)

Phase 1, part 2 (0.1.0, part 1, was never tagged; its changes are in this release).

* Scrape helpers (`safe_scrape()`, `perform_with_retry()`, scrape logging, `write_reference_file()`,
  `reference_table_status()`), posting status (`refresh_posting_status()`), the coverage calendar
  (`refresh_coverage_calendar()`).
* BLS OEWS role wages (`refresh_oews_wages()`, `attach_oews_estimates()`), BLS QCEW county school pay, the LLM
  extraction tier.

# edjobs 0.0.1 (2026-11-10)

Phase 0: run expectations (`read_run_expectations()`, `validate_run_expectations()`,
`evaluate_run_expectations()`, `build_run_expectations_report_markdown()`), and a Connect Cloud test app
(`inst/connect-spike/`).
