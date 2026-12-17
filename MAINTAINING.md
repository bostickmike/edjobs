# Maintaining the dashboards

What it takes to keep the state dashboards (Montana, Wyoming, Utah) running. How the code works is in
`vignette("edjobs")` and each state repository's `CLAUDE.md`; how the numbers are made is in each `METHODS.md`.

## What runs, and when

| What | When | Where |
|---|---|---|
| Data update (`weekly-scrape.yml`) | Once a week: Montana Monday, Wyoming Tuesday, Utah Wednesday, from just after midnight Mountain time | GitHub Actions, each state repository |
| Live dashboard check (`live-check.yml`) | After each update, and after a push to `deploy` that changes the app folder | Same |
| Upkeep (`upkeep.yml`): keeps schedules enabled, warns before tokens expire | Wednesdays | Montana and Wyoming only |
| Presence check (`presence.yml`) | By hand only | Same |

GitHub often starts scheduled runs hours late. Each state has two backup start times the same day; a backup skips itself
once that day's update is on `main`. The states use different days because they share one Census key.

An update runs the tests, reads every source, checks the result, commits the data to `main`, publishes the app's data
files to the `data` branch, and moves the `deploy` branch up to `main`. Posit Connect Cloud deploys the app from
`deploy`, so a change merged to `main` is not live until the next update, or until `deploy` is moved by hand.

## Each week

1. Check that the update succeeded (the repository's Actions tab) and the dashboard shows the new "Refreshed on" date.
2. Read the "Scraper drift check" issue if it was updated. It reports and never blocks the data.
3. Look at any `scraper-autofix` issue or pull request, and any feedback-form issue (label `user-report`).

## When something goes wrong

| Symptom | What to do |
|---|---|
| The update failed | Open the failed step's log, fix the cause, and run "Weekly job data refresh" again from the Actions tab the same day. A re-run the same day requests only the sources that failed. The dashboard keeps the last good data meanwhile |
| The update refused to commit: more than half the postings gone | Usually a large platform changed or was down. Check the log before re-running |
| One source reads zero or far fewer postings | Open its job page in a browser. If it has jobs, the page changed: `edjobs::repro_scraper()` reruns that one source. Fix the reader and add the new page as a test fixture |
| A district moved to another platform | `edjobs::probe_district()` shows what the page serves and which reader fits; then edit its row in `k12_district_registry.csv` |
| A board refuses requests (403) or its robots.txt disallows it | Don't work around it. Set its `Platform` to `Paused` or `RobotsTxt`, as the state's other unread boards are |
| A site owner asks not to be read | Remove the board |
| The live check failed but the update succeeded | Open the dashboard, then check the app's log and remaining usage on Connect Cloud |

`AUTOFIX_ENGINE`, a repository variable, chooses who gets a `scraper-autofix` issue: `claude`, `copilot`, or `none`
(the issue is only filed). Auto-fix is optional; review its pull requests like any other.

## Keys and tokens

Repository secrets (Settings > Secrets and variables > Actions):

| Secret | For | Needed? |
|---|---|---|
| `CENSUS_API_KEY` | County and child-poverty figures ([free key](https://api.census.gov/data/key_signup.html)) | Yes; without it those figures stay at their last values |
| `BLS_API_KEY` | Bureau of Labor Statistics pay figures | Optional |
| `GEMINI_API_KEY` | Reading page text in the drift check; Montana's extraction pilot | Optional |
| `COPILOT_TOKEN`, `CLAUDE_CODE_OAUTH_TOKEN` or `ANTHROPIC_API_KEY` | Auto-fix | Optional |

`GITHUB_FEEDBACK_TOKEN` is set on Connect Cloud, not GitHub: a fine-grained token that can only read and write issues in
that state's repository. Without it the Feedback button links to GitHub's issue form. Expiry dates and renewal steps are in
Montana's and Wyoming's `.github/token-expiry.csv`.

## Changing code

- Work on a branch and open a pull request; the checks run the full test suite.
- Shared code changes here first: see "Changing the package" in the [README](README.md). A state uses a change only once
  its pin moves. A pin change updates `EDJOBS_VERSION`, every `bostickmike/edjobs/...@v` reference in `.github/`, and the
  edjobs entry in the app folder's `manifest.json`, together.
- Before a large change, `edjobs::rehearse("<state repo>")` runs the update's steps locally on saved results, without
  requesting any site.
- Record finished work in the state's `DASHBOARD_PROGRESS_LEDGER.md`.

## Once a year

- Renew the tokens that expire.
- Check for new editions of the pay sources: Montana's Teacher Compensation Report, Wyoming's WSBA salary documents, and
  Utah's USBE teacher salary table (`scripts/build_usbe_teacher_salaries.R`).
- Review the boards marked `Paused`, `RobotsTxt` and `NotRead`.

## Moving to a new owner

1. Transfer or fork the four repositories. The states call edjobs by its full name (`bostickmike/edjobs`), so under a new
   account update that name in each state's `.github/` and in the code that installs or links to edjobs.
2. Add the secrets above under the new account, with new keys.
3. On Connect Cloud, publish each state's app folder from its `deploy` branch, and set `GITHUB_FEEDBACK_TOKEN`.
4. Update the dashboard addresses in the READMEs and in each `live-check.yml`.
5. Run one update by hand in each state and confirm that the live check passes.

Code is MIT and data is CC BY 4.0. Keep the copyright notices in each `LICENSE`.
