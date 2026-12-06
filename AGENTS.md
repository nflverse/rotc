## This package

rotc scrapes contract data from OverTheCap (OTC). Every request goes through `otc_request()` and `otc_html()` in `R/utils.R`, which set the user agent, retries and the throttle. The exported scrapers (`otc_historical_contracts()`, `otc_player_details()`, `otc_rookie_classes()`) parse those pages, `otc_player_ids()` loads IDs from a private endpoint. The scripts in `data-raw/` run in the workflows and release the data to nflverse-data.

### Safety

- Never put the values of `OTC_PLAYERID_ENDPOINT` or `OTC_API_KEY` into code, logs, issues or commits.
- Send every request to OTC through `otc_request()`, so the throttle holds across a whole scrape. Don't raise its rate or scrape in parallel.
- Don't work around a refused request (403) of OTC.
- Never run the release scripts in `data-raw/` locally, unless the maintainer asks.
- The update workflows have no GitHub schedule. The crontab of an nflverse server starts them with `gh workflow run`, because GitHub's schedule started them up to 21 hours late. Don't add `schedule:` back. A change of a trigger time goes into that crontab, which the maintainer edits.
- `data-raw/scrape_otc_player_details.R` refuses to release fewer players than are released now. Don't weaken that check.

### Code

- Tibbles and dplyr are fine. Exported scrapers return `otc_as_nflverse_data()`.
- Internal functions start with `otc_`.
- No binary data in new commits, and `data-raw/*.rds` stays ignored.

### Tests

- Every function has tests. Parsing tests mock `otc_html()` with small hand-written HTML in `tests/testthat/fixtures/`, never copies of OTC pages.
- Each scraper also has one live test against OTC that runs with `skip_if_no_otc()`. These catch layout changes on OTC. Keep them few.
- Tests never call `OTC_PLAYERID_ENDPOINT`.
- The Check workflow runs `R CMD check` in `ghcr.io/nflverse/r-runner` with `NOT_CRAN=true`, so snapshot and live tests run there. Without `NOT_CRAN=true`, `R CMD check` skips both.
- Locally, run `CI=true Rscript -e 'devtools::test(stop_on_failure = TRUE)'`. `CI=true` makes new snapshots fail instead of being recorded.
- A failing snapshot test rewrites its file in `tests/testthat/_snaps/`, so a second run passes. Check `git diff` of `_snaps` after a failure and only keep intended changes.
- Check new tests with deliberate bugs, in a copy of the repo.

## Package development

Adapted from nflfastR. If something here contradicts the section above, the section above wins.

### Key commands

(All these functions have been optimized for agentic use, so they can be called directly without other arguments.)

```R
# Executing code
devtools::load_all()
code

# Tests
devtools::test() # all tests
devtools::test(filter = "^{name}") # tests for files starting with {name}
devtools::test_active_file("R/{name}.R") # tests for R/{name}.R
devtools::test_active_file("R/{name}.R", desc = 'blah') # single test with exact description "blah" (no regexp)

# Test coverage
devtools::test_coverage() # all files
devtools::test_coverage_active_file("R/{name}.R") # coverage for R/{name}.R from tests in tests/testthat/test-{name}.R

# Documentation
devtools::document() # redocument package

# Run complete R CMD check
devtools::check()
```

While developing, run only the tests of the R files you change (`devtools::test_active_file()`, or `devtools::test(filter = ...)` for several files). Run the full suite with snapshots (see Tests above) before you push (see Git).

### Running R

There are three possible ways to run code, listed in rough order of desirability:

- If you're running inside Posit Assistant or otherwise have an
  `executeCode()` tool available, use it to run code in a session that the
  user can also interact with.

- Otherwise, if an R REPL (e.g. `mcp__r__repl` or `btw::run_r`) is
  available, use that. Note that `mcp__r__repl` uses a sandbox that blocks
  network requests and reads/writes outside of the current directory.

- Otherwise, use `Rscript -e "code"`. On Windows, `Rscript -e` can segfault on
  multiline or complex code; in that case, write it to a temporary `.R` file
  and run `Rscript path/to/file.R`.

### Code style

- Follow the tidyverse style guide for names and formatting.
- Always run `air format` on the files you changed after generating code. (air is bundled with Positron so look there if you can't otherwise find it.)
- Run `jarl check` on the files you created or changed. (notify the user if it isn't available on the local machine)
- Use the base pipe operator (`|>`), not the magrittr pipe (`%>%`).
- Use `\() ...` for single-line anonymous functions. For all other cases, use `function() {...}`.

### Test style

- Tests for `R/{name}.R` go in `tests/testthat/test-{name}.R`.
- Every function has tests (see Tests above), but not every edge case needs a new one.
- Extend an existing test of the same function before adding a new one, and put a new test next to similar ones. Write one test per behavior, not one per edge case or bug fix.
- Don't compute the expected value with the formula of the code under test (the test passes even if the formula is wrong). Use known values or properties (ordering, bounds, invariants).
- Strive to keep your tests minimal with few comments.
- Never put code in a `test-{name}.R` file outside of a `test_that()` block. Instead, use `tests/testthat/helper-{name}.R`.
- Avoid `expect_true()` and `expect_false()` in favor of a specific expectation with a better failure message. A few expectations in newer releases that you might not know about are `expect_all_true()`, `expect_all_equal()`, and `expect_r6_class()`.
- When testing errors and warnings:
  - Only use `expect_error()` or `expect_warning()` if the error or warning has a known class.
  - Generally, prefer `expect_snapshot(error = TRUE)` for errors and `expect_snapshot()` for warnings because these allow the user to review the full text of the output.
- Avoid the `.package` argument to `local_mocked_bindings()`; this modifies the namespace of another package, which is not good practice. Instead create a mockable version of the function in the current package. See `?local_mocked_bindings` for more details.

### Documentation

- Every user-facing function should be exported and have roxygen2 documentation.
- Internal functions should not have roxygen documentation.
- Wrap roxygen2 comments to 80 characters.
- Always re-document the package after changing a roxygen2 comment.

## Specialized skills

This project uses skills from [posit-dev/skills](https://github.com/posit-dev/skills). Claude Code offers to install them from `.claude/settings.json` when the folder is trusted. Other agents install them with `npx skills add posit-dev/skills --skill <name>`. If a skill named below isn't available, tell the user how to install it instead of working without it.

- Writing or changing tests? Use the `r-testthat` skill (the test style above takes precedence).
- Deprecating, superseding or renaming a function or argument? Use the `r-lifecycle` skill.
- Writing or changing messages, warnings, errors or progress output? Use the `r-cli` skill.
- Adding input checking to an existing function or writing a new exported function? Read `usethis::learn_tidy_skill("arg-checking")`.
- Reviewing a change? Use the `critical-code-reviewer` skill, and the `review-testing` skill for its tests.
- Creating a PR or addressing review comments? Use the `pr-create`, `pr-threads-address` and `pr-threads-resolve` skills.
- rotc is never submitted to CRAN, it only runs in the nflverse workflows. Don't use `r-cran-extrachecks` or `r-cran-status`, and don't change code only to satisfy CRAN policies.

## Git

- Work on a branch and open a pull request, so `R CMD check` runs before anything reaches `main`.
- If the user asks you to commit, use markdown in the commit message, and don't line wrap.
- If the commit fixes an issue, include `Fixes #num.` on its own line.
- Only push when the user explicitly requests it, and run the full test suite with snapshots first. Don't push if a test fails, unless the user decides so.

## Writing

- Use sentence case for headings.
- Use US English.

### Proofreading

If the user asks you to proofread a file, act as an expert proofreader and editor with a deep understanding of clear, engaging, and well-structured writing.

Work paragraph by paragraph, always starting by making a TODO list that includes individual items for each top-level section.

Fix spelling, grammar, and other minor problems without asking the user. Label any unclear, confusing, or ambiguous sentences with a FIXME comment.

Only report what you have changed.
