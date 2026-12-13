test_that("otc_player_details() parses an active drafted player", {
  local_otc_fixture("player-active.html")
  out <- suppressMessages(otc_player_details("https://example.com/player/a/1/"))

  expect_equal(nrow(out), 1)
  expect_equal(
    names(out),
    c(
      "height",
      "weight",
      "college",
      "draft_year",
      "draft_round",
      "draft_overall",
      "draft_team",
      "season_history",
      "contract_history",
      "player_url",
      "current_schedule"
    )
  )
  expect_identical(out$current_schedule, list(NULL))
  expect_equal(out$height, "6'1\"")
  expect_equal(out$draft_year, 2022L)
  expect_equal(out$draft_round, 7L)
  expect_equal(out$draft_overall, 262L)
  expect_equal(out$draft_team, "49ers")
  expect_equal(out$player_url, "https://example.com/player/a/1/")
  expect_equal(
    names(out$season_history[[1]]),
    c("year", "team", "base_salary", "cap_number", "cap_percent")
  )
  expect_equal(out$season_history[[1]]$base_salary, c("$705,000", "$870,000"))
  expect_equal(out$contract_history[[1]]$total, "$3,737,012")
})

test_that("otc_player_details() returns the schedule without inventing history", {
  local_otc_fixture("player-current-only.html")
  url <- "https://example.com/player/new/5/"
  out <- suppressMessages(otc_player_details(url))
  expect_null(out$season_history[[1]])
  expect_equal(out$contract_history[[1]]$year_signed, 2026L)
  expect_identical(out$current_schedule[[1]]$cash_due[1], "$1,340,000")
})

test_that("otc_player_details() can return just a current schedule", {
  local_otc_fixture("player-current-only.html")
  url <- "https://example.com/player/new/5/"
  page <- otc_html(url)
  xml2::xml_remove(rvest::html_elements(page, "h4, h4 + table"))
  local_mocked_bindings(otc_html = \(url) page)
  out <- suppressMessages(otc_player_details(url))
  expect_null(out$contract_history[[1]])
  expect_identical(out$current_schedule[[1]]$year, 2026:2028)
})

test_that("otc_player_details() parses an inactive undrafted player", {
  local_otc_fixture("player-inactive-undrafted.html")
  out <- suppressMessages(otc_player_details("https://example.com/player/b/2/"))

  expect_equal(out$date_of_birth, "May 1, 1990")
  expect_equal(out$draft_year, 2012L)
  expect_equal(out$draft_round, NA_integer_)
  expect_equal(out$draft_overall, NA_integer_)
  expect_equal(out$draft_team, "Chargers")
  expect_null(out$contract_history[[1]])
})

test_that("otc_player_details() returns histories only without a bio", {
  local_otc_fixture("player-no-bio.html")
  out <- suppressMessages(otc_player_details("https://example.com/player/c/3/"))

  expect_equal(
    names(out),
    c("season_history", "contract_history", "player_url", "current_schedule")
  )
  expect_equal(out$season_history[[1]]$year, 2001L)
})

test_that("otc_player_details() returns an empty tibble without histories", {
  local_otc_fixture("player-no-history.html")
  out <- suppressMessages(otc_player_details("https://example.com/player/d/4/"))

  expect_equal(dim(out), c(0, 0))
})

test_that("otc_player_details() checks player_url", {
  expect_snapshot(otc_player_details(c("a", "b")), error = TRUE)
})

test_that("otc_player_details() works on overthecap.com", {
  skip_if_no_otc()
  out <- suppressMessages(
    otc_player_details("https://overthecap.com/player/brett-favre/6357/")
  )

  expect_equal(out$draft_year, 1991L)
  expect_equal(out$draft_overall, 33L)
  expect_equal(out$draft_team, "Falcons")
  expect_s3_class(out$season_history[[1]], "data.frame")
  expect_s3_class(out$contract_history[[1]], "data.frame")
})

test_that("otc_clean_history() drops empty columns and tables", {
  df <- data.frame(`Cap Number` = "$1", Empty = NA, check.names = FALSE)

  expect_equal(otc_clean_history(df), data.frame(cap_number = "$1"))
  expect_null(otc_clean_history(df[0, ]))
  expect_null(otc_clean_history(NULL))
})

test_that("otc_parse_entry() handles drafted, undrafted and missing entries", {
  df <- tibble::tibble(
    college = c("A", "B"),
    entry = c(
      "2005 Draft, Round 1, #24 overall (Packers)",
      "2021 Undrafted Free Agent  (Chargers)"
    )
  )
  out <- otc_parse_entry(df)

  expect_equal(
    names(out),
    c("college", "draft_year", "draft_round", "draft_overall", "draft_team")
  )
  expect_equal(out$draft_year, c(2005L, 2021L))
  expect_equal(out$draft_round, c(1L, NA))
  expect_equal(out$draft_overall, c(24L, NA))
  expect_equal(out$draft_team, c("Packers", "Chargers"))

  out <- otc_parse_entry(tibble::tibble(college = "A"))
  expect_equal(out$draft_year, NA_integer_)
  expect_equal(out$draft_team, NA_character_)
})
