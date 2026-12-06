test_that("otc_historical_contracts() parses contracts per table row", {
  local_otc_fixture("contract-history.html")
  out <- suppressMessages(otc_historical_contracts("K"))

  expect_s3_class(out, "nflverse_data")
  expect_equal(out$player, c("First Kicker", "Second Kicker"))
  expect_equal(out$otc_id, c(101L, 2002L))
  expect_equal(
    out$player_page,
    c(
      "https://overthecap.com/player/first-kicker/101/",
      "https://overthecap.com/player/second-kicker/2002/"
    )
  )
  expect_equal(out$is_active, c(TRUE, FALSE))
  expect_all_equal(out$position, "K")
  expect_equal(out$year_signed, c(2024L, 2010L))
  expect_equal(out$value, c(20, 1.5))
  expect_equal(out$apy, c(5, 1.5))
  expect_equal(out$guaranteed, c(10, NA))
  expect_equal(out$apy_cap_pct, c(0.02, 0.012))
  expect_equal(out$inflated_apy, c(5.5, 3))
  expect_equal(names(out)[1:4], c("player", "position", "team", "is_active"))
})

test_that("otc_historical_contracts() errors on unknown positions", {
  expect_snapshot(otc_historical_contracts("XY"), error = TRUE)
})

test_that("otc_historical_contracts() errors if the table layout changes", {
  local_mocked_bindings(otc_html = \(url) xml2::read_html(html))

  # money columns missing
  html <- '<table>
    <tr><th>Player</th><th>Team</th><th>Year Signed</th><th>Years</th></tr>
    <tr><td><a href="/player/a/1/">A</a></td><td>T</td><td>2020</td><td>1</td></tr>
  </table>'
  expect_snapshot(
    suppressMessages(otc_historical_contracts("K")),
    error = TRUE
  )

  # a row without td cells
  html <- '<table>
    <tr><th>Player</th></tr>
    <tr><td><a href="/player/a/1/">A</a></td></tr>
    <tr><th>B</th></tr>
  </table>'
  expect_snapshot(
    suppressMessages(otc_historical_contracts("K")),
    error = TRUE
  )
})

test_that("otc_historical_contracts() works on overthecap.com", {
  skip_if_no_otc()
  out <- suppressMessages(otc_historical_contracts("K"))

  expect_gt(nrow(out), 100)
  expect_all_false(is.na(out$otc_id))
  expect_type(out$value, "double")
  expect_all_true(out$apy_cap_pct < 1 | is.na(out$apy_cap_pct))
})

test_that("otc_historical_contracts_all() binds positions", {
  local_otc_fixture("contract-history.html")
  out <- suppressMessages(otc_historical_contracts_all(c("K", "P")))

  expect_s3_class(out, "nflverse_data")
  expect_equal(out$position, c("K", "K", "P", "P"))
})

test_that("otc_historical_contracts_all() checks positions before scraping", {
  local_mocked_bindings(otc_html = \(url) cli::cli_abort("Scraped {url}"))

  expect_snapshot(otc_historical_contracts_all(c("K", "XY")), error = TRUE)
  expect_snapshot(otc_historical_contracts_all(1), error = TRUE)
})
