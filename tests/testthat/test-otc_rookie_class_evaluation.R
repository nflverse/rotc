test_that("otc_rookie_classes() finds tables by heading and joins them", {
  local_otc_fixture("rookie-class-evaluation.html")
  out <- suppressMessages(otc_rookie_classes())

  expect_s3_class(out, "nflverse_data")
  expect_equal(
    out,
    tibble::tibble(
      team = c("Bills", "Bills", "Jets", "Jets"),
      year = c(2023L, 2024L, 2023L, 2024L),
      snap_index = c(9.5, 4.25, 3, 7.5),
      vested_contracts = c(7L, NA, 5L, NA)
    ),
    ignore_attr = TRUE
  )
})

test_that("otc_rookie_classes() errors without the table headings", {
  local_otc_fixture("player-no-bio.html")
  expect_snapshot(suppressMessages(otc_rookie_classes()), error = TRUE)
})

test_that("otc_rookie_classes() works on overthecap.com", {
  skip_if_no_otc()
  out <- suppressMessages(otc_rookie_classes())

  expect_named(out, c("team", "year", "snap_index", "vested_contracts"))
  expect_length(unique(out$team), 32)
  expect_equal(anyDuplicated(out[c("team", "year")]), 0)
})

test_that("otc_rookie_table() drops summary rows and columns", {
  tbl <- data.frame(
    Team = c("Bills", "Median"),
    `2020` = c(1, 2),
    Total = c(1, 2),
    check.names = FALSE
  )

  expect_equal(
    as.data.frame(otc_rookie_table(tbl, "value")),
    data.frame(team = "Bills", year = 2020L, value = 1)
  )
})
