test_that("otc_current_schedule() matches years across the two table layouts", {
  local_otc_fixture("player-current-only.html")
  page <- otc_html("https://example.com/player/new/5/")
  out <- otc_current_schedule(page)
  expect_named(out, c("year", "cap_number", "cash_due"))
  expect_identical(out$year, 2026:2028)
  expect_identical(out$cap_number, c("$980,000", "$1,080,000", NA_character_))
  expect_identical(out$cash_due, c("$1,340,000", NA_character_, "$0"))
})

test_that("otc_current_schedule() refuses ambiguous or incomplete tables", {
  local_otc_fixture("player-current-only.html")
  page <- otc_html("https://example.com/player/new/5/")
  cap <- rvest::html_element(page, "table.current-contract")
  extra <- xml2::xml_add_sibling(cap, cap)
  expect_error(otc_current_schedule(page), class = "otc_schedule_tables")
  xml2::xml_remove(extra)
  xml2::xml_remove(cap)
  expect_error(otc_current_schedule(page), class = "otc_schedule_tables")
  xml2::xml_remove(rvest::html_element(page, "table.cash-flow-table"))
  expect_null(otc_current_schedule(page))
})

test_that("otc_current_schedule() rejects shifted or missing cap columns", {
  local_otc_fixture("player-current-only.html")
  page <- otc_html("https://example.com/player/new/5/")
  cap <- rvest::html_element(page, "table.current-contract")
  xml2::xml_remove(rvest::html_element(cap, "tbody tr td:nth-child(2)"))
  expect_error(otc_current_schedule(page), class = "otc_schedule_columns")
  xml2::xml_remove(rvest::html_element(cap, "thead th:nth-child(3)"))
  expect_error(otc_current_schedule(page), class = "otc_schedule_columns")
})

test_that("otc_current_schedule() never substitutes cumulative cash", {
  local_otc_fixture("player-current-only.html")
  page <- otc_html("https://example.com/player/new/5/")
  row <- rvest::html_element(page, "tr.annual-cash")
  xml2::xml_remove(rvest::html_element(row, "td:last-child"))
  expect_error(otc_current_schedule(page), class = "otc_schedule_cash")
  xml2::xml_remove(row)
  expect_error(otc_current_schedule(page), class = "otc_schedule_cash")
})

test_that("otc_current_schedule() requires unambiguous matching years", {
  local_otc_fixture("player-current-only.html")
  page <- otc_html("https://example.com/player/new/5/")
  col <- rvest::html_element(page, "table.cash-flow-table th:last-child")
  for (label in c("2026", "2029", "Total")) {
    xml2::xml_set_text(col, label)
    expect_error(otc_current_schedule(page), class = "otc_schedule_year")
  }
  xml2::xml_set_text(col, "2027")
  year <- rvest::html_element(page, "table.current-contract tbody td")
  for (label in c("2027", "2026 (club option)")) {
    xml2::xml_set_text(year, label)
    expect_error(otc_current_schedule(page), class = "otc_schedule_year")
  }
})

test_that("otc_schedule_dollars() distinguishes missing, zero and invalid amounts", {
  expect_identical(
    otc_schedule_dollars(c("", "--", "$0", "$1125")),
    c(NA_character_, NA_character_, "$0", "$1125")
  )
  for (value in c("$3.5M", "$1,23", "$100 option", "TBD")) {
    expect_error(otc_schedule_dollars(value), class = "otc_schedule_amount")
  }
})
