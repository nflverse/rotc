# Read the body directly. The multi-row header can otherwise hide the first
# season. Cap numbers run down the table and cash due runs across it.
otc_current_schedule <- function(html) {
  cap <- rvest::html_elements(html, "table.current-contract")
  cash <- rvest::html_elements(html, "table.cash-flow-table")
  if (!length(cap) && !length(cash)) {
    return(NULL)
  }
  if (length(cap) != 1L || length(cash) != 1L) {
    cli::cli_abort(
      "Expected one current contract and one cash flow table.",
      class = "otc_schedule_tables"
    )
  }

  headers <- xml2::xml_find_all(cap, "./thead/tr[1]/th")
  keys <- tolower(gsub("[[:space:]]+", "", rvest::html_text2(headers)))
  year <- which(keys == "year")
  number <- which(keys == "capnumber")
  spans <- as.integer(xml2::xml_attr(headers, "colspan", default = "1"))
  if (
    length(year) != 1L ||
      length(number) != 1L ||
      anyNA(spans) ||
      any(spans[seq_len(max(year, number))] != 1L)
  ) {
    cli::cli_abort(
      "Could not identify the year and cap number columns.",
      class = "otc_schedule_columns"
    )
  }

  rows <- xml2::xml_find_all(cap, "./tbody/tr")
  widths <- xml2::xml_find_num(rows, "count(./td)")
  if (
    !all(widths == sum(spans)) ||
      length(xml2::xml_find_all(rows, "./td[@colspan or @rowspan]")) > 0L
  ) {
    cli::cli_abort("Incomplete cap row.", class = "otc_schedule_columns")
  }

  cells <- \(i) xml2::xml_find_first(rows, sprintf("./td[%d]", i))
  year_cells <- cells(year)
  # Keep the year label, excluding nested annotations about contract triggers.
  if (any(grepl("option", rvest::html_text2(year_cells), ignore.case = TRUE))) {
    cli::cli_abort(
      "Unresolved option in the current schedule.",
      class = "otc_schedule_year"
    )
  }
  years <- xml2::xml_find_chr(year_cells, "normalize-space(text()[1])")
  amounts <- rvest::html_text2(cells(number))

  due <- rvest::html_elements(cash, "tbody tr.annual-cash")
  cash_years <- xml2::xml_find_all(cash, "./thead/tr/th") |>
    rvest::html_text2() |>
    utils::tail(-1L)
  values <- xml2::xml_find_all(due, "./td") |> rvest::html_text2()
  if (
    length(due) != 1L ||
      length(values) != length(cash_years) + 1L ||
      !identical(values[1], "Cash Due")
  ) {
    cli::cli_abort(
      "Expected one Cash Due cell per year.",
      class = "otc_schedule_cash"
    )
  }

  if (
    !length(years) ||
      !all(grepl("^[12][0-9]{3}$", years)) ||
      anyDuplicated(years) > 0L ||
      anyDuplicated(cash_years) > 0L ||
      !setequal(years, cash_years)
  ) {
    cli::cli_abort(
      "Cap and cash schedules must have the same unique calendar years.",
      class = "otc_schedule_year"
    )
  }

  tibble::tibble(
    year = as.integer(years),
    cap_number = otc_schedule_dollars(amounts),
    cash_due = otc_schedule_dollars(values[-1L][match(years, cash_years)])
  )
}

otc_schedule_dollars <- function(x) {
  x[x %in% c("", "--")] <- NA_character_
  dollars <- "^\\$(?:[0-9]+|[0-9]{1,3}(?:,[0-9]{3})+)$"
  if (any(!is.na(x) & !grepl(dollars, x, perl = TRUE))) {
    cli::cli_abort(
      "Expected whole dollar amounts in the current schedule.",
      class = "otc_schedule_amount"
    )
  }
  x
}
