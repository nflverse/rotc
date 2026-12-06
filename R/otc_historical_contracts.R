#' Scrape Historical Contracts By Position
#'
#' @param position A valid character string naming the position to scrape
#'   historical contracts for.
#'
#' @return A tibble with one row per contract. Money columns are in millions
#'   of dollars and `apy_cap_pct` is a share (0.245 means 24.5 %).
#' @export
#'
#' @examples
#' \donttest{
#' otc_historical_contracts("QB")
#' }
otc_historical_contracts <- function(
  position = c(
    "QB",
    "RB",
    "FB",
    "WR",
    "TE",
    "LT",
    "LG",
    "C",
    "RG",
    "RT",
    "IDL",
    "ED",
    "LB",
    "CB",
    "S",
    "K",
    "P",
    "LS"
  )
) {
  position <- rlang::arg_match(position)

  cli::cli_progress_step("Scrape {.val {position}}")

  html_scrape <- otc_html(
    paste0(otc_base_url, "/contract-history/", available_positions[[position]])
  )
  table_node <- xml2::xml_find_first(html_scrape, ".//table")
  row_info <- otc_table_rows(table_node)

  tbl <- rvest::html_table(table_node) |>
    janitor::clean_names()

  if (nrow(tbl) != nrow(row_info)) {
    cli::cli_abort(
      "Table for {.val {position}} has {nrow(tbl)} row{?s} but {nrow(row_info)}
      player row{?s}. The page layout of OverTheCap may have changed."
    )
  }

  money_cols <- c(
    "value",
    "apy",
    "guaranteed",
    "inflated_value",
    "inflated_apy",
    "inflated_guaranteed"
  )
  # Checked before empty columns are dropped, because a column without any
  # values for a position is no layout change.
  missing_cols <- setdiff(
    c(
      "player",
      "team",
      "year_signed",
      "years",
      money_cols,
      "apy_as_percent_of_cap_at_signing"
    ),
    names(tbl)
  )
  if (length(missing_cols) > 0) {
    cli::cli_abort(
      "Table for {.val {position}} has no {cli::qty(missing_cols)}column{?s}
      {.field {missing_cols}}.
      The page layout of OverTheCap may have changed."
    )
  }

  tbl <- tbl |>
    janitor::remove_empty("cols") |>
    dplyr::rename(apy_cap_pct = apy_as_percent_of_cap_at_signing) |>
    dplyr::mutate(
      dplyr::across(dplyr::where(is.character), \(x) dplyr::na_if(x, "")),
      dplyr::across(
        dplyr::any_of(c(money_cols, "apy_cap_pct")),
        readr::parse_number
      ),
      dplyr::across(dplyr::any_of(money_cols), \(x) x / 1e6),
      apy_cap_pct = apy_cap_pct / 100,
      position = position,
      player_page = row_info$player_page,
      otc_id = row_info$otc_id,
      is_active = row_info$row_class %in% "active",
      year_signed = as.integer(year_signed),
      years = as.integer(years)
    ) |>
    dplyr::relocate(player, position, team, is_active)

  otc_as_nflverse_data(tbl, "Historical Contract Data from OverTheCap.com")
}

#' Scrape Historical Contracts for Multiple Positions
#'
#' @description This is a wrapper around [otc_historical_contracts()] that
#'   scrapes and binds multiple positions.
#'
#' @param positions A character vector with valid position names forwarded to
#'   [otc_historical_contracts()]. Defaults to all positions.
#'
#' @return A tibble
#' @export
#'
#' @examples
#' \donttest{
#' otc_historical_contracts_all(c("QB", "K"))
#' }
otc_historical_contracts_all <- function(positions = NULL) {
  if (is.null(positions)) {
    positions <- names(available_positions)
  }
  # before the first scrape, so a typo doesn't fail after several positions
  positions <- rlang::arg_match(
    positions,
    names(available_positions),
    multiple = TRUE
  )
  out <- purrr::map(positions, otc_historical_contracts) |>
    purrr::list_rbind()
  otc_as_nflverse_data(out, "Historical Contract Data from OverTheCap.com")
}
