#' Scrape OTC Rookie Class Evaluation Metrics
#'
#' @description Scrapes OverTheCap's
#'   [rookie class evaluation](https://overthecap.com/rookie-class-evaluation)
#'   page, which rates each team's draft classes by year.
#'
#' @return A tibble with one row per team and draft class year and the columns
#'   - `team`: team nickname.
#'   - `year`: draft class year.
#'   - `snap_index`: OTC's snap index of that draft class.
#'   - `vested_contracts`: the number of players from that draft class who
#'     reached a second contract.
#' @export
#'
#' @examples
#' \donttest{
#' otc_rookie_classes()
#' }
otc_rookie_classes <- function() {
  cli::cli_progress_step("Scrape rookie class evaluation")

  html_scrape <- otc_html(paste0(otc_base_url, "/rookie-class-evaluation"))

  snaps <- html_scrape |>
    otc_rookie_find_table("Snap Indices") |>
    otc_rookie_table("snap_index")
  vested_contracts <- html_scrape |>
    otc_rookie_find_table("Vested Veteran Contracts") |>
    otc_rookie_table("vested_contracts")

  out <- snaps |>
    dplyr::left_join(vested_contracts, by = c("team", "year"))

  otc_as_nflverse_data(out, "Rookie Class Evaluation from OverTheCap.com")
}

# Both tables of the page have the same shape, so they are found by their
# heading, not by their position on the page: the first table whose closest
# heading above it is `heading`.
otc_rookie_find_table <- function(html_scrape, heading, call = caller_env()) {
  table_node <- xml2::xml_find_first(
    html_scrape,
    sprintf(
      ".//table[preceding-sibling::h4[1][normalize-space() = '%s']]",
      heading
    )
  )
  if (inherits(table_node, "xml_missing")) {
    cli::cli_abort(
      "Found no table under the heading {.val {heading}} on the rookie class
      evaluation page. The page layout of OverTheCap may have changed.",
      call = call
    )
  }
  rvest::html_table(table_node)
}

# Pivots one of the wide team x year tables of the rookie class evaluation page
otc_rookie_table <- function(tbl, values_to) {
  tbl |>
    janitor::remove_empty("cols") |>
    janitor::clean_names() |>
    dplyr::filter(!team %in% c("Average", "Median")) |>
    dplyr::select(team, dplyr::matches("^x[0-9]{4}$")) |>
    tidyr::pivot_longer(
      -team,
      names_to = "year",
      names_prefix = "x",
      names_transform = as.integer,
      values_to = values_to
    )
}
