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

  tbls <- otc_html(paste0(otc_base_url, "/rookie-class-evaluation")) |>
    rvest::html_table()

  if (length(tbls) < 2) {
    cli::cli_abort(
      "Expected 2 tables on the rookie class evaluation page, found
      {length(tbls)}. The page layout of OverTheCap may have changed."
    )
  }

  snaps <- otc_rookie_table(tbls[[1]], "snap_index")
  vested_contracts <- otc_rookie_table(tbls[[2]], "vested_contracts")

  out <- snaps |>
    dplyr::left_join(vested_contracts, by = c("team", "year"))

  otc_as_nflverse_data(out, "Rookie Class Evaluation from OverTheCap.com")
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
