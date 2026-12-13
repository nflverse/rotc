#' Scrape Player Details
#'
#' @param player_url A valid OverTheCap player url
#'
#' @return A one-row tibble with the player's bio, draft details, and the list
#'   columns `season_history`, `contract_history` and `current_schedule`.
#'   For players without season history, the schedule contains `year`,
#'   `cap_number` and `cash_due` with amounts as dollar strings. Scheduled
#'   cash is distinct from cash paid. The schedule is NULL when season history
#'   exists or neither schedule table is present. Incomplete or ambiguous
#'   tables raise an error. Returns an empty tibble if no data is available.
#'   Undrafted players get their entry year in `draft_year` and their first
#'   team in `draft_team`.
#' @export
#'
#' @examples
#' \donttest{
#'   otc_player_details("https://overthecap.com/player/aaron-rodgers/1085/")
#' }
otc_player_details <- function(player_url) {
  check_string(player_url, allow_empty = FALSE)

  # Pages worth testing against when OTC changes its layout:
  # active:           https://overthecap.com/player/brock-purdy/10307/
  # inactive:         https://overthecap.com/player/brett-favre/6357/
  # undrafted:        https://overthecap.com/player/kyle-spalding/9822/
  # no draft details: https://overthecap.com/player/matt-szymanski/2933/

  cli::cli_progress_step("Scrape {.url {player_url}}")

  html_scrape <- otc_html(player_url)

  season_history <-
    xml2::xml_find_all(
      html_scrape,
      ".//*[@class = 'contract salary-cap-history player-new']"
    ) |>
    rvest::html_table() |>
    purrr::pluck(1) |>
    otc_clean_history()

  contract_history <-
    xml2::xml_find_all(
      html_scrape,
      ".//h4[text()='Contract History']/following-sibling::table"
    ) |>
    rvest::html_table() |>
    purrr::pluck(1) |>
    otc_clean_history()

  schedule <- if (is.null(season_history)) {
    otc_current_schedule(html_scrape)
  }

  if (
    is.null(season_history) && is.null(contract_history) && is.null(schedule)
  ) {
    cli::cli_alert_info("No relevant data for {.url {player_url}}")
    return(tibble::tibble())
  }

  histories <- tibble::tibble(
    season_history = list(season_history),
    contract_history = list(contract_history),
    player_url = player_url,
    current_schedule = list(schedule)
  )

  # Active players have their bio in "league-entry-info", inactive players in
  # "player-bio inactive-fg". Each item reads like "College: Iowa State".
  bio <- xml2::xml_find_all(html_scrape, ".//*[@class = 'league-entry-info']")
  if (length(bio) == 0) {
    bio <- xml2::xml_find_all(
      html_scrape,
      ".//*[@class = 'player-bio inactive-fg']"
    )
  }
  bio_items <- bio |>
    xml2::xml_contents() |>
    xml2::xml_text()
  bio_items <- bio_items[stringr::str_detect(bio_items, ": ")]

  # No bio on this page
  if (length(bio_items) == 0) {
    return(histories)
  }

  bio_items <- stringr::str_split_fixed(bio_items, ": ", n = 2)
  bio_items[, 2] |>
    rlang::set_names(bio_items[, 1]) |>
    as.list() |>
    tibble::as_tibble(.name_repair = "unique_quiet") |>
    janitor::clean_names() |>
    otc_parse_entry() |>
    dplyr::bind_cols(histories)
}

otc_clean_history <- function(df) {
  if (is.null(df) || nrow(df) == 0L) {
    return(NULL)
  }
  df |>
    janitor::remove_empty("cols") |>
    janitor::clean_names()
}

# Turns "2005 Draft, Round 1, #24 overall (Packers)" or
# "2021 Undrafted Free Agent  (Chargers)" into draft columns.
otc_parse_entry <- function(df) {
  entry <- if ("entry" %in% colnames(df)) df$entry else NA_character_
  parts <- stringr::str_split_fixed(entry, ", ", n = 3)
  first_int <- \(x) as.integer(stringr::str_extract(x, "[:digit:]+"))
  df |>
    dplyr::select(-dplyr::any_of("entry")) |>
    dplyr::mutate(
      draft_year = first_int(parts[, 1]),
      draft_round = first_int(parts[, 2]),
      draft_overall = first_int(parts[, 3]),
      draft_team = stringr::str_extract(entry, "(?<=\\()[:[:alnum:]:]+(?=\\))")
    )
}
