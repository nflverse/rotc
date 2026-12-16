#' Scrape Player Details
#'
#' @param player_url A valid OverTheCap player url
#'
#' @return A one-row tibble with the player's bio, draft details, and the list
#'   columns `season_history` and `contract_history`. When season history is
#'   missing, the current contract and cash flow tables supply `season_history`.
#'   For these rows, `cash_paid` is the cash due for the year, and unlike the
#'   season history table they have no `"Total"` row. If the tables
#'   cannot be matched, the function warns and leaves `season_history` NULL.
#'   Returns an empty tibble if the page has neither history. Undrafted players
#'   get their entry year in `draft_year` and their first team in `draft_team`.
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

  if (is.null(season_history)) {
    season_history <- otc_current_history(
      html_scrape,
      contract_history,
      player_url
    )
  }

  if (is.null(season_history) && is.null(contract_history)) {
    cli::cli_alert_info("No relevant data for {.url {player_url}}")
    return(tibble::tibble())
  }

  histories <- tibble::tibble(
    season_history = list(season_history),
    contract_history = list(contract_history),
    player_url = player_url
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

  # no bio at all: return histories only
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

# Read the body separately so a multi-row header cannot hide the first season.
otc_current_history <- function(html, contract_history, player_url) {
  contract <- rvest::html_elements(html, "table.current-contract")
  cash <- rvest::html_elements(html, "table.cash-flow-table")
  if (!length(contract) && !length(cash)) {
    return(NULL)
  }

  unavailable <- function(reason) {
    cli::cli_warn(
      c(
        "Could not read season history from the current contract at {.url {player_url}}.",
        "x" = reason
      ),
      class = "otc_current_history_warning"
    )
    NULL
  }

  active <- which(contract_history[["status"]] == "Active")
  team <- unique(contract_history[["team"]][active])
  if (
    length(contract) != 1L ||
      length(cash) != 1L ||
      length(team) != 1L ||
      is.na(team) ||
      !nzchar(team)
  ) {
    return(unavailable(
      "Expected one current contract, cash flow table and team."
    ))
  }

  headers <- xml2::xml_find_all(contract, "./thead/tr[1]/th")
  classes <- strsplit(xml2::xml_attr(headers, "class", default = ""), "\\s+")
  spans <- xml2::xml_attr(headers, "colspan", default = "1")
  spans <- suppressWarnings(as.integer(spans))
  rows <- xml2::xml_find_all(contract, "./tbody/tr")
  if (
    !length(rows) ||
      anyNA(spans) ||
      any(spans < 1L) ||
      any(xml2::xml_find_num(rows, "count(./td)") != sum(spans)) ||
      length(xml2::xml_find_all(rows, "./td[@colspan or @rowspan]")) > 0L
  ) {
    return(unavailable("The contract rows do not match the header."))
  }

  # Bonus and guarantee columns vary by contract. Ignore unrelated columns.
  fields <- c(
    year = "year",
    base_salary = "base-salary",
    prorated_bonus = "prorated-bonus",
    roster_bonus = "regular-roster-bonus",
    guaranteed_salary = "salary-guarantees",
    cap_number = "cap-number",
    cap_percent = "cap-percentage"
  )
  history <- list()
  for (field in names(fields)) {
    pos <- which(vapply(classes, \(x) fields[[field]] %in% x, logical(1)))
    if (!length(pos)) {
      next
    }
    if (length(pos) != 1L || spans[pos] != 1L) {
      return(unavailable("A contract column is ambiguous."))
    }
    col <- sum(spans[seq_len(pos)])
    cells <- xml2::xml_find_first(rows, sprintf("./td[%d]", col))
    history[[field]] <- if (field == "year") {
      # A year can contain an additional note about a contract trigger.
      xml2::xml_find_chr(cells, "normalize-space(text()[1])")
    } else {
      rvest::html_text2(cells)
    }
  }

  # Cash Due runs across the page. Match by year even when the order differs.
  # Players who were paid under earlier deals, such as practice squad
  # contracts, also have an "Old Money" column, which is not a season.
  due <- rvest::html_elements(cash, "tbody tr.annual-cash")
  years <- xml2::xml_find_all(cash, "./thead/tr/th[position() > 1]") |>
    rvest::html_text2()
  due_cells <- rvest::html_text2(xml2::xml_find_all(due, "./td"))
  if (
    is.null(history$year) ||
      is.null(history$cap_number) ||
      length(due) != 1L ||
      length(due_cells) != length(years) + 1L ||
      !identical(due_cells[1], "Cash Due")
  ) {
    return(unavailable(
      "Expected a cap number column and one Cash Due row."
    ))
  }
  is_season <- grepl("^[0-9]{4}$", years)
  cash_due <- due_cells[-1L][is_season]
  years <- years[is_season]
  if (
    !all(grepl("^[0-9]{4}$", history$year)) ||
      anyDuplicated(years) > 0L ||
      anyDuplicated(history$year) > 0L ||
      !setequal(years, history$year)
  ) {
    return(unavailable("The cash flow years do not match the contract."))
  }

  history$cash_paid <- cash_due[match(history$year, years)]
  for (field in setdiff(names(history), c("year", "cap_percent"))) {
    amounts <- history[[field]]
    amounts[amounts %in% c("", "--")] <- NA_character_
    valid <- is.na(amounts) |
      grepl("^[$]([0-9]+|[0-9]{1,3}(,[0-9]{3})+)$", amounts)
    if (!all(valid)) {
      return(unavailable("A contract amount is not a dollar value."))
    }
    history[[field]] <- amounts
  }

  history$team <- team
  tibble::as_tibble(history) |>
    dplyr::relocate("team", .after = "year")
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
