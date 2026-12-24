# This file loads and releases OTC contract data
# It is meant to be run in an github action to automate data updates

player_details <- nflreadr::rds_from_url(
  "https://github.com/nflverse/nflverse-data/releases/download/contracts/otc_player_details.rds"
)

# Load OTC Player ID data and join gsis_ids
player_ids <- nflreadr::rds_from_url(
  "https://github.com/nflverse/nflverse-data/releases/download/players_components/otc_players.rds"
)
id_map <- player_ids$gsis_id |> rlang::set_names(player_ids$otc_id)

# Parses character columns of a nested list column that contain $ or % signs
# into numbers, for compatibility with arrow. Unnesting first means a column is
# parsed for all players as soon as any player has a $ or % in it, so the
# nested tibbles end up with consistent types.
# After this step, there won't be any NULL rows in `col`. Instead, there will
# be nested tibbles with 1 row containing all NA.
parse_money_columns <- function(df, col) {
  prefix <- paste0(col, "_")
  has <- function(pattern) {
    \(x) is.character(x) && any(stringr::str_detect(x, pattern), na.rm = TRUE)
  }
  df |>
    tidyr::unnest(dplyr::all_of(col), keep_empty = TRUE, names_sep = "_") |>
    dplyr::mutate(
      # $ amounts in millions
      dplyr::across(
        dplyr::starts_with(prefix) & dplyr::where(has("\\$")),
        \(x) readr::parse_number(x) / 1e6
      ),
      # percentages as shares
      dplyr::across(
        dplyr::starts_with(prefix) & dplyr::where(has("%")),
        \(x) readr::parse_number(x, na = "--") / 100
      )
    ) |>
    tidyr::nest(
      "{col}" := dplyr::starts_with(prefix),
      .names_sep = "_"
    )
}

player_details_parsed <- player_details |>
  parse_money_columns("season_history") |>
  parse_money_columns("contract_history") |>
  # player url would be duplicated so we drop it here
  dplyr::select(-player_url)

contracts <- rotc::otc_historical_contracts_all()
contracts$gsis_id <- id_map[as.character(contracts$otc_id)]

save <- dplyr::left_join(contracts, player_details_parsed, by = "otc_id")

nflversedata::nflverse_save(
  data_frame = save,
  file_name = "historical_contracts",
  nflverse_type = "Historical Contract Data from OverTheCap.com",
  release_tag = "contracts",
  file_types = c("rds", "parquet")
)

# The csv is for our Julia package NFLData.jl, because Parquet2.jl can't read the
# list columns of the parquet file. csv can't hold the nested season_history and
# contract_history either, so it's saved separately without them.
nflversedata::nflverse_save(
  data_frame = dplyr::select(save, !dplyr::where(is.list)),
  file_name = "historical_contracts",
  nflverse_type = "Historical Contract Data from OverTheCap.com",
  release_tag = "contracts",
  file_types = "csv.gz"
)

cli::cli_alert_success("DONE!")
