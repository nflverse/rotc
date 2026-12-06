#' Retrieve player ID mappings
#'
#' @description Loads OverTheCap's player ID mapping from a private endpoint.
#'   Needs credentials that OverTheCap shares with nflverse.
#'
#' @param endpoint endpoint (defaults to environment variable
#'   `OTC_PLAYERID_ENDPOINT`)
#' @param api_key api key (defaults to environment variable `OTC_API_KEY`)
#'
#' @return A data frame with one row per player. Empty strings and zeros are
#'   turned into `NA`.
#' @export
otc_player_ids <- function(
  endpoint = Sys.getenv("OTC_PLAYERID_ENDPOINT"),
  api_key = Sys.getenv("OTC_API_KEY")
) {
  check_string(endpoint, allow_empty = FALSE)
  check_string(api_key, allow_empty = FALSE)

  otc_player_ids_fetch(endpoint, api_key) |>
    jsonlite::fromJSON() |>
    dplyr::mutate(dplyr::across(
      dplyr::everything(),
      \(x) replace(x, x %in% c("", 0), NA)
    )) |>
    dplyr::rename(
      gsis_it_id = gsis_id,
      gsis_id = gsis_player_id
    )
}

# Returns the response body as a JSON string
otc_player_ids_fetch <- function(endpoint, api_key) {
  httr2::request(endpoint) |>
    httr2::req_auth_bearer_token(api_key) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform() |>
    httr2::resp_body_string()
}
