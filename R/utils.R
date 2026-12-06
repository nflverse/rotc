otc_base_url <- "https://overthecap.com"

# Builds a request to OverTheCap with the settings every scraper in this
# package shares: an identifying user agent, retries, and a throttle that keeps
# us at no more than two requests per second on average across all calls in a
# session. It's a token bucket, so now and then two requests go out back to
# back, but the average holds. The throttle replaces manual `Sys.sleep()` calls
# in bulk scrapes. It only waits as long as needed, so a request that already
# took a while isn't followed by an extra fixed pause.
otc_request <- function(url) {
  httr2::request(url) |>
    httr2::req_user_agent("rotc (https://github.com/nflverse/rotc)") |>
    httr2::req_throttle(
      capacity = 1,
      fill_time_s = 0.5,
      realm = otc_base_url
    ) |>
    httr2::req_retry(max_tries = 5)
}

otc_html <- function(url) {
  otc_request(url) |>
    httr2::req_perform() |>
    httr2::resp_body_html()
}

otc_as_nflverse_data <- function(df, type) {
  structure(
    tibble::as_tibble(df),
    class = c("nflverse_data", "tbl_df", "tbl", "data.table", "data.frame"),
    nflverse_timestamp = Sys.time(),
    nflverse_type = type
  )
}

# Players' url, otc_id and row class (e.g. "active") from the rows of an OTC
# html table. Reading these per row keeps them aligned with
# `rvest::html_table()` output even if the page has player links outside the
# table.
otc_table_rows <- function(table_node) {
  rows <- xml2::xml_find_all(table_node, ".//tr[td]")
  hrefs <- rows |>
    rvest::html_element("a[href*='/player/']") |>
    rvest::html_attr("href")
  tibble::tibble(
    player_page = ifelse(
      is.na(hrefs),
      NA_character_,
      paste0(otc_base_url, hrefs)
    ),
    otc_id = otc_id_from_url(hrefs),
    row_class = xml2::xml_attr(rows, "class")
  )
}

otc_id_from_url <- function(url) {
  as.integer(stringr::str_extract(url, "(?<=/)[:digit:]+(?=/?$)"))
}
