test_that("otc_request() identifies rotc and retries", {
  req <- otc_request("https://overthecap.com/x")

  expect_equal(req$url, "https://overthecap.com/x")
  expect_match(req$options$useragent, "^rotc ")
  expect_equal(req$policies$retry_max_tries, 5)
})

test_that("otc_request() allows two requests per second in any url", {
  # A closed local port fails at once, but only after the throttle waited.
  # httr2 lets single requests through back to back, only the rate holds:
  # the first of 4 uses the one token, the other 3 wait for 1.5 s of refill.
  urls <- c("http://127.0.0.1:1/a", "http://localhost:1/b")
  attempt <- \(url) try(httr2::req_perform(otc_request(url)), silent = TRUE)
  elapsed <- suppressMessages(
    system.time(
      for (url in rep(urls, 2)) {
        attempt(url)
      }
    )[["elapsed"]]
  )

  expect_gte(elapsed, 1)
  expect_contains(httr2::throttle_status()$realm, "https://overthecap.com")
})

test_that("otc_html() returns parsed html from overthecap.com", {
  skip_if_no_otc()
  out <- otc_html("https://overthecap.com/rookie-class-evaluation")

  expect_s3_class(out, "xml_document")
})

test_that("otc_as_nflverse_data() adds class and attributes", {
  out <- otc_as_nflverse_data(data.frame(x = 1), "Some type")

  expect_s3_class(out, c("nflverse_data", "tbl_df"))
  expect_equal(attr(out, "nflverse_type"), "Some type")
  expect_s3_class(attr(out, "nflverse_timestamp"), "POSIXct")
})

test_that("otc_table_rows() reads links and classes per row", {
  table_node <- xml2::read_html(
    '<table>
      <tr><th>Player</th></tr>
      <tr class="active"><td><a href="/player/a-b/12/">A B</a></td></tr>
      <tr><td>No link</td></tr>
    </table>'
  ) |>
    xml2::xml_find_first(".//table")

  expect_equal(
    otc_table_rows(table_node),
    tibble::tibble(
      player_page = c("https://overthecap.com/player/a-b/12/", NA),
      otc_id = c(12L, NA),
      row_class = c("active", NA)
    )
  )
})

test_that("otc_id_from_url() reads the ID with and without trailing slash", {
  expect_equal(
    otc_id_from_url(c(
      "https://overthecap.com/player/joe-burrow/8741/",
      "https://overthecap.com/player/jared-goff/4714",
      "/player/player-2/55/",
      NA
    )),
    c(8741L, 4714L, 55L, NA)
  )
})
