test_that("otc_player_ids() turns empty values into NA and renames IDs", {
  local_mocked_bindings(
    otc_player_ids_fetch = function(endpoint, api_key) {
      paste(readLines(test_path("fixtures", "player-ids.json")), collapse = "")
    }
  )
  out <- otc_player_ids(endpoint = "https://example.com", api_key = "key")

  expect_equal(out$otc_id, c(101L, 2002L))
  expect_equal(out$gsis_it_id, c(NA_character_, NA_character_))
  expect_equal(out$gsis_id, c("00-0012345", NA))
  expect_equal(out$pfr_id, c("KickFi00", "KickSe00"))
})

test_that("otc_player_ids() checks its credentials", {
  expect_snapshot(otc_player_ids(endpoint = "", api_key = "key"), error = TRUE)
  expect_snapshot(
    otc_player_ids(endpoint = "https://x.y", api_key = NULL),
    error = TRUE
  )
})
