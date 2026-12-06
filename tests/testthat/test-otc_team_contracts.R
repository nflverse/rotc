test_that("otc_team_contracts() is not implemented yet", {
  expect_snapshot(otc_team_contracts("bills"), error = TRUE)
})
