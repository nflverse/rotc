# Live tests against overthecap.com catch layout changes on OTC's side
skip_if_no_otc <- function() {
  skip_on_cran()
  skip_if_offline("overthecap.com")
}

# Serves a hand-written fixture instead of an OTC page
local_otc_fixture <- function(file, env = parent.frame()) {
  local_mocked_bindings(
    otc_html = \(url) xml2::read_html(test_path("fixtures", file)),
    .env = env
  )
}
