# Releases the player details written by data-raw/scrape_otc_player_details.R
details_file <- Sys.getenv("OTC_DETAILS_FILE", "otc_player_details_update.rds")

save <- readRDS(details_file)

# only rds because this file is for internal use
nflversedata::nflverse_save(
  data_frame = save,
  file_name = "otc_player_details",
  nflverse_type = "OverTheCap.com Player Details",
  release_tag = "contracts",
  file_types = "rds"
)

cli::cli_alert_success("DONE!")
