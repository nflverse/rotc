# rotc (development version)

* New `otc_rookie_classes()` scrapes OverTheCap's rookie class evaluation.
* All requests to OverTheCap now go through one helper. It sends a `rotc` user
  agent and keeps requests at no more than two per second on average across a
  session, so bulk scrapes no longer need a manual `Sys.sleep()` between pages.
* `otc_historical_contracts()` now reads player links and active status from
  each table row, so `otc_id`s can no longer shift if OTC adds player links
  elsewhere on the page. It errors if the table and its rows don't match.
* `otc_historical_contracts_all()` was defined twice, once in an unfinished
  team contracts file. That duplicate is gone.
* Exported functions check their arguments with rlang's standalone `check_*()` helpers.
* Removed the dependency on stringi.
* Added tests. Parsing is tested offline against hand-written HTML, and one live test per scraper catches layout changes on OverTheCap.
* Added agent instructions (`AGENTS.md`) and air and jarl configs, adapted from nflverse-games.
* `historical_contracts` is also released as .csv.gz again, without the nested columns `season_history` and `contract_history`.

# rotc 0.3.1

* Added `contract_history` to player details.
