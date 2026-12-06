# otc_player_ids() checks its credentials

    Code
      otc_player_ids(endpoint = "", api_key = "key")
    Condition
      Error in `otc_player_ids()`:
      ! `endpoint` must be a single string, not the empty string "".

---

    Code
      otc_player_ids(endpoint = "https://x.y", api_key = NULL)
    Condition
      Error in `otc_player_ids()`:
      ! `api_key` must be a single string, not `NULL`.

