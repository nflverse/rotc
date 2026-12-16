# otc_player_details() warns when the current contract can't be matched

    Code
      out <- suppressMessages(otc_player_details("https://example.com/player/new/5/"))
    Condition
      Warning:
      Could not read season history from the current contract at <https://example.com/player/new/5/>.
      x The cash flow years do not match the contract.

# otc_player_details() checks player_url

    Code
      otc_player_details(c("a", "b"))
    Condition
      Error in `otc_player_details()`:
      ! `player_url` must be a single string, not a character vector.

