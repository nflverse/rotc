# otc_historical_contracts() errors on unknown positions

    Code
      otc_historical_contracts("XY")
    Condition
      Error in `otc_historical_contracts()`:
      ! `position` must be one of "QB", "RB", "FB", "WR", "TE", "LT", "LG", "C", "RG", "RT", "IDL", "ED", "LB", "CB", "S", "K", "P", or "LS", not "XY".

# otc_historical_contracts() errors if the table layout changes

    Code
      suppressMessages(otc_historical_contracts("K"))
    Condition
      Error in `otc_historical_contracts()`:
      ! Table for "K" has no columns value, apy, guaranteed, inflated_value, inflated_apy, inflated_guaranteed, and apy_as_percent_of_cap_at_signing. The page layout of OverTheCap may have changed.

---

    Code
      suppressMessages(otc_historical_contracts("K"))
    Condition
      Error in `otc_historical_contracts()`:
      ! Table for "K" has 2 rows but 1 player row. The page layout of OverTheCap may have changed.

# otc_historical_contracts_all() checks positions before scraping

    Code
      otc_historical_contracts_all(c("K", "XY"))
    Condition
      Error in `otc_historical_contracts_all()`:
      ! `positions` must be one of "QB", "RB", "FB", "WR", "TE", "LT", "LG", "C", "RG", "RT", "IDL", "ED", "LB", "CB", "S", "K", "P", or "LS", not "XY".

---

    Code
      otc_historical_contracts_all(1)
    Condition
      Error in `otc_historical_contracts_all()`:
      ! `positions` must be a character vector, not the number 1.

