# otc_historical_contracts() errors on unknown positions

    Code
      otc_historical_contracts("XY")
    Condition
      Error in `otc_historical_contracts()`:
      ! `position` must be one of "QB", "RB", "FB", "WR", "TE", "LT", "LG", "C", "RG", "RT", "IDL", "ED", "LB", "CB", "S", "K", "P", or "LS", not "XY".

# otc_historical_contracts_all() checks positions

    Code
      otc_historical_contracts_all(1)
    Condition
      Error in `otc_historical_contracts_all()`:
      ! `positions` must be a character vector or `NULL`, not the number 1.

