# an error about the arguments says what is wrong and what to do

    Code
      run_simulations(study, workers = 1.5, budget = 1)
    Condition
      Error in `run_simulations()`:
      ! `workers` must be a whole number, 0 or more.
    Code
      run_simulations(study, mode = "quick")
    Condition
      Error in `run_simulations()`:
      ! `mode` must be one of "full", "estimate", "smoke", or "dry".
    Code
      run_simulations(study, mode = "dry")
    Condition
      Error in `run_simulations()`:
      ! A dry run needs stand-ins in `dry_replacements`.
      i To try the real functions: `mode = "smoke"`.
    Code
      run_simulations(study, max_minute = 1)
    Condition
      Error in `run_simulations()`:
      ! There is no argument `max_minute`.
      i Is it misspelled? Studies are given without a name.

