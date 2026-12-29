# an error about the arguments says what is wrong and what to do

    Code
      run_plans(plan, workers = 1.5, budget = 1)
    Condition
      Error in `run_plans()`:
      ! `workers` must be a whole number, 0 or more.
    Code
      run_plans(plan, mode = "quick")
    Condition
      Error in `run_plans()`:
      ! `mode` must be one of "full", "estimate", "smoke", or "dry".
    Code
      run_plans(plan, mode = "dry")
    Condition
      Error in `run_plans()`:
      ! A dry run needs stand-ins in `replace`.
      i To try the real functions: `mode = "smoke"`.
    Code
      run_plans(plan, max_minute = 1)
    Condition
      Error in `run_plans()`:
      ! There is no argument `max_minute`.
      i Is it misspelled? Studies are given without a name.

