# an error about the arguments says what is wrong and what to do

    Code
      run_study(study, workers = 1.5, budget = 1)
    Condition
      Error in `simulation()`:
      ! `workers` must be a whole number, 0 or more.
    Code
      run_study(study, mode = "quick")
    Condition
      Error in `simulation()`:
      ! `mode` must be one of "full", "estimate", "smoke", or "dry".
    Code
      run_study(study, mode = "dry")
    Condition
      Error in `simulation()`:
      ! A dry run needs stand-ins in `dry_replacements`.
      i To try the real functions: `mode = "smoke"`.

