# a simulation shows what it would run

    Code
      simulation(create_design(n = 1:2), sample_of, centre, datasets_needed = 500,
      methods = methods)
    Output
      A simulation with 2 tasks with 2 methods each, until 500 datasets each:
        sample_of() and then centre()
      i To run it, save it in a file 'studies/<study>.R': see `run_simulations()`.
    Code
      simulation(create_design(n = 1), sample_of, function(data) NULL, stop_rule = mcse_of_means,
      target = 0.1, first_datasets = 10)
    Output
      A simulation with 1 task, until mcse_of_means() is at most 0.1:
        sample_of() and then analyse()
      i To run it, save it in a file 'studies/<study>.R': see `run_simulations()`.

