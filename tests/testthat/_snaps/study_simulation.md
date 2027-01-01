# a simulation shows what it would run

    Code
      simulation(generate = sample_of, tasks = create_task(n = 1:2), analyse = centre,
      precision_measure = measure_count(500), methods = methods)
    Output
      A simulation with 2 settings with 2 methods each, until 500 datasets each:
        sample_of() and then centre()
      i To run it, save it in a file 'studies/<study>.R': see `run_simulations()`.
    Code
      simulation(generate = sample_of, tasks = create_task(n = 1), analyse = function(
        data) NULL, precision_measure = measure_mcse(0.1), first_datasets = 10)
    Output
      A simulation with 1 setting, until measure_mcse() is at most 0.1:
        sample_of() and then analyse()
      i To run it, save it in a file 'studies/<study>.R': see `run_simulations()`.

