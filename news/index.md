# Changelog

## SimScheduler (development version)

- The help pages and the README are checked as British English.

## SimScheduler 0.3.0

- New
  [`watch_progress()`](https://dm-k1.github.io/SimScheduler/reference/watch_progress.md):
  a live view of a run, in a second terminal. At the top is the whole
  run, and below it a line for each task that is running and what
  happened, newest first. It only reads small files, so the run does not
  notice it. It also works on a server.
- The messages of a run are clearer. Each has the time. There is one
  when a group is done, needs more or has a dataset that failed, and a
  summary every minute, also when nothing finished. `report_minutes` in
  [`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md)
  says how often.
- The time that is left is “not known yet” until every task is timed,
  and “at least” while a group can still need more. It was far too short
  before. An estimate gives two times: its own, and that of the full run
  after it.
- `progress/` has two more files per study, for
  [`watch_progress()`](https://dm-k1.github.io/SimScheduler/reference/watch_progress.md):
  `<study>.dcf` about the run and `<study>.log` with what happened. The
  table `<study>.csv` has six more columns at the end, with what each
  task does now. What
  [`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md)
  returns is the same.
- A run no longer stops when a file in `progress/` cannot be written.
- Saved batches are the same as in 0.2.1, and still count.

## SimScheduler 0.2.1

- A global variable of the session no longer counts as code of a study.
  With a column of the same name, as in `dplyr::select(data, seed)`,
  reading results warned that the code had changed, and a run stopped.
- With `workers = 0`,
  [`run_one()`](https://dm-k1.github.io/SimScheduler/reference/run_one.md)
  and
  [`rerun_batch()`](https://dm-k1.github.io/SimScheduler/reference/read_batch.md),
  a study no longer finds the global variables of the session, as it
  already was on workers. What a study uses must be in its file.
- Batches that were saved while there was such a variable can report it
  once more. Name it in `accept` to keep them.
- With `budget = 0` nothing new starts, also when the datasets are so
  fast that the clock says 0 seconds. Then the whole study could run.
- `budget = NULL` is no limit, as `Inf` was already. Leaving `budget`
  out is still an error.

## SimScheduler 0.2.0

### A study is one file

- Breaking change: a study is now one R file that ends with
  [`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md):
  the design, the functions, and when to stop. There is no plan any
  more: `create_plan()`, `write_plan()` and the folder `plan/` are gone.
  A wrong name or an argument that no function has is an error as soon
  as the file is read.
- To change a study of version 0.1.0:
  - the columns `arg_...` become
    [`create_design()`](https://dm-k1.github.io/SimScheduler/reference/create_design.md),
    without `arg_`, and the columns `label_...` stay as they are;
  - `generate`, `analyse` and `methods` are the functions themselves,
    and not their names as text;
  - `target_type` is `stop_rule`, the function itself; `first` is
    `first_datasets`; `target` and `batch` stay;
  - your own function for the precision takes `(results)` and returns
    only the precision. It can also take `target`, and return a data
    frame with `precision` and `target`, but no `needed` any more;
  - `target_type` `mcse` is `stop_rule = mcse_of_means`, and `count` is
    a fixed number, `datasets_needed = 500`;
  - the function `summarise_study()` can have any name: `summarise =`.

  With the same names of the file, the `generate` function, its
  arguments and the methods, all random numbers stay the same, and saved
  batches of 0.1.0 still count.
- Breaking change:
  [`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md)
  replaces `run_plans()`, and
  [`summarise_results()`](https://dm-k1.github.io/SimScheduler/reference/read_results.md)
  replaces `summarise_plan()`.
  [`read_study()`](https://dm-k1.github.io/SimScheduler/reference/read_study.md)
  gives `tasks` in place of `plan`.
- Breaking change: `measured_together` is gone. The methods of a row are
  still measured together.
- Breaking change: the column `target_type` of the progress table is
  called `stop_rule`.
- Breaking change: `datasets_needed()` is called
  [`needed_for_mcse()`](https://dm-k1.github.io/SimScheduler/reference/needed_for_mcse.md).
  SimScheduler uses it itself, unless you give
  [`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md)
  another function in `datasets_needed`.
- `small` in
  [`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md)
  is a small design, for `mode = "smoke"` and `"dry"`.
- `accept` in
  [`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md)
  keeps the saved batches after a change in the code that cannot affect
  them.

### Other changes

- The results never replace what the design says. A result with the name
  of an argument, a label, `method`, `task`, `dataset` or `master_seed`
  is an error now, that names it.
- A result called `target`, `first`, `batch`, `methods` or `target_type`
  is no longer left out of `results/per_dataset/`.
- An argument of the design is an error when R would take it for another
  one: `n` for `n_draws`, in a function that also has `...`.
- A design with a formula, a fitted model, a function or a date is an
  error. It became text.
- [`run_one()`](https://dm-k1.github.io/SimScheduler/reference/run_one.md)
  refuses more than one dataset or task, and a number that is not whole.
- [`read_results()`](https://dm-k1.github.io/SimScheduler/reference/read_results.md),
  [`summarise_results()`](https://dm-k1.github.io/SimScheduler/reference/read_results.md)
  and
  [`save_results()`](https://dm-k1.github.io/SimScheduler/reference/read_results.md)
  warn when the code has changed since the results were made. They gave
  the old numbers without saying so.
- A run that ends before a study is done, or that refuses changed code,
  says that the files in `results/` are older ones.
- A dataset for which `measured` has no rows was silently not in the
  results. Now a warning counts them.
- The code of a study is compared with
  [`cached::cached_changed()`](https://dm-k1.github.io/cached/reference/cached_changed.html),
  so cached 0.3.0 or newer is needed.
- The progress message also counts datasets, so it moves while a group
  is busy. It says “at least” when more can be needed than is known now,
  and how many tasks have nothing back yet.
- A task that is set aside says how many datasets failed, and how many
  may.
- Messages and warnings are made with cli too. In an interactive
  session, messages go to the output and not to the error stream, as in
  other packages that use cli.
- An argument whose name only begins with `method` no longer changes the
  seeds of the analysis, or stops the run when it is a number.
- Errors are made with cli and name the function that you called. Errors
  and warnings of a study’s functions are saved whole, without colours
  or line breaks for the width of the console.

## SimScheduler 0.1.0

- First version, moved out of the flatcor simulation studies.
- A plan names two functions, `generate` and `analyse`, and a list of
  `methods` that each run on a worker of their own with the same data.
- A target function says how precise the results are and how many
  datasets they need. It can use `datasets_needed()`.
- `mode` in `run_plans()` says what kind of run it is. `"dry"` tries
  whole studies in seconds, with quick stand-ins for their slow
  functions, and `"smoke"` tries them with the real ones. `"estimate"`
  says how long the full run will take. These replace `dry_run()` and
  `first_round_only`.
- `"dry"` and `"smoke"` warn about results tables that are empty or have
  `NaN` or `Inf`.
- The run time that is reported is also given in hours on your workers
  and per task (`core_hours_left`), and tasks of which none has run yet
  are no longer counted as 0.
- How many datasets a task uses is not saved any more (`asked_for.csv`):
  it follows from the plan and what is saved. So
  [`read_results()`](https://dm-k1.github.io/SimScheduler/reference/read_results.md)
  follows the target that is in the plan now, and a study’s own target
  function also runs when results are read.
- When you change a target, the next run measures again and runs only
  what the new target needs.
- `target_type` `mcse` treats a column of 1 and 0 as one of `TRUE` and
  `FALSE`.
- `TRUE` and `FALSE` in a plan are passed to the study’s functions as
  logical values.
- `run_plans()` also takes the name of a study, and workers use the
  libraries of your session, also when a startup file such as
  `.Rprofile` sets others.
- Seeds are made with MD5. Before, a task with many datasets could have
  several with the same seed and so the same data. All random numbers
  are other ones now. Results of an older version can be read, but such
  a study is not continued: run it from the start.
- A target function and `summarise_study()` give the same random numbers
  whatever [`RNGkind()`](https://rdrr.io/r/base/Random.html) is.
- Warnings of a study’s functions are saved per dataset, and
  `run_plans()` counts them.
- `max_minutes` in `run_plans()` stops a batch that takes too long.
- A missing label in `measured` is measured like any other. Before, its
  rows were left out.
- `run_plans()` stops when another run is working on the same study.
  After a crash a new run goes on as usual.
- `cores_per_worker` in `run_plans()` replaces `cores_per_batch`. It
  also lets the code in a worker use that many cores (the option
  `mc.cores`), and you get a warning when all workers together need more
  cores than there are.
- All batches of a task are in one file, `batches.rds`, and no longer in
  a file each.
- A target function gets only the columns of `measured`, with `task`,
  `method`, `dataset` and the plan’s arguments. Using another column,
  such as one of `other`, is an error that names it. This can break a
  study: put what the precision needs in `measured`.
- When a study is done, `run_plans()` also saves the tables of
  `summarise_study()`, in `results/tables/`.
- When a study is done, `results/versions/<study>.txt` says with which
  versions of R and the packages its tasks started.
- `"estimate"` also says how long the longest batches take, so you can
  choose `batch`.
- The progress table has the median time of a dataset per task
  (`seconds_per_dataset`), and `"smoke"` and `"full"` say which tasks
  were slowest.
- Of the batches that wait, the one that is expected to take longest
  starts first.
- A run leaves the settings for threads in your session as they were.
- A study with a helper called `mcse()` that is not a target function
  gives a clear error.
- `run_plans()` refuses wrong settings, such as `workers = 1.5`, and
  misspelled arguments.
