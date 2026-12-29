# Changelog

## SimScheduler 0.1.0

- First version, moved out of the flatcor simulation studies.
- A plan names two functions, `generate` and `analyse`, and a list of
  `methods` that each run on a worker of their own with the same data.
- A target function says how precise the results are and how many
  datasets they need. It can use
  [`datasets_needed()`](https://dm-k1.github.io/SimScheduler/reference/datasets_needed.md).
- `mode` in
  [`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)
  says what kind of run it is. `"dry"` tries whole studies in seconds,
  with quick stand-ins for their slow functions, and `"smoke"` tries
  them with the real ones. `"estimate"` says how long the full run will
  take. These replace `dry_run()` and `first_round_only`.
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
- [`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)
  also takes the name of a study, and workers use the libraries of your
  session, also when a startup file such as `.Rprofile` sets others.
- Seeds are made with MD5. Before, a task with many datasets could have
  several with the same seed and so the same data. All random numbers
  are other ones now. Results of an older version can be read, but such
  a study is not continued: run it from the start.
- A target function and `summarise_study()` give the same random numbers
  whatever [`RNGkind()`](https://rdrr.io/r/base/Random.html) is.
- Warnings of a study’s functions are saved per dataset, and
  [`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)
  counts them.
- `max_minutes` in
  [`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)
  stops a batch that takes too long.
- A missing label in `measured` is measured like any other. Before, its
  rows were left out.
- [`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)
  stops when another run is working on the same study. After a crash a
  new run goes on as usual.
- `cores_per_worker` in
  [`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)
  replaces `cores_per_batch`. It also lets the code in a worker use that
  many cores (the option `mc.cores`), and you get a warning when all
  workers together need more cores than there are.
- All batches of a task are in one file, `batches.rds`, and no longer in
  a file each.
- A target function gets only the columns of `measured`, with `task`,
  `method`, `dataset` and the plan’s arguments. Using another column,
  such as one of `other`, is an error that names it. This can break a
  study: put what the precision needs in `measured`.
- When a study is done,
  [`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)
  also saves the tables of `summarise_study()`, in `results/tables/`.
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
- [`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)
  refuses wrong settings, such as `workers = 1.5`, and misspelled
  arguments.
