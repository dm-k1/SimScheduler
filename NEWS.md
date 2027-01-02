# SimScheduler (development version)

* Breaking change: `simulation()` now runs the study itself, and
  `run_simulations()` is gone. A small study is one call, with functions from your
  own session:

  ```r
  simulation(
    generate = sample_of,
    analyse = mean_of,
    tasks = create_task(n = c(10, 50)),
    precision_measure = measure_mcse(0.02),
    study = "means",
    workers = 4
  )
  read_results("means")
  ```

  A study in files is `simulation("plan/means.csv")`, where the column `rfile` of
  the CSV file names the R file with the functions. All arguments of
  `run_simulations()` are now in `simulation()`. To go on with an older study,
  take `simulation()` out of its file, and give the rest to `create_plan()` with
  `rfile = "studies/<study>.R"`. Its saved batches stay where they are.
* Breaking change: `plan` is now the first argument of `simulation()`. `generate`
  and the others need their name.
* Breaking change: everything is saved in the working folder: `batches/`,
  `progress/`, `logs/` and `results/`. Before, it was next to `studies/`.
* Breaking change: `read_results()`, `save_results()`, `summarise_results()`,
  `read_batch()` and `rerun_datasets()` find a study by its name, by the path of
  its CSV file, or by the path of its folder in `batches/`, and no longer by its R
  file. By its name it is as in its last run, and by its CSV file as it is now. A
  study that only ran with an older version is found by its CSV file.
* Breaking change: `read_study()` is gone. `create_plan()` shows every row that
  would run, and `simulation(mode = "dry")` tries it.
* Breaking change: `example_study()` gives the folder, and not the R file.
* Breaking change: `max_failed_datasets` belongs to the plan, like `batch`. Give
  it to `create_plan()`, or to `simulation()` without a plan, and to one task as
  `.max_failed_datasets` in `create_task()`. `simulation()` with a plan no longer
  takes it. It is a column of the CSV file only when it is not 5 everywhere, and
  another number keeps the saved batches.
* Breaking change: a study that is done gets a receipt,
  `results/receipts/<study>.md`, with its plan next to it, `<study>.csv`. They
  replace the two files in `results/versions/`; older ones stay there. The receipt
  has the call that runs the study again with its seed, the R file, how many
  datasets ran and failed, the core hours, and the versions of R and the packages.
  It also says when changed code was ignored, and when functions came from the
  session.
* `rerun_datasets()` has the new argument `seed`. It works with only the CSV file
  and the R file, and then needs the seed that the study ran with. With saved
  batches it uses theirs.
* Functions can come from your session. What they use, such as other functions and
  variables, goes along to the workers, and a message says which. They are saved
  with the batches, so the results can be read in a new session.
* `simulation()` runs several studies at once: `simulation(c("plan/a.csv",
  "plan/b.csv"))`, or a list of plans. They share the workers, the budget and the
  seed.
* `create_plan()` has the new arguments `study`, `rfile`, `methods` and
  `summarise`, so a CSV file can say everything about a study except its seed.
* Breaking change: every seed is made in another way, so a study gives other
  random numbers than before. Batches from an older version can be read, but not
  continued or run again: move or delete the folder of the study in `batches/`
  to run it from the start. A `summarise` that draws random numbers gives another
  table for older results too.
* Breaking change: every method now starts its analysis of a dataset at the same
  random numbers, whatever its name and arguments. So only the method differs.
  Methods that draw random numbers give other results than before.
* Breaking change: a measure is always about one analysis. With `methods`, each
  method is measured by itself, and the least precise one decides. A measure of
  your own no longer has to split the methods, and cannot compare them: for that,
  do all of it in one `analyse`. `mcse_of_means()` gives one number, for the
  results of one analysis.
* Breaking change: the column `task` is now `setting` in the results, the
  progress table and what a measure gets. A plan keeps
  `task`, with a number. So with two rows in the plan:

  | `task` | `generate` | `arg_sample_of_n` |
  |---|---|---|
  | 1 | `sample_of` | 10 |
  | 1 | `sample_of` | 50 |

  the results have:

  | `mean` | `dataset` | `n` | `setting` |
  |---|---|---|---|
  | 0.93 | 1 | 10 | `sample_of_n10` |
  | 1.02 | 1 | 50 | `sample_of_n50` |

  Change `results$task` in your `summarise` too: R does not always give an error
  for a column that is not there.
* Breaking change: the argument `task` of `read_batch()` is now `setting`.
* The order in which you write arguments, methods, tasks or rows
  no longer changes the random numbers. Names and folders stay as you write
  them.
* Breaking change: `create_design()` and the argument `design` are gone. Use
  `tasks` in `simulation()` and `create_plan()`, with the new `create_task()` or a
  data frame. `create_task(n = c(10, 50))` gives all combinations of its values.
  Each combination is a setting: one row of the plan, with its own data, that
  stops by itself. Names with a dot are options and labels for that task only:
  `create_task(n = 200, .target = 0.01, .label_kind = "large")`.
* Breaking change: `analyse` no longer gets an argument of a task because it has
  one with the same name. Say it with the new `create_analysis()`:
  `create_analysis(fit, .from_generate = c(truth = "beta"), draws = 1000)`. That
  also gives it values of its own. An argument that both functions have is an
  error until you say what it is.
* Breaking change: `precision_measure` replaces `stop_rule`, `target` and
  `datasets_needed`. Use `measure_mcse(0.015)` for `mcse_of_means` with that
  target, `measure_count(500)` for a fixed number, and the new
  `create_measure()` for a function of your own.
* Breaking change: `show` is now `progress`.
* Breaking change: `replace` is now `dry_replacements`.
* Breaking change: `max_failed` is now `max_failed_datasets`.
* Breaking change: `max_lost` is now `max_batch_crashes`. It counts the crashes of
  one batch, not of all batches together.
* Breaking change: `accept` is now `ignore_changed_code`.
* Breaking change: `extra` is now `stop_if_changed`. Saved batches stay usable. To
  go on with another value: `ignore_changed_code = "stop_if_changed"`.
* Breaking change: `max_minutes` is gone. Give an analysis that may never end a
  time limit of its own.
* Breaking change: `retry_failed` is gone. To run failed datasets again, delete
  the folder of the setting in `batches/`.
* Breaking change: `check_saved` is gone. The last saved dataset of each setting
  always runs again before a study goes on.
* Breaking change: `log_folder` is gone. What the workers print is always kept,
  in `logs/` in the project folder, with a folder for each run.
* Breaking change: `report_minutes` is gone, and so is the summary every minute.
  A run without a dashboard has a line for each step, one when something happened
  to a setting, and a last one when it is finished. `watch_progress()` shows the
  time that is left.
* Breaking change: `measure_mcse()` and `mcse_of_means()` take one column with one
  number per dataset, and no longer group by columns with text. For more, make a
  measure of your own with `create_measure()`.
* Breaking change: `smoke` is gone. `mode = "smoke"` and `"dry"` try the first
  setting of each task, with all its methods.
* Breaking change: a plan has a number for each task, and the names of the
  functions and their arguments in full, such as `arg_make_data_n`. So an argument
  can have any name, and a typing mistake is found. Make a CSV file of an older
  version again with `create_plan()`. The results and the names of settings stay
  short.
* Breaking change: every argument of a task must be one of the `generate`
  function.
* Breaking change: `batch` is 50 by default, and `first_datasets` 100. Before,
  `batch` was as large as `first_datasets`, or 1 for a fixed number.
* Breaking change: the column `stop_rule` of the progress table in `progress/` is
  now `precision_measure`.
* Tasks of one study can have different `generate` and `analyse` functions, with
  `.generate` and `.analyse` in `create_task()`.
* The data now follow only from the master seed, the `generate` function and the
  arguments that it gets. So a study can be renamed without other data. Studies
  with the same `generate` and arguments get the same data. For independent data,
  use another `seed`. See the section Seeds of `?studies`.
* The new `create_method()` makes a method with values to compare on the same
  datasets, for `methods` in `simulation()`: `bayes = create_method(fit_bayes,
  scale = c(0.5, 1))`. Every combination is a method, `analyse` calls
  `method(data)` as before, and the results have a column for each argument. A
  list of functions works as it did.
* The new `rerun_datasets()` runs chosen datasets of a setting again, also several
  at once and on workers. It gives their data, their results, if they are the
  same as what is saved, and the errors themselves with the calls that led to
  them. It saves nothing unless you ask, and never in `batches/`. Changed code
  is a warning.
* Breaking change: `run_one()` and `rerun_batch()` are gone. Use
  `rerun_datasets(study, setting, 7)` for one dataset: `data` is now a list by the
  number of the dataset, and a failure is in `errors` and no longer stops. For a
  batch, use the numbers in `read_batch()$datasets$dataset`.
* Every task now gets one batch first, so the time that is left is known sooner.
  Then come the rest of the first datasets, and then all others, the longest
  batch first. The order of the batches does not change the results.
* When one of the `methods` fails too often, or its batch is lost too often, the
  message says that the whole task is set aside, and because of which method. In
  the progress table that method has the reason, and the others have `set aside
  with <method>`.
* The dashboard keeps the names of long methods apart. It leaves out what they
  share, uses the room there is, and names the method that set a task aside.
* A method that keeps failing while another one is still busy no longer runs on
  without end. Once it has more failures than `max_failed_datasets`, it waits for
  the others. Then it is decided as before.
* A `generate` with `...` no longer gets the name of the method. A dataset could
  be another one for each method if the function used it.

# SimScheduler 0.4.0

* What runs, and until when, can be apart from the study's functions again.
  `create_plan()` puts the design and all settings, also `smoke` and
  `drop_failed`, in one table, `write_plan()` saves it as a CSV file. A study
  without a `design` uses `plan/<study>.csv`; `simulation(plan = )` takes
  another file, or the table. A new target then leaves the study's file as it
  was. A study with everything inside `simulation()` works as before, and saved
  batches stay usable.
* Breaking change: `small` in `simulation()` is gone; use `smoke`. `mode =
  "smoke"` and `"dry"` try rows of the study itself, and `smoke`, there or in
  `create_plan()`, is a list that says which `rows` and `methods`, and how many
  datasets in which `batches`. Without it they try everything.
* Breaking change: `datasets` in `run_simulations()` is gone; use `batches` in
  `smoke`. There are three datasets per task instead of four, in a batch of two
  and a batch of one.
* A task is a row of the design in every message and on the dashboard, also with
  `methods`. Those rows were called groups there, and some messages counted
  every method as a task.
* `run_simulations(study)` is enough to start: `workers` is 1 and `budget` is no
  limit when you leave them out. That was an error. `mode = "dry"` and `"smoke"`
  now also use 1 worker, and not the session itself; `workers = 0` still does
  that.
* A run in a terminal shows the dashboard of `watch_progress()` by itself, and
  the console of RStudio one line with the time that is left. Scripts and log
  files keep the messages. The new argument `show` in `run_simulations()`
  chooses.
* The dashboard has a screen of its own. When it stops you get back what was
  there, with a short summary.
* Core hours are only shown with a `budget`, and for an estimate and a smoke
  test, after the time on the clock. `watch_progress(core_hours = TRUE)` always
  shows them.
* The plan that the results were made with is saved in
  `results/versions/<study>_plan.csv`.
* The help pages and the README are checked as British English.
* Datasets that failed stay in the results, as a row without numbers and with
  the reason in a new column `error`. They still do not count for the stopping
  rule. A run says how many there are.
* Breaking change: the tables of a study with failures change. `summarise` gets
  these rows too, so a mean becomes `NA` and you notice. `drop_failed = TRUE` in
  the plan or `simulation()` gives the tables as they were. `read_results()` has
  `drop_failed` too.
* Every method now also runs the datasets where another method failed, so you
  see what it gave there. A finished study with methods and failures runs these
  few when you run it again. Until then, reading it warns that some are missing.
* Breaking change: `error` is now a name of SimScheduler: a column of the
  design, `measured` or `other` cannot be called that.
* `max_failed` no longer depends on which batch is back first. Datasets that ran
  early and were not needed counted too, so the same study could be set aside in
  one run and finish in another.
* Ctrl+C stops a run with workers at once. It could get lost before, and the run
  went on.
* Breaking change: a number in the design that is almost whole, such as `0.29 *
  100`, is an error: `rnorm()` would make 28 numbers of it. Use `round()`.
* Before a study goes on, the last saved dataset of each task runs again. A
  message says that the results are the same, or a warning says which are not,
  such as after a change in a data file, which the code does not show.
  `check_saved = FALSE` in `run_simulations()` turns it off.

# SimScheduler 0.3.0

* New `watch_progress()`: a live view of a run, in a second terminal. At the top
  is the whole run, and below it a line for each task that is running and what
  happened, newest first. It only reads small files, so the run does not notice
  it. It also works on a server.
* The messages of a run are clearer. Each has the time. There is one when a
  group is done, needs more or has a dataset that failed, and a summary every
  minute, also when nothing finished. `report_minutes` in `run_simulations()`
  says how often.
* The time that is left is "not known yet" until every task is timed, and "at
  least" while a group can still need more. It was far too short before. An
  estimate gives two times: its own, and that of the full run after it.
* `progress/` has two more files per study, for `watch_progress()`:
  `<study>.dcf` about the run and `<study>.log` with what happened. The table
  `<study>.csv` has six more columns at the end, with what each task does now.
  What `run_simulations()` returns is the same.
* A run no longer stops when a file in `progress/` cannot be written.
* Saved batches are the same as in 0.2.1, and still count.

# SimScheduler 0.2.1

* A global variable of the session no longer counts as code of a study. With a
  column of the same name, as in `dplyr::select(data, seed)`, reading results
  warned that the code had changed, and a run stopped.
* With `workers = 0`, `run_one()` and `rerun_batch()`, a study no longer finds
  the global variables of the session, as it already was on workers. What a
  study uses must be in its file.
* Batches that were saved while there was such a variable can report it once
  more. Name it in `accept` to keep them.
* With `budget = 0` nothing new starts, also when the datasets are so fast that
  the clock says 0 seconds. Then the whole study could run.
* `budget = NULL` is no limit, as `Inf` was already. Leaving `budget` out is
  still an error.

# SimScheduler 0.2.0

## A study is one file

* Breaking change: a study is now one R file that ends with `simulation()`: the
  design, the functions, and when to stop. There is no plan any more:
  `create_plan()`, `write_plan()` and the folder `plan/` are gone. A wrong name
  or an argument that no function has is an error as soon as the file is read.
* To change a study of version 0.1.0:
    * the columns `arg_...` become `create_design()`, without `arg_`, and the
      columns `label_...` stay as they are;
    * `generate`, `analyse` and `methods` are the functions themselves, and not
      their names as text;
    * `target_type` is `stop_rule`, the function itself; `first` is
      `first_datasets`; `target` and `batch` stay;
    * your own function for the precision takes `(results)` and returns only the
      precision. It can also take `target`, and return a data frame with
      `precision` and `target`, but no `needed` any more;
    * `target_type` `mcse` is `stop_rule = mcse_of_means`, and `count` is a
      fixed number, `datasets_needed = 500`;
    * the function `summarise_study()` can have any name: `summarise = `.

  With the same names of the file, the `generate` function, its arguments and
  the methods, all random numbers stay the same, and saved batches of 0.1.0
  still count.
* Breaking change: `run_simulations()` replaces `run_plans()`, and
  `summarise_results()` replaces `summarise_plan()`. `read_study()` gives
  `tasks` in place of `plan`.
* Breaking change: `measured_together` is gone. The methods of a row are still
  measured together.
* Breaking change: the column `target_type` of the progress table is called
  `stop_rule`.
* Breaking change: `datasets_needed()` is called `needed_for_mcse()`.
  SimScheduler uses it itself, unless you give `simulation()` another function
  in `datasets_needed`.
* `small` in `simulation()` is a small design, for `mode = "smoke"` and `"dry"`.
* `accept` in `run_simulations()` keeps the saved batches after a change in the
  code that cannot affect them.

## Other changes

* The results never replace what the design says. A result with the name of an
  argument, a label, `method`, `task`, `dataset` or `master_seed` is an error
  now, that names it.
* A result called `target`, `first`, `batch`, `methods` or `target_type` is no
  longer left out of `results/per_dataset/`.
* An argument of the design is an error when R would take it for another one:
  `n` for `n_draws`, in a function that also has `...`.
* A design with a formula, a fitted model, a function or a date is an error. It
  became text.
* `run_one()` refuses more than one dataset or task, and a number that is not
  whole.
* `read_results()`, `summarise_results()` and `save_results()` warn when the
  code has changed since the results were made. They gave the old numbers
  without saying so.
* A run that ends before a study is done, or that refuses changed code, says
  that the files in `results/` are older ones.
* A dataset for which `measured` has no rows was silently not in the results.
  Now a warning counts them.
* The code of a study is compared with `cached::cached_changed()`, so cached
  0.3.0 or newer is needed.
* The progress message also counts datasets, so it moves while a group is busy.
  It says "at least" when more can be needed than is known now, and how many
  tasks have nothing back yet.
* A task that is set aside says how many datasets failed, and how many may.
* Messages and warnings are made with cli too. In an interactive session,
  messages go to the output and not to the error stream, as in other packages
  that use cli.
* An argument whose name only begins with `method` no longer changes the seeds
  of the analysis, or stops the run when it is a number.
* Errors are made with cli and name the function that you called. Errors and
  warnings of a study's functions are saved whole, without colours or line
  breaks for the width of the console.

# SimScheduler 0.1.0

* First version, moved out of the flatcor simulation studies.
* A plan names two functions, `generate` and `analyse`, and a list of `methods`
  that each run on a worker of their own with the same data.
* A target function says how precise the results are and how many datasets they
  need. It can use `datasets_needed()`.
* `mode` in `run_plans()` says what kind of run it is. `"dry"` tries whole
  studies in seconds, with quick stand-ins for their slow functions, and
  `"smoke"` tries them with the real ones. `"estimate"` says how long the full
  run will take. These replace `dry_run()` and `first_round_only`.
* `"dry"` and `"smoke"` warn about results tables that are empty or have `NaN`
  or `Inf`.
* The run time that is reported is also given in hours on your workers and per
  task (`core_hours_left`), and tasks of which none has run yet are no longer
  counted as 0.
* How many datasets a task uses is not saved any more (`asked_for.csv`): it
  follows from the plan and what is saved. So `read_results()` follows the
  target that is in the plan now, and a study's own target function also runs
  when results are read.
* When you change a target, the next run measures again and runs only what the
  new target needs.
* `target_type` `mcse` treats a column of 1 and 0 as one of `TRUE` and `FALSE`.
* `TRUE` and `FALSE` in a plan are passed to the study's functions as logical
  values.
* `run_plans()` also takes the name of a study, and workers use the libraries of
  your session, also when a startup file such as `.Rprofile` sets others.
* Seeds are made with MD5. Before, a task with many datasets could have several
  with the same seed and so the same data. All random numbers are other ones
  now. Results of an older version can be read, but such a study is not
  continued: run it from the start.
* A target function and `summarise_study()` give the same random numbers
  whatever `RNGkind()` is.
* Warnings of a study's functions are saved per dataset, and `run_plans()`
  counts them.
* `max_minutes` in `run_plans()` stops a batch that takes too long.
* A missing label in `measured` is measured like any other. Before, its rows
  were left out.
* `run_plans()` stops when another run is working on the same study. After a
  crash a new run goes on as usual.
* `cores_per_worker` in `run_plans()` replaces `cores_per_batch`. It also lets
  the code in a worker use that many cores (the option `mc.cores`), and you get
  a warning when all workers together need more cores than there are.
* All batches of a task are in one file, `batches.rds`, and no longer in a file
  each.
* A target function gets only the columns of `measured`, with `task`, `method`,
  `dataset` and the plan's arguments. Using another column, such as one of
  `other`, is an error that names it. This can break a study: put what the
  precision needs in `measured`.
* When a study is done, `run_plans()` also saves the tables of
  `summarise_study()`, in `results/tables/`.
* When a study is done, `results/versions/<study>.txt` says with which versions
  of R and the packages its tasks started.
* `"estimate"` also says how long the longest batches take, so you can choose
  `batch`.
* The progress table has the median time of a dataset per task
  (`seconds_per_dataset`), and `"smoke"` and `"full"` say which tasks were
  slowest.
* Of the batches that wait, the one that is expected to take longest starts
  first.
* A run leaves the settings for threads in your session as they were.
* A study with a helper called `mcse()` that is not a target function gives a
  clear error.
* `run_plans()` refuses wrong settings, such as `workers = 1.5`, and misspelled
  arguments.
