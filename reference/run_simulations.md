# Run simulation studies until they are precise enough

Runs the tasks of one or more studies on several workers. A task is a
row of the design, and a batch some of its datasets. With `methods`, a
batch is for one method, and the methods of a task are measured
together: it is done when all of them are. When the last batch of a task
is back, its precision is measured. If that is not enough, the datasets
it still lacks join the queue, where the longest batch goes first. No
task waits for another.

## Usage

``` r
run_simulations(
  ...,
  mode = "full",
  replace = list(),
  seed = 0,
  workers = 1,
  budget = NULL,
  cores_per_worker = 1,
  accept = NULL,
  extra = NULL,
  max_failed = 5,
  max_lost = 3,
  max_minutes = Inf,
  retry_failed = FALSE,
  log_folder = NULL,
  show = NULL,
  report_minutes = 1,
  check_saved = TRUE
)
```

## Arguments

- ...:

  The studies: their files `studies/<study>.R`, or names as in
  [`run_one()`](https://dm-k1.github.io/SimScheduler/reference/run_one.md).
  How to write one is in
  [studies](https://dm-k1.github.io/SimScheduler/reference/studies.md).

- mode:

  What kind of run: `"full"`, `"estimate"`, `"smoke"` or `"dry"`. See
  below.

- replace:

  For `mode = "dry"`: a named list of stand-ins.
  `list(slow_fit = function(...) 1)` replaces `slow_fit()` wherever the
  studies call it. This can be a function of the study or one of a
  package, when it is called without `package::`. A stand-in must return
  what the real one does, with the same columns. Give random numbers:
  with constant ones an MCSE or an SD can be 0.

- seed:

  The master seed, one whole number: every other seed is made from it.
  Another one repeats the whole simulation with fresh random numbers.

- workers:

  How many batches run at the same time, each in an R process of its
  own. More is faster, up to the number of cores of the computer. `0`:
  one by one in this process, for finding an error.

- budget:

  Core hours, over all runs so far. The run stops when what it has spent
  and still expects is more; what is running is finished and saved. For
  `"estimate"` only the first round counts. `0`: nothing new starts.
  `NULL`: no limit.

- cores_per_worker:

  How many cores the code of one batch may use, such as 4 for a fit with
  four chains. It is the option `mc.cores` while a batch runs, which
  brms, rstan, cmdstanr and
  [`parallel::mclapply()`](https://rdrr.io/r/parallel/mclapply.html) use
  if the study gives them no number itself. Core hours are counted with
  it. You get a warning when all workers together need more cores than
  there are (on a cluster: than the job has).

- accept:

  Names of changes in the code that do not matter; see below.

- extra:

  What the results also depend on and the code does not show, such as a
  program's version.

- max_failed:

  A task with more failed datasets than this is set aside. Others take
  the place of a failed dataset. What ran early and is not needed does
  not count here.

- max_lost:

  How often a batch may lose its worker (a crash) or take too long
  before its task is set aside.

- max_minutes:

  How long one batch may take, for a fit that never ends. Then it is
  stopped and counts as lost. Take it much longer than a batch needs: a
  dataset that is only slow should not be left out. Not used with
  `workers = 0`.

- retry_failed:

  Run the datasets that failed in earlier runs again?

- log_folder:

  Folder for what the workers print. `NULL`: not kept.

- show:

  What you see while it runs: `"dashboard"`, `"messages"` or
  `"nothing"`, which leaves only warnings and errors. `NULL`: the
  dashboard when you work in a terminal, and messages elsewhere.

- report_minutes:

  How often there is a summary in the messages, in minutes. `Inf`: only
  at the end.

- check_saved:

  When a study goes on: first run the last saved dataset of each task
  again, and compare? See below.

## Value

The progress table, invisibly: a row per task (and method) with its
status, how many datasets it was given, how many failed or gave a
warning, how precise it is, the median time of a dataset
(`seconds_per_dataset`), and the core hours it took and still needs
(`core_hours_left`). Both are `NA` when none has run yet. After a dry
run the times say nothing, because of the stand-ins.
[`read_batch()`](https://dm-k1.github.io/SimScheduler/reference/read_batch.md)
has the errors and warnings themselves.

## Details

When you change `target`, the next run measures again from
`first_datasets` on. It uses the saved batches, so nothing runs twice.

Batches are saved in `batches/` in the project folder, in one file per
task and method. That is at once, or within a minute or so when they are
short and many. So a run that stopped goes on where it was when you call
`run_simulations()` again. Two runs cannot work on the same study at the
same time: the second one stops with an error. `progress/` shows how far
each task is, and a study whose tasks are all done gets its final table
in `results/per_dataset/` and its results tables in `results/tables/`,
and the versions of R and the packages in `results/versions/` (see
[`save_results()`](https://dm-k1.github.io/SimScheduler/reference/read_results.md)).

## Before the full run

`mode` says what kind of run it is. From quick to slow:

- `"dry"`: does your own code work? Three datasets per task and method,
  in a batch of two and a batch of one, with quick stand-ins (`replace`)
  for the functions that take long, such as a fit with Stan. Everything
  around them is real.

- `"smoke"`: do the real functions work too? The same without stand-ins.
  It also says what the first round will cost, and which tasks are
  slowest. A study can say which rows and methods to try, and in which
  batches: see `smoke` in
  [`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md).
  What the others cost is then not known.

- `"estimate"`: how long will it take? Runs the first round of every
  task (`first_datasets`, or one batch when the number of datasets is
  fixed), works out what is still needed, and stops. Nothing is lost:
  the full run goes on from there. When the first round is there already
  nothing runs, so you can also ask what is left of a run that stopped.
  It also says how long the longest batches take. Start with a small
  `batch` if you do not know that yet, and change it before the full run
  if needed. Then leave it as it is: datasets come in whole batches, so
  another `batch` can give a few more or less of them.

- `"full"`: until every task is precise enough. At the end it says which
  tasks were slowest.

`"dry"` and `"smoke"` work in a temporary folder, so nothing in your
project changes. The numbers mean nothing. They check that no dataset
fails, that the precision can be measured, that `summarise` makes its
tables, and that a dataset gives the same results when it is run again.
The folder stays until you close R, and they say how to look at the
tables in it. It is an error when a study has a problem; the other
studies are tried first. You get a warning when a results table is empty
or has `NaN` or `Inf`; with so few datasets that is not always a
mistake.

## How far is it

In a terminal, also that of VS Code, a run shows the dashboard of
[`watch_progress()`](https://dm-k1.github.io/SimScheduler/reference/watch_progress.md),
renewed every few seconds. At the end you get back what was on the
screen, with a short summary below it. In the console of RStudio it is
one line with the time that is left. With `workers = 0` both wait until
a batch is ready.

Elsewhere, such as with `Rscript` or in a log file, there are messages.
One says when a task is done, needs more datasets, is set aside or has a
dataset that failed. Every minute (`report_minutes`) there is a summary
with the time that is left. That is "not known yet" until every task is
timed, and "at least" while a task can still need more once it is
measured. An estimate gives two times: its own, and that of the full run
after it.

The dashboard can also be opened in a second terminal, with
[`watch_progress()`](https://dm-k1.github.io/SimScheduler/reference/watch_progress.md).
Core hours are shown when there is a `budget`, and for an estimate and a
smoke test.

## When the code changes

Before anything runs, the code of each task, its arguments and the
versions of the packages it uses are compared with those its saved
batches were made with. If they differ the run stops, says what changed,
and leaves the batches alone. What is compared, and what is not, is in
the help of
[`cached::cached()`](https://dm-k1.github.io/cached/reference/cached.html).

If you are sure that the change cannot affect the results, such as a
clearer message, name it in `accept`, as the error does:
`accept = "draw"`. The saved batches are then kept, and count as made
with the code you have now. Use it for one run, and leave it out after
that. Otherwise delete the folder of the task in `batches/`, and it runs
again.

## When a study goes on

Results can also depend on something that the code does not show, such
as a data file or a program outside R. So before anything new runs, the
last saved dataset that did not fail runs again, for each task that
still has something to run. A message says that the results are the
same, or a warning says which task and dataset are not. The run goes on
in both cases: a difference can be meant, and another kind of processor
can give small ones.

Only `measured` decides: what is in `other`, such as a time, may change.
It costs one dataset per task, on the workers, and that is not in the
core hours. `check_saved = FALSE` turns it off.

## See also

Other running:
[`create_design()`](https://dm-k1.github.io/SimScheduler/reference/create_design.md),
[`create_plan()`](https://dm-k1.github.io/SimScheduler/reference/create_plan.md),
[`example_study()`](https://dm-k1.github.io/SimScheduler/reference/example_study.md),
[`mcse_of_means()`](https://dm-k1.github.io/SimScheduler/reference/mcse_of_means.md),
[`mcse_proportion()`](https://dm-k1.github.io/SimScheduler/reference/mcse_proportion.md),
[`needed_for_mcse()`](https://dm-k1.github.io/SimScheduler/reference/needed_for_mcse.md),
[`read_study()`](https://dm-k1.github.io/SimScheduler/reference/read_study.md),
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md),
[`studies`](https://dm-k1.github.io/SimScheduler/reference/studies.md),
[`watch_progress()`](https://dm-k1.github.io/SimScheduler/reference/watch_progress.md)

## Examples

``` r
study <- example_study()
progress <- run_simulations(study, workers = 0)
#> 15:34:09 t_interval/sample_of_normal_n10: not precise enough yet, 200 more
#> datasets
#> 15:34:09 t_interval/sample_of_normal_n50: not precise enough yet, 100 more
#> datasets
#> 15:34:09 t_interval/sample_of_skewed_n10: not precise enough yet, 500 more
#> datasets
#> 15:34:09 t_interval/sample_of_skewed_n50: not precise enough yet, 150 more
#> datasets
#> 15:34:09 t_interval/sample_of_normal_n10: done, 300 datasets, precise enough
#> 15:34:09 t_interval/sample_of_normal_n50: not precise enough yet, 50 more
#> datasets
#> 15:34:10 t_interval/sample_of_skewed_n10: done, 600 datasets, precise enough
#> 15:34:10 t_interval/sample_of_skewed_n50: not precise enough yet, 50 more
#> datasets
#> 15:34:10 t_interval/sample_of_normal_n50: done, 250 datasets, precise enough
#> 15:34:10 t_interval/sample_of_skewed_n50: done, 300 datasets, precise enough
#> 15:34:10 Ran 0:00:02. 4 of 4 tasks done, 0 set aside. Datasets: 1450 of 1450.
#>   Nothing more is needed.
#> t_interval: all results in
#> /tmp/RtmpDtGgBI/example-1960235225bf/results/per_dataset/t_interval.csv
#> t_interval: results tables in
#> /tmp/RtmpDtGgBI/example-1960235225bf/results/tables/t_interval: table.csv
progress[c("task", "status", "asked_for", "precision", "target")]
#>                   task status asked_for  precision target
#> 1 sample_of_normal_n10   done       300 0.01486023  0.015
#> 2 sample_of_normal_n50   done       250 0.01382705  0.015
#> 3 sample_of_skewed_n10   done       600 0.01160975  0.015
#> 4 sample_of_skewed_n50   done       300 0.01421883  0.015
summarise_results(study)
#>    shape  n datasets  coverage       mcse
#> 1 normal 10      300 0.9333333 0.01486023
#> 2 normal 50      250 0.9560000 0.01382705
#> 3 skewed 10      600 0.9133333 0.01160975
#> 4 skewed 50      300 0.9400000 0.01421883

# before a long run: with a stand-in for a slow function, here t.test()
run_simulations(study, mode = "dry", workers = 0, replace = list(
  t.test = function(x) list(conf.int = mean(x) + c(-1, 1) * runif(1))
))
#> t_interval: fine. Its tables, with numbers that mean nothing:
#>   summarise_results("/tmp/RtmpDtGgBI/dry-run-1960560bebf2/studies/t_interval.R")
```
