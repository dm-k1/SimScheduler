# How to write a study

A study is an R file, `studies/<study>.R` in a project folder. It has
the functions of the study, and ends with
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md),
which says what to run and until when. That can be in the file itself,
as here, or in a plan of its own: see below.
[`example_study()`](https://dm-k1.github.io/SimScheduler/reference/example_study.md)
makes a small one to look at and change.

## Details

    library(SimScheduler)

    sample_of <- function(shape, n) ...
    t_interval <- function(data) ...
    coverage_table <- function(results) ...

    simulation(
      design = create_design(shape = c("normal", "skewed"), n = c(10, 50)),
      generate = sample_of,
      analyse = t_interval,
      stop_rule = mcse_of_means,
      target = 0.015,
      first_datasets = 100,
      batch = 50,
      summarise = coverage_table
    )

[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md)
runs it. The folders `batches/`, `progress/` and `results/` come next to
`studies/`.

## The plan

What runs and until when can be apart from the functions, in a table
with a row per task: the design, with a column for each setting. The
functions stay in the study, because a table has no code. There are
three ways to give it, and they give the same results:

- **In a CSV file**, for a study that lasts. `plan/<study>.R` makes it
  with
  [`create_plan()`](https://dm-k1.github.io/SimScheduler/reference/create_plan.md)
  and
  [`write_plan()`](https://dm-k1.github.io/SimScheduler/reference/create_plan.md).
  A study without a `design` uses that file; for another place, give its
  path: `simulation(plan = "...")`. Git then shows which rows changed,
  and a new target leaves the study's file as it was. Only the CSV
  counts, so run the R file again after a change in it.

- **As a table in R:** `simulation(plan = create_plan(...))`.

- **Inside
  [`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md)**,
  with `design`, `target` and the others, for a small study in one file.

A change from one to another keeps the saved batches. The plan that the
results were made with is saved next to them, in
`results/versions/<study>_plan.csv`.

## The design

What you vary. Make it with
[`create_design()`](https://dm-k1.github.io/SimScheduler/reference/create_design.md):
a row is one kind of dataset, and a column an argument of `generate`,
`analyse` or both. Each of them gets the columns that it has an argument
for, and `dataset`, the number of the dataset, if it has an argument
with that name.

- An `NA` is not passed, so the function's default counts.

- A column that begins with `label_` is only for the results tables:
  `label_criterion` is the column `criterion` there.

- Methods that are compared on the same datasets do not get rows of
  their own: see below. Kinds of data that need other arguments are
  easier to read as two studies.

Only the functions and their arguments decide what a dataset is. The
labels and how many datasets run can change without making saved results
invalid.

## The functions

**`generate`** makes one dataset, in any form.

**`analyse`** gets it as `data`, and returns a list:

- `measured`: a data frame with what must become precise enough. Columns
  with text say what a number belongs to, such as the name of a slope.

- `other`: a data frame with as many rows, with what is only saved, such
  as diagnostics. May be left out. It is not used to decide when a task
  stops.

Their columns need other names than the columns of the design, `method`
(with `methods`), `task`, `dataset`, `master_seed` and `error`: the
results get those from the design and from SimScheduler. A name that is
taken is an error, unless it is of a column that is `NA` in that row.

`generate`, `analyse` and the methods find only what is in the study's
file and in packages, not the global variables of the session that
starts the run. So put everything they use in the file. For a shared
file that is `source("shared.R", local = TRUE)`.

**`summarise`** makes the results tables: a data frame, or a list of
them with names.
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md)
saves them when the study is done, and
[`summarise_results()`](https://dm-k1.github.io/SimScheduler/reference/read_results.md)
gives them. It gets the rows of all datasets, with `measured`, `other`,
`dataset`, `task` and the columns of the design, and also the datasets
that failed: see below.

## Datasets that fail

When `generate`, `analyse` or a method gives an error, that dataset
failed. Others take its place, so it never counts for the stopping rule.
It stays in the results, so that you can see it: as one row without
`measured` and `other`, and with the error in the column `error`, which
is empty for the others.

`summarise` gets these rows too, so a plain
[`mean()`](https://rdrr.io/r/base/mean.html) gives `NA` and you notice.
Not everything does:
[`aggregate()`](https://rdrr.io/r/stats/aggregate.html) with a formula
leaves out an `NA` silently, and
[`nrow()`](https://rdrr.io/r/base/nrow.html) counts the row. A run says
how many datasets failed. With `drop_failed = TRUE` in the plan or
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md),
`summarise` gets only the datasets that count, without the column
`error`.

A model that ran but did not converge has not failed. Return that as a
column in `other`, and decide in `summarise` what to do with it.

## Several methods

To compare methods fairly, everything must be the same except the
method: the same rows of the design, the same data and as many datasets.
That is why methods have an argument of their own, and are not a column
of the design.

`methods` in
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md)
is a list with a function per method, and `analyse` gets one of them as
`method`:

    compared <- list(mean = function(x) mean(x), median = function(x) median(x))

A batch is a few datasets for one method, and this is what a worker does
with it:

    for each dataset:
      set the dataset's seed
      data   <- generate(n)
      result <- analyse(data, method)

- **The same data.** `generate` never sees the method, so every method
  gets the same data. They are made again for each, not sent around.

- **The same number of datasets** for every method: the one that needs
  most decides. When a method is back and not precise enough, more
  datasets start for all of them, without waiting for the others.

- **A dataset that fails with one method** does not count for the others
  either. They do run it, so the results show what they gave there.
  `drop_failed = TRUE` leaves it out for all of them.

- **A method can be added or changed** later, and only that one has to
  run: the code of the others is still the same. When `generate` or
  `analyse` changes, everything has to.

The results have a column `method`, with its name in the list.

## The stopping rule

A task stops when its results are precise enough. For that,
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md)
gets

- `stop_rule`: a function that measures how precise the results are,
  such as
  [`mcse_of_means()`](https://dm-k1.github.io/SimScheduler/reference/mcse_of_means.md)
  for the Monte Carlo standard error (MCSE) of every mean,

- `target`: what that should be at most,

- `first_datasets`: how many datasets run before it is measured.

For anything else than a mean, write the function yourself. It gets the
results, and gives one number, or one for each method or other quantity.
A smaller number is more precise, and the least precise one decides:

    mcse_of_median <- function(results) {
      1.25 * sd(results$value) / sqrt(nrow(results))
    }

Its `results` has the columns of `measured`, with `task`, `method`,
`dataset` and the arguments, and nothing else. Using another column,
such as one of `other`, is an error: put it in `measured` if the
precision needs it.

If the quantities need different targets, give the function an argument
`target` too. It gets the `target` of
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md),
and returns a data frame with the columns `precision` and `target`, and
a row per quantity. Here a mean is precise enough when its MCSE is at
most `target` times the mean:

    relative_mcse <- function(results, target) {
      by_method <- split(results$value, results$method)
      data.frame(
        precision = sapply(by_method, function(x) sd(x) / sqrt(length(x))),
        target = target * abs(sapply(by_method, mean))
      )
    }

## How many datasets

If a task is not precise enough, `datasets_needed` says how many
datasets would be, and the largest number counts. They run in whole
batches, at least one, and then it is measured again. You can normally
leave this argument out:
[`needed_for_mcse()`](https://dm-k1.github.io/SimScheduler/reference/needed_for_mcse.md)
is right for every precision that halves with four times the datasets,
as an MCSE does. For another one, give a function of
`(mcse_now, mcse_target, datasets_now)`. It is called for each quantity
apart.

For a fixed number of datasets, give that number, and no stopping rule:
`datasets_needed = 500`.

Stopping on the precision you measured has a small price: results that
look precise by chance stop earlier. Take `first_datasets` large enough
for a fair estimate of the SD.

## Seeds

Every dataset has one seed, made from the master seed of
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md),
the study, the task and the dataset's number. R's generator starts
there, so everything random in the dataset follows from it, whatever the
size of the batches. So the same dataset always gives the same numbers,
and can be made again on its own with
[`run_one()`](https://dm-k1.github.io/SimScheduler/reference/run_one.md).
The name of a task is made from the names of the `generate` function and
its arguments, with their values. So renaming the file, that function or
an argument gives other random numbers. A program outside R, such as
Stan, needs a seed of its own: draw it in the function, as in
`seed <- sample.int(1e9, 1)`. Random numbers drawn inside
[`parallel::mclapply()`](https://rdrr.io/r/parallel/mclapply.html) on
several cores do not follow from the seed either. The analysis starts at
a seed of its own, made from the dataset's and the method's name. The
functions can also use `master_seed`.

## References

Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation
studies to evaluate statistical methods. *Statistics in Medicine,
38*(11), 2074-2102.
[doi:10.1002/sim.8086](https://doi.org/10.1002/sim.8086)

## See also

Other running:
[`create_design()`](https://dm-k1.github.io/SimScheduler/reference/create_design.md),
[`create_plan()`](https://dm-k1.github.io/SimScheduler/reference/create_plan.md),
[`example_study()`](https://dm-k1.github.io/SimScheduler/reference/example_study.md),
[`mcse_of_means()`](https://dm-k1.github.io/SimScheduler/reference/mcse_of_means.md),
[`mcse_proportion()`](https://dm-k1.github.io/SimScheduler/reference/mcse_proportion.md),
[`needed_for_mcse()`](https://dm-k1.github.io/SimScheduler/reference/needed_for_mcse.md),
[`read_study()`](https://dm-k1.github.io/SimScheduler/reference/read_study.md),
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md),
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md),
[`watch_progress()`](https://dm-k1.github.io/SimScheduler/reference/watch_progress.md)
