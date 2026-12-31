# Describe a simulation study

The end of a study's file: what to run, with which functions, and until
when. It runs nothing:
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md)
does. A mistake that can be seen without running, such as an argument
that no function has, is an error right away. What the functions get and
return is in
[studies](https://dm-k1.github.io/SimScheduler/reference/studies.md).

## Usage

``` r
simulation(
  design,
  generate,
  analyse,
  stop_rule = NULL,
  target = NULL,
  first_datasets = NULL,
  batch = if (is.numeric(datasets_needed)) 1 else first_datasets,
  datasets_needed = needed_for_mcse,
  summarise = NULL,
  methods = NULL,
  smoke = list(),
  drop_failed = FALSE,
  plan = NULL
)
```

## Arguments

- design:

  What you vary: a data frame, see
  [`create_design()`](https://dm-k1.github.io/SimScheduler/reference/create_design.md).
  Give this and the numbers below, or a `plan`.

- generate, analyse:

  The functions that make one dataset and analyse it. `generate` needs a
  name of its own, because the seeds are made from it.

- stop_rule:

  A function that measures how precise the results are:
  [`mcse_of_means()`](https://dm-k1.github.io/SimScheduler/reference/mcse_of_means.md),
  or one of the study. See
  [studies](https://dm-k1.github.io/SimScheduler/reference/studies.md).

- target:

  How small that must be.

- first_datasets:

  How many datasets run before the first measurement.

- batch:

  How many datasets one worker does at a time. Take more when a dataset
  takes less than a second.

- datasets_needed:

  How many datasets are needed in all: a function, that you can normally
  leave out, or a fixed number instead of a stopping rule. See
  [studies](https://dm-k1.github.io/SimScheduler/reference/studies.md).

- summarise:

  A function of all results, that makes the results tables.

- methods:

  Methods to compare when all the rest must stay the same: a list of
  functions with names. Each gets the same datasets, on its own worker.
  See
  [studies](https://dm-k1.github.io/SimScheduler/reference/studies.md).

- smoke:

  What `mode = "smoke"` and `"dry"` try, when that is not everything: a
  list with one or more of these. The rest stays as it is.

  - `rows`: which rows of the design, as a list of columns with the
    values to try, such as `list(n = 50)`. With several columns a row
    must match all.

  - `methods`: the names of the methods.

  - `batches`: how many datasets each batch has, `c(2, 1)` by default:
    for every task a batch of two and a batch of one. A spread can need
    a few more datasets than a mean.

- drop_failed:

  Leave the datasets that failed out of what `summarise` gets? They are
  always in the saved results. See
  [studies](https://dm-k1.github.io/SimScheduler/reference/studies.md).

  `target`, `first_datasets`, `batch` and a fixed number are one number
  for all rows of the design, or one per row.

- plan:

  The design, all these numbers, `smoke` and `drop_failed` in one table,
  instead of the arguments with those names. Leave out both `plan` and
  `design` for the CSV file `plan/<study>.csv` in the project folder. Or
  give the path of another CSV file, seen from the working folder, or
  what
  [`create_plan()`](https://dm-k1.github.io/SimScheduler/reference/create_plan.md)
  gives.

## Value

A list that describes the study.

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
[`studies`](https://dm-k1.github.io/SimScheduler/reference/studies.md),
[`watch_progress()`](https://dm-k1.github.io/SimScheduler/reference/watch_progress.md)

## Examples

``` r
sample_of <- function(n) rnorm(n)
mean_of <- function(data) list(measured = data.frame(mean = mean(data)))

simulation(
  design = create_design(n = c(10, 50)),
  generate = sample_of,
  analyse = mean_of,
  stop_rule = mcse_of_means,
  target = 0.05,
  first_datasets = 20
)
#> A simulation with 2 tasks, until mcse_of_means() is at most 0.05:
#>   sample_of() and then mean_of()
#> ℹ To run it, save it in a file studies/<study>.R: see `run_simulations()`.

# a fixed number of datasets
simulation(
  design = create_design(n = c(10, 50)),
  generate = sample_of,
  analyse = mean_of,
  datasets_needed = 500
)
#> A simulation with 2 tasks, until 500 datasets each:
#>   sample_of() and then mean_of()
#> ℹ To run it, save it in a file studies/<study>.R: see `run_simulations()`.
```
