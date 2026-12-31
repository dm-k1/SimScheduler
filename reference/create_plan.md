# A plan: what runs, and until when

`create_plan()` puts the design of a study and all its settings in one
table, with a row per task. `write_plan()` saves it as a CSV file. A
study without a `design` uses the CSV file with its own name.

## Usage

``` r
create_plan(
  design,
  target = NULL,
  first_datasets = NULL,
  batch = if (is.null(datasets_needed)) first_datasets else 1,
  datasets_needed = NULL,
  smoke = list(),
  drop_failed = FALSE
)

write_plan(plan, file)
```

## Arguments

- design:

  What you vary, from
  [`create_design()`](https://dm-k1.github.io/SimScheduler/reference/create_design.md)
  or any data frame. Its columns cannot have the name of a setting; see
  below.

- target, first_datasets, batch:

  The numbers of the stopping rule, as in
  [`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md):
  one for all rows, or one per row.

- datasets_needed:

  A fixed number of datasets, instead of `target` and `first_datasets`.

- smoke, drop_failed:

  As in
  [`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md).

- plan:

  What `create_plan()` gives.

- file:

  The CSV file to write, such as `plan/<study>.csv` in the project
  folder. The folder is made when it is not there.

## Value

`create_plan()`: a data frame, the design with a column for each
setting. Put plans together with
[`rbind()`](https://rdrr.io/r/base/cbind.html), such as for rows with
other targets. `write_plan()`: the name of the file, invisibly.

## Details

With the plan in a file of its own, a new target does not touch the
study's functions, and the CSV shows every row that runs, also in Git.
The study has only functions, and a run needs only its name:

    plan/<study>.R      makes the plan, and ends with write_plan()
    plan/<study>.csv    what runs
    studies/<study>.R   the functions, and simulation() without a design

Only the CSV counts, so run the R file again after a change in it. For a
small study, `design`, `target` and the others can be given to
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md)
itself, without a plan.

## The columns of the settings

What you leave out gets no column.

- `target`, `first_datasets`, `datasets_needed` and `batch`: numbers.

- `smoke`: the batches that a smoke test runs of that row. `2 1` is a
  batch of two datasets and one of one; an empty cell is a row that is
  not tried. You can change it by hand, also per row.

- `smoke_methods`: the methods it tries, with a `;` in between. The same
  in every row.

- `drop_failed`: `TRUE` or `FALSE`, the same in every row.

## See also

Other running:
[`create_design()`](https://dm-k1.github.io/SimScheduler/reference/create_design.md),
[`example_study()`](https://dm-k1.github.io/SimScheduler/reference/example_study.md),
[`mcse_of_means()`](https://dm-k1.github.io/SimScheduler/reference/mcse_of_means.md),
[`mcse_proportion()`](https://dm-k1.github.io/SimScheduler/reference/mcse_proportion.md),
[`needed_for_mcse()`](https://dm-k1.github.io/SimScheduler/reference/needed_for_mcse.md),
[`read_study()`](https://dm-k1.github.io/SimScheduler/reference/read_study.md),
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md),
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md),
[`studies`](https://dm-k1.github.io/SimScheduler/reference/studies.md),
[`watch_progress()`](https://dm-k1.github.io/SimScheduler/reference/watch_progress.md)

## Examples

``` r
plan <- create_plan(
  create_design(shape = c("normal", "skewed"), n = c(10, 50)),
  target = 0.015,
  first_datasets = 100,
  batch = 50,
  smoke = list(rows = list(n = 10))
)
plan
#>    shape  n target first_datasets batch smoke
#> 1 normal 10  0.015            100    50   2 1
#> 2 normal 50  0.015            100    50  <NA>
#> 3 skewed 10  0.015            100    50   2 1
#> 4 skewed 50  0.015            100    50  <NA>

file <- write_plan(plan, file.path(tempdir(), "plan", "t_interval.csv"))
cat(readLines(file), sep = "\n")
#> shape,n,target,first_datasets,batch,smoke
#> normal,10,0.015,100,50,2 1
#> normal,50,0.015,100,50,
#> skewed,10,0.015,100,50,2 1
#> skewed,50,0.015,100,50,
```
