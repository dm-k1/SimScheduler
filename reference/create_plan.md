# Make a plan in R

`create_plan()` makes a row for every combination of the values you give
it. For a study with several kinds of rows, make a plan of each and put
them together with
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html).
`write_plan()` checks a plan and saves it as the CSV file that
[`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)
reads. Any data frame with the right columns will do.

## Usage

``` r
create_plan(
  generate,
  analyse,
  ...,
  methods = NA,
  target_type = "count",
  target,
  first = NA,
  batch = if (target_type == "count") target else first,
  measured_together = NA
)

write_plan(plan, file)
```

## Arguments

- generate, analyse:

  The study's functions that make one dataset and analyse it.

- ...:

  The columns `arg_...` and `label_...`, each with one or more values,
  such as `arg_n = c(50, 200)` for two rows.

- methods, target_type, target, first, batch, measured_together:

  How much to run, the same for all these rows; see
  [plans](https://dm-k1.github.io/SimScheduler/reference/plans.md).

- plan:

  A data frame.

- file:

  The CSV file: `plan/<study>.csv` in the project folder.

## Value

`create_plan()`: a data frame. `write_plan()`: the name of the file,
invisibly.

## See also

Other running:
[`datasets_needed()`](https://dm-k1.github.io/SimScheduler/reference/datasets_needed.md),
[`example_study()`](https://dm-k1.github.io/SimScheduler/reference/example_study.md),
[`mcse_proportion()`](https://dm-k1.github.io/SimScheduler/reference/mcse_proportion.md),
[`plans`](https://dm-k1.github.io/SimScheduler/reference/plans.md),
[`read_study()`](https://dm-k1.github.io/SimScheduler/reference/read_study.md),
[`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)

## Examples

``` r
plan <- create_plan(
  generate = "sample_of",
  analyse = "t_interval",
  arg_shape = c("normal", "skewed"),
  arg_n = c(10, 50),
  target_type = "mcse",
  target = 0.015,
  first = 100,
  batch = 50
)
plan
#>    generate    analyse arg_shape arg_n target_type target first batch
#> 1 sample_of t_interval    normal    10        mcse  0.015   100    50
#> 2 sample_of t_interval    normal    50        mcse  0.015   100    50
#> 3 sample_of t_interval    skewed    10        mcse  0.015   100    50
#> 4 sample_of t_interval    skewed    50        mcse  0.015   100    50

write_plan(plan, file.path(tempdir(), "t_interval.csv"))
```
