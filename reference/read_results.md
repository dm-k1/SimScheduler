# Read the results of a study

`read_results()` gives every result so far, with a warning when some
tasks do not have all their datasets yet. `save_results()` writes them
to `results/per_dataset/<study>.csv` in the project folder:
[`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)
does that itself when a study is done. `summarise_plan()` gives them to
the study's own `summarise_study()`, which makes the results tables.

## Usage

``` r
read_results(study)

save_results(study)

summarise_plan(study, ...)
```

## Arguments

- study:

  The study's name, when the working folder is its project or the folder
  around it, or else its plan file.

- ...:

  What `summarise_study()` takes besides the results.

## Value

`read_results()`: a data frame. `save_results()`: the name of the file.
`summarise_plan()`: what `summarise_study()` returns.

## Details

How many datasets a task uses follows from the plan and what is saved,
as in a run. So after a change of the target, the results are those for
the new target, with a warning when some of their datasets have not run
yet. A study's own function in `target_type` runs for this too.

The file has a row per row that the analysis gave, with the master seed,
`task` and `dataset` (what
[`run_one()`](https://dm-k1.github.io/SimScheduler/reference/run_one.md)
needs), the arguments and the labels. Columns that hold tables
themselves are only in `read_results()`.

When a study is done,
[`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)
also saves what `summarise_study()` returns, as CSV files in
`results/tables/<study>/`: `<name>.csv` for each table of a list, or
`table.csv` when it is one table. So `results/` is all that someone else
needs. Columns that hold lists stay out of the files, and so does what
is not a table, such as a plot. After a change in `summarise_study()`,
call
[`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)
again: it makes the tables again and runs nothing twice.

`results/versions/<study>.txt` says with which versions of R and the
packages each task started: those that were loaded in your own R
session, and those that the study's functions use with `::`. A package
that a function loads itself, with
[`library()`](https://rdrr.io/r/base/library.html) inside it, is not
there. To have it too, put
[`library()`](https://rdrr.io/r/base/library.html) at the top of the
study's file.

## See also

Other results:
[`read_batch()`](https://dm-k1.github.io/SimScheduler/reference/read_batch.md),
[`run_one()`](https://dm-k1.github.io/SimScheduler/reference/run_one.md)

## Examples

``` r
plan <- example_study()
run_plans(plan, workers = 0, budget = 1)
#> t_interval/sample_of_normal_n10: done, 300 datasets
#> t_interval/sample_of_skewed_n10: done, 600 datasets
#> t_interval/sample_of_normal_n50: done, 250 datasets
#> t_interval/sample_of_skewed_n50: done, 300 datasets
#> 4 of 4 groups done, 0 set aside. Core hours: less than 0.1 spent, about 0.0 more expected (0.0 hours on 1 worker).
#> t_interval: all results in /tmp/RtmpPAGIlq/example-19603f2906a0/results/per_dataset/t_interval.csv
#> t_interval: results tables in /tmp/RtmpPAGIlq/example-19603f2906a0/results/tables/t_interval: table.csv
head(read_results(plan))
#>   covered       lower    upper dataset  shape  n measured_together
#> 1    TRUE  0.98124063 1.953736       1 normal 10                NA
#> 2    TRUE  0.45874743 2.431608       2 normal 10                NA
#> 3    TRUE -0.03437365 1.862345       3 normal 10                NA
#> 4    TRUE -0.03426657 1.741888       4 normal 10                NA
#> 5    TRUE  0.26540837 1.796964       5 normal 10                NA
#> 6    TRUE  0.21899964 1.427025       6 normal 10                NA
#>                   task
#> 1 sample_of_normal_n10
#> 2 sample_of_normal_n10
#> 3 sample_of_normal_n10
#> 4 sample_of_normal_n10
#> 5 sample_of_normal_n10
#> 6 sample_of_normal_n10
summarise_plan(plan)
#>    shape  n datasets  coverage       mcse
#> 1 normal 10      300 0.9333333 0.01486023
#> 2 normal 50      250 0.9560000 0.01382705
#> 3 skewed 10      600 0.9133333 0.01160975
#> 4 skewed 50      300 0.9400000 0.01421883
```
