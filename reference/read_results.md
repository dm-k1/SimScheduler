# Read the results of a study

`read_results()` gives every result so far, with a warning when some
tasks do not have all their datasets yet. `save_results()` writes them
to `results/per_dataset/<study>.csv` in the project folder:
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md)
does that itself when a study is done. `summarise_results()` gives them
to the study's own function `summarise`, which makes the results tables.

## Usage

``` r
read_results(study, drop_failed = FALSE)

save_results(study)

summarise_results(study, ...)
```

## Arguments

- study:

  The study's name, when the working folder is its project or the folder
  around it, or else its file.

- drop_failed:

  Leave out the datasets that failed, and the column `error`? One that
  failed with one method is left out for all.

- ...:

  What `summarise` takes besides the results.

## Value

`read_results()`: a data frame. `save_results()`: the name of the file.
`summarise_results()`: what `summarise` returns.

## Details

How many datasets a task uses follows from the study and what is saved,
as in a run. So after a change of the target, the results are those for
the new target, with a warning when some of their datasets have not run
yet. A study's own `stop_rule` runs for this too.

You get a warning when the code of the study has changed since its
batches were saved, because the results are those of the old code. What
is compared is in the help of
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md),
without its `extra`. The files in `results/` cannot warn you: they are
of the last time that the study was done.

A dataset that failed is a row without results, and the column `error`
says why. With `methods`, the other methods have their results of it.
Datasets that ran early and were not needed are not there. See
[studies](https://dm-k1.github.io/SimScheduler/reference/studies.md).

A dataset for which `measured` has no rows is not in the results. A
warning says how many there are.

The file has a row per row that the analysis gave, with the master seed,
`task` and `dataset` (what
[`run_one()`](https://dm-k1.github.io/SimScheduler/reference/run_one.md)
needs), the arguments and the labels. Columns that hold tables
themselves are only in `read_results()`.

When a study is done,
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md)
also saves what `summarise` returns, as CSV files in
`results/tables/<study>/`: `<name>.csv` for each table of a list, or
`table.csv` when it is one table. So `results/` is all that someone else
needs. Columns that hold lists stay out of the files, and so does what
is not a table, such as a plot. After a change in `summarise`, call
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md)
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
study <- example_study()
run_simulations(study, workers = 0)
#> 15:34:06 t_interval/sample_of_normal_n10: not precise enough yet, 200 more
#> datasets
#> 15:34:06 t_interval/sample_of_normal_n50: not precise enough yet, 100 more
#> datasets
#> 15:34:06 t_interval/sample_of_skewed_n10: not precise enough yet, 500 more
#> datasets
#> 15:34:06 t_interval/sample_of_skewed_n50: not precise enough yet, 150 more
#> datasets
#> 15:34:06 t_interval/sample_of_normal_n10: done, 300 datasets, precise enough
#> 15:34:06 t_interval/sample_of_normal_n50: not precise enough yet, 50 more
#> datasets
#> 15:34:07 t_interval/sample_of_skewed_n10: done, 600 datasets, precise enough
#> 15:34:07 t_interval/sample_of_skewed_n50: not precise enough yet, 50 more
#> datasets
#> 15:34:07 t_interval/sample_of_normal_n50: done, 250 datasets, precise enough
#> 15:34:07 t_interval/sample_of_skewed_n50: done, 300 datasets, precise enough
#> 15:34:07 Ran 0:00:02. 4 of 4 tasks done, 0 set aside. Datasets: 1450 of 1450.
#>   Nothing more is needed.
#> t_interval: all results in
#> /tmp/RtmpDtGgBI/example-196023cc28d9/results/per_dataset/t_interval.csv
#> t_interval: results tables in
#> /tmp/RtmpDtGgBI/example-196023cc28d9/results/tables/t_interval: table.csv
head(read_results(study))
#>   covered       lower    upper dataset  shape  n                 task error
#> 1    TRUE  0.98124063 1.953736       1 normal 10 sample_of_normal_n10  <NA>
#> 2    TRUE  0.45874743 2.431608       2 normal 10 sample_of_normal_n10  <NA>
#> 3    TRUE -0.03437365 1.862345       3 normal 10 sample_of_normal_n10  <NA>
#> 4    TRUE -0.03426657 1.741888       4 normal 10 sample_of_normal_n10  <NA>
#> 5    TRUE  0.26540837 1.796964       5 normal 10 sample_of_normal_n10  <NA>
#> 6    TRUE  0.21899964 1.427025       6 normal 10 sample_of_normal_n10  <NA>
summarise_results(study)
#>    shape  n datasets  coverage       mcse
#> 1 normal 10      300 0.9333333 0.01486023
#> 2 normal 50      250 0.9560000 0.01382705
#> 3 skewed 10      600 0.9133333 0.01160975
#> 4 skewed 50      300 0.9400000 0.01421883
```
