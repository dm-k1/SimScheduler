# Read a saved batch, or run it again

`read_batch()` gives a batch as it was saved. `rerun_batch()` runs the
same datasets again with the present code, to compare. It saves nothing.

## Usage

``` r
read_batch(study, task, number, method = NULL)

rerun_batch(study, task, number, method = NULL)
```

## Arguments

- study:

  The study's name, when the working folder is its project or the folder
  around it, or else its file.

- task:

  The task, as in the column `task` of the results.

- number:

  The number of the batch.

- method:

  For a study with `methods`: which of them.

## Value

A list with `results`, `measured` (which of its columns were in
`measured`), and `datasets`: per dataset its seed, seconds, error (`NA`:
it succeeded) and warnings (`NA`: none). `read_batch()` also gives the
`master_seed` and `seeds_made_with`, how seeds were made from it.

## See also

Other results:
[`read_results()`](https://dm-k1.github.io/SimScheduler/reference/read_results.md),
[`run_one()`](https://dm-k1.github.io/SimScheduler/reference/run_one.md)

## Examples

``` r
study <- example_study()
run_simulations(study, workers = 0, budget = 1)
#> 13:35:28 t_interval/sample_of_normal_n50: not precise enough yet, 100 more
#> datasets
#> 13:35:28 t_interval/sample_of_normal_n10: not precise enough yet, 200 more
#> datasets
#> 13:35:28 t_interval/sample_of_skewed_n10: not precise enough yet, 500 more
#> datasets
#> 13:35:28 t_interval/sample_of_skewed_n50: not precise enough yet, 150 more
#> datasets
#> 13:35:28 t_interval/sample_of_normal_n50: not precise enough yet, 50 more
#> datasets
#> 13:35:28 t_interval/sample_of_normal_n10: done, 300 datasets, precise enough
#> 13:35:29 t_interval/sample_of_skewed_n10: done, 600 datasets, precise enough
#> 13:35:29 t_interval/sample_of_skewed_n50: not precise enough yet, 50 more
#> datasets
#> 13:35:29 t_interval/sample_of_normal_n50: done, 250 datasets, precise enough
#> 13:35:29 t_interval/sample_of_skewed_n50: done, 300 datasets, precise enough
#> 13:35:29 Ran 0:00:02. 4 of 4 groups done, 0 set aside. Datasets: 1450 of 1450.
#>   Core hours: less than 0.1 spent, nothing more is needed.
#> t_interval: all results in
#> /tmp/Rtmp4RJbSV/example-1a44651ab95e/results/per_dataset/t_interval.csv
#> t_interval: results tables in
#> /tmp/Rtmp4RJbSV/example-1a44651ab95e/results/tables/t_interval: table.csv
batch <- read_batch(study, "sample_of_skewed_n10", 1)
identical(batch$results, rerun_batch(study, "sample_of_skewed_n10",
1)$results)
#> [1] TRUE
```
