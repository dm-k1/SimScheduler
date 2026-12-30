# Run one dataset again

Makes one dataset and analyses it, with the seed it has in a run and the
present code. Works for any dataset, also one that never ran. Saves
nothing.

## Usage

``` r
run_one(study, task, dataset, method = NULL)
```

## Arguments

- study:

  The study's name, when the working folder is its project or the folder
  around it, or else its file.

- task, dataset:

  Which one: one task and one number, as in the columns of the results.

- method:

  For a study with `methods`: one of them. `NULL`: all.

## Value

A list with `data`, what `generate` made, and `results`, its `measured`
and `other` in one table.

## See also

Other results:
[`read_batch()`](https://dm-k1.github.io/SimScheduler/reference/read_batch.md),
[`read_results()`](https://dm-k1.github.io/SimScheduler/reference/read_results.md)

## Examples

``` r
study <- example_study()
one <- run_one(study, "sample_of_skewed_n10", 7)
one$data
#>  [1] 0.25635442 2.18955380 0.62254875 0.15051882 0.40430442 0.76588685
#>  [7] 1.88298213 2.85555746 0.08187675 0.03131204
one$results
#>   covered     lower    upper
#> 1    TRUE 0.2012907 1.646888
```
