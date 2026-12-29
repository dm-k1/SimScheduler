# Read a plan and its study

Checks the two files as
[`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)
does, and gives what is in them. Useful to try or test a study's
functions on their own.

## Usage

``` r
read_study(study, seed = 0)
```

## Arguments

- study:

  The study's name, when the working folder is its project or the folder
  around it, or else its plan file.

- seed:

  The master seed the functions make their own seeds from.

## Value

A list with `plan`, a data frame with the name of each `task`;
`arguments`, per task what its function gets (with `methods`: per
method, as `<task>/<method>`); and `functions`, an environment with the
study's functions.

## See also

Other running:
[`create_plan()`](https://dm-k1.github.io/SimScheduler/reference/create_plan.md),
[`datasets_needed()`](https://dm-k1.github.io/SimScheduler/reference/datasets_needed.md),
[`example_study()`](https://dm-k1.github.io/SimScheduler/reference/example_study.md),
[`mcse_proportion()`](https://dm-k1.github.io/SimScheduler/reference/mcse_proportion.md),
[`plans`](https://dm-k1.github.io/SimScheduler/reference/plans.md),
[`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)

## Examples

``` r
study <- read_study(example_study())
names(study$arguments)
#> [1] "sample_of_normal_n10" "sample_of_normal_n50" "sample_of_skewed_n10"
#> [4] "sample_of_skewed_n50"
study$functions$sample_of(shape = "normal", n = 10)
#>  [1] -0.4000435  1.2553171 -1.4372636  0.9944287  1.6215527  2.1484116
#>  [7] -0.8218177  0.7526747  0.7558004  0.7172946
```
