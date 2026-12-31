# Read a study without running it

Checks the file as
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md)
does, and gives what is in it. Useful to try or test a study's functions
on their own.

## Usage

``` r
read_study(study, seed = 0)
```

## Arguments

- study:

  The study's name, when the working folder is its project or the folder
  around it, or else its file.

- seed:

  The master seed the functions make their own seeds from.

## Value

A list with `tasks`, a data frame with the name of each task, its
arguments and labels, and how much runs; `arguments`, per task what its
functions get (with `methods`: per method, as `<task>/<method>`); and
`functions`, an environment with all that the file makes.

## See also

Other running:
[`create_design()`](https://dm-k1.github.io/SimScheduler/reference/create_design.md),
[`create_plan()`](https://dm-k1.github.io/SimScheduler/reference/create_plan.md),
[`example_study()`](https://dm-k1.github.io/SimScheduler/reference/example_study.md),
[`mcse_of_means()`](https://dm-k1.github.io/SimScheduler/reference/mcse_of_means.md),
[`mcse_proportion()`](https://dm-k1.github.io/SimScheduler/reference/mcse_proportion.md),
[`needed_for_mcse()`](https://dm-k1.github.io/SimScheduler/reference/needed_for_mcse.md),
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md),
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md),
[`studies`](https://dm-k1.github.io/SimScheduler/reference/studies.md),
[`watch_progress()`](https://dm-k1.github.io/SimScheduler/reference/watch_progress.md)

## Examples

``` r
study <- read_study(example_study())
study$tasks
#>                   task  shape  n target first_datasets batch
#> 1 sample_of_normal_n10 normal 10  0.015            100    50
#> 2 sample_of_normal_n50 normal 50  0.015            100    50
#> 3 sample_of_skewed_n10 skewed 10  0.015            100    50
#> 4 sample_of_skewed_n50 skewed 50  0.015            100    50
study$functions$sample_of(shape = "normal", n = 10)
#>  [1]  1.0700349  0.3608767  0.9500351  0.7485166  1.4447971  3.7554176
#>  [7]  1.0465314  1.5777091  1.1181949 -0.9117205
```
