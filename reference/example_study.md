# A small example study

Copies a small study to a folder, to run, read and change: how often
does the 95% t interval of a mean contain the true mean, with normal and
with skewed data? Each task runs until the coverage is known to an MCSE
of 0.015. It takes about a second. What runs is in
`plan/t_interval.csv`, made by the R file next to it, and the functions
are in `studies/t_interval.R`.

## Usage

``` r
example_study(folder = tempfile("example-"))
```

## Arguments

- folder:

  Where to put it: a folder that does not exist yet.

## Value

The study's file, `studies/t_interval.R` in that folder, for
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md).

## See also

Other running:
[`create_design()`](https://dm-k1.github.io/SimScheduler/reference/create_design.md),
[`create_plan()`](https://dm-k1.github.io/SimScheduler/reference/create_plan.md),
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
study <- example_study()
cat(readLines(study), sep = "\n")
#> ## How often does the 95% t interval of a mean contain the true mean?
#> 
#> library(SimScheduler)
#> 
#> ## One dataset. Both shapes have mean 1
#> sample_of <- function(shape, n) {
#>   switch(shape, normal = rnorm(n, mean = 1), skewed = rexp(n))
#> }
#> 
#> ## Its analysis
#> t_interval <- function(data) {
#>   interval <- t.test(data)$conf.int
#>   list(
#>     measured = data.frame(covered = interval[1] <= 1 && 1 <= interval[2]),
#>     other = data.frame(lower = interval[1], upper = interval[2])
#>   )
#> }
#> 
#> ## The results table
#> coverage_table <- function(results) {
#>   tasks <- unname(split(results, results$task))
#>   do.call(
#>     rbind,
#>     lapply(tasks, function(one) {
#>       data.frame(
#>         shape = one$shape[1],
#>         n = one$n[1],
#>         datasets = nrow(one),
#>         coverage = mean(one$covered),
#>         mcse = mcse_proportion(one$covered)
#>       )
#>     })
#>   )
#> }
#> 
#> simulation(
#>   generate = sample_of,
#>   analyse = t_interval,
#>   stop_rule = mcse_of_means,
#>   summarise = coverage_table
#> )
```
