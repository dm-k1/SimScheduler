# A small example study

Copies a small study to a folder, to run, read and change: how often
does the 95% t interval of a mean contain the true mean, with normal and
with skewed data? Each task runs until the coverage is known to an MCSE
of 0.015. It takes about a second.

## Usage

``` r
example_study(folder = tempfile("example-"))
```

## Arguments

- folder:

  Where to put it: a folder that does not exist yet.

## Value

The plan file, for
[`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md).
The study's functions are in `studies/t_interval.R` in the same folder.

## See also

Other running:
[`create_plan()`](https://dm-k1.github.io/SimScheduler/reference/create_plan.md),
[`datasets_needed()`](https://dm-k1.github.io/SimScheduler/reference/datasets_needed.md),
[`mcse_proportion()`](https://dm-k1.github.io/SimScheduler/reference/mcse_proportion.md),
[`plans`](https://dm-k1.github.io/SimScheduler/reference/plans.md),
[`read_study()`](https://dm-k1.github.io/SimScheduler/reference/read_study.md),
[`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)

## Examples

``` r
plan <- example_study()
read.csv(plan)
#>    generate    analyse arg_shape arg_n target_type target first batch
#> 1 sample_of t_interval    normal    10        mcse  0.015   100    50
#> 2 sample_of t_interval    normal    50        mcse  0.015   100    50
#> 3 sample_of t_interval    skewed    10        mcse  0.015   100    50
#> 4 sample_of t_interval    skewed    50        mcse  0.015   100    50
cat(readLines(file.path(dirname(dirname(plan)), "studies", "t_interval.R")), sep = "\n")
#> ## How often does the 95% t interval of a mean contain the true mean?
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
#> summarise_study <- function(results) {
#>   tasks <- unname(split(results, results$task))
#>   do.call(
#>     rbind,
#>     lapply(tasks, function(one) {
#>       data.frame(
#>         shape = one$shape[1],
#>         n = one$n[1],
#>         datasets = nrow(one),
#>         coverage = mean(one$covered),
#>         mcse = SimScheduler::mcse_proportion(one$covered)
#>       )
#>     })
#>   )
#> }
```
