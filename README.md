
<!-- README.md is generated from README.Rmd. Please edit that file -->

# SimScheduler

<!-- badges: start -->

[![CI](https://github.com/dm-k1/SimScheduler/actions/workflows/ci.yaml/badge.svg)](https://github.com/dm-k1/SimScheduler/actions/workflows/ci.yaml)
[![Weekly
check](https://github.com/dm-k1/SimScheduler/actions/workflows/R-CMD-check.yaml/badge.svg?event=schedule)](https://github.com/dm-k1/SimScheduler/actions/workflows/R-CMD-check.yaml?query=event%3Aschedule)
[![Codecov test
coverage](https://codecov.io/gh/dm-k1/SimScheduler/graph/badge.svg)](https://app.codecov.io/gh/dm-k1/SimScheduler)
[![R-universe
version](https://dm-k1.r-universe.dev/SimScheduler/badges/version)](https://dm-k1.r-universe.dev/SimScheduler)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

**Keeps all your cores busy until every result is precise enough.**

SimScheduler runs simulation studies until each part is precise enough.
You write a table with what to run and how precise you want it, and two
plain R functions: one makes a dataset, the other analyses it.
SimScheduler does the rest: the workers, the seeds, saving, and working
out how many datasets it takes.

It is made for studies where one dataset takes seconds or minutes, such
as Bayesian models fitted with Stan and other computational methods.
Running more datasets than you need is then expensive, and so is losing
them.

- **Nothing waits.** A task that needs more joins the queue again while
  the others go on, which helps when one fit takes a second and another
  minutes. In a small test, with fits that differed up to 12 times in
  length and targets that took a second round, four workers were busy
  97% of the time, from the first batch to the last.
- **Every row has its own target.** A task gets more datasets until its
  measured precision, such as a Monte Carlo standard error, is good
  enough. Any function can measure it, and tasks can be measured
  together.
- **Methods run next to each other.** Methods you compare get the same
  datasets, each on its own worker, and one can be added later.
- **You can stop it at any time.** Every batch is saved, and the next
  run goes on from there. A budget in core hours stops it for you.
- **Old and new results are not mixed.** When the code has changed since
  the saved results were made, the run stops and says what changed.
- **Any dataset can be made again**, with the same numbers, on its own.

## Installation

From [R-universe](https://dm-k1.r-universe.dev):

``` r
install.packages("SimScheduler", repos = c("https://dm-k1.r-universe.dev", "https://cloud.r-project.org"))
```

Or the newest version from GitHub:

``` r
# install.packages("pak")
pak::pak("dm-k1/SimScheduler")
```

## Example

How often does the 95% t interval of a mean contain the true mean, with
normal and with skewed data? `example_study()` makes this study in a
folder of its own.

``` r
library(SimScheduler)
plan <- example_study()
```

A study is two files. The plan, `plan/t_interval.csv`, has one row per
kind of dataset. Its columns say who uses them: `arg_` goes to your
functions, and the others say when there is enough.

    generate,analyse,arg_shape,arg_n,target_type,target,first,batch
    sample_of,t_interval,normal,10,mcse,0.015,100,50
    sample_of,t_interval,normal,50,mcse,0.015,100,50
    sample_of,t_interval,skewed,10,mcse,0.015,100,50
    sample_of,t_interval,skewed,50,mcse,0.015,100,50

The functions it names are in `studies/t_interval.R`. `measured` is what
must become precise enough, and `other` is only saved:

    ## How often does the 95% t interval of a mean contain the true mean?

    ## One dataset. Both shapes have mean 1
    sample_of <- function(shape, n) {
      switch(shape, normal = rnorm(n, mean = 1), skewed = rexp(n))
    }

    ## Its analysis
    t_interval <- function(data) {
      interval <- t.test(data)$conf.int
      list(
        measured = data.frame(covered = interval[1] <= 1 && 1 <= interval[2]),
        other = data.frame(lower = interval[1], upper = interval[2])
      )
    }

    ## The results table
    summarise_study <- function(results) {
      tasks <- unname(split(results, results$task))
      do.call(
        rbind,
        lapply(tasks, function(one) {
          data.frame(
            shape = one$shape[1],
            n = one$n[1],
            datasets = nrow(one),
            coverage = mean(one$covered),
            mcse = SimScheduler::mcse_proportion(one$covered)
          )
        })
      )
    }

To compare methods, make a list with a function for each, and name it in
the plan’s column `methods`. Every method then gets the same data, on
its own worker, and you can add one later without running the others
again. See `?plans`.

You can write the plan by hand, or make it in R:

``` r
create_plan(
  generate = "sample_of",
  analyse = "t_interval",
  arg_shape = c("normal", "skewed"),
  arg_n = c(10, 50),
  target_type = "mcse",
  target = 0.015,
  first = 100,
  batch = 50
)
#>    generate    analyse arg_shape arg_n target_type target first batch
#> 1 sample_of t_interval    normal    10        mcse  0.015   100    50
#> 2 sample_of t_interval    normal    50        mcse  0.015   100    50
#> 3 sample_of t_interval    skewed    10        mcse  0.015   100    50
#> 4 sample_of t_interval    skewed    50        mcse  0.015   100    50
```

`write_plan()` saves it as the CSV, and `run_plans()` also takes the
data frame itself, with the study’s R file.

Run it, and look at how many datasets each task needed:

``` r
progress <- run_plans(plan, workers = 2, budget = 1)
#> t_interval/sample_of_normal_n10: done, 300 datasets
#> t_interval/sample_of_skewed_n10: done, 600 datasets
#> t_interval/sample_of_normal_n50: done, 250 datasets
#> t_interval/sample_of_skewed_n50: done, 300 datasets
#> 4 of 4 groups done, 0 set aside. Datasets: 1450 of 1450 back, 0 running.
#>   Core hours: less than 0.1 spent, about 0.0 more expected (0.0 hours on 2
#>   workers).
#> t_interval: all results in
#> '/var/folders/84/bfstdm3j2gd3m4dfyvsb8g2m0000gn/T//RtmpkW9mXZ/example-8e87f82cd74/results/per_dataset/t_interval.csv'
#> t_interval: results tables in
#> '/var/folders/84/bfstdm3j2gd3m4dfyvsb8g2m0000gn/T//RtmpkW9mXZ/example-8e87f82cd74/results/tables/t_interval':
#> table.csv
progress[c("task", "status", "asked_for", "precision", "target")]
#>                   task status asked_for  precision target
#> 1 sample_of_normal_n10   done       300 0.01486023  0.015
#> 2 sample_of_normal_n50   done       250 0.01382705  0.015
#> 3 sample_of_skewed_n10   done       600 0.01160975  0.015
#> 4 sample_of_skewed_n50   done       300 0.01421883  0.015
summarise_plan(plan)
#>    shape  n datasets  coverage       mcse
#> 1 normal 10      300 0.9333333 0.01486023
#> 2 normal 50      250 0.9560000 0.01382705
#> 3 skewed 10      600 0.9133333 0.01160975
#> 4 skewed 50      300 0.9400000 0.01421883
```

When a study is done, `results/` in the project folder has everything:
all results in `per_dataset/` and the tables of `summarise_study()` in
`tables/`, as CSV files, and the versions of R and the packages in
`versions/`.

Coverage near 95% is known sooner than lower coverage, so those tasks
stop earlier. One dataset again, with its results:

``` r
run_one(plan, "sample_of_skewed_n10", 7)
#> $data
#>  [1] 0.25635442 2.18955380 0.62254875 0.15051882 0.40430442 0.76588685
#>  [7] 1.88298213 2.85555746 0.08187675 0.03131204
#> 
#> $results
#>   covered     lower    upper
#> 1    TRUE 0.2012907 1.646888
```

Before a long run, `mode` tries things out, from quick to slow:

- `mode = "dry"`: does your own code work? Four datasets per task, with
  quick stand-ins for the slow functions, in a temporary folder.
- `mode = "smoke"`: do the real functions work too? The same, without
  stand-ins.
- `mode = "estimate"`: how long will it take? Runs the first round of
  every task and says what is still needed, and how long the longest
  batches take. The full run goes on from there.

``` r
run_plans(plan, mode = "dry", replace = list(
  t.test = function(x) list(conf.int = mean(x) + c(-1, 1) * runif(1))
))
```

``` r
run_plans(plan, mode = "estimate", workers = 2, budget = 1)
```

`?plans` explains the columns of a plan, what the functions return, and
how the number of datasets is worked out.

## What it does not do

- It does not make data or compute bias and coverage for you: that is
  your own R code. It only calculates the MCSE of means and proportions;
  for anything else you name a function of your own in `target_type`.
- It runs on one machine. For a cluster, start it in a job on one node.
- Stopping on a measured precision has a small price: results that look
  precise by chance stop earlier. Start with enough datasets (`first`).

## Related work

- [SimDesign](https://CRAN.R-project.org/package=SimDesign),
  [SimEngine](https://CRAN.R-project.org/package=SimEngine) and
  [piecemeal](https://CRAN.R-project.org/package=piecemeal) run a table
  of conditions in parallel, save the results and can go on after a
  stop, with a number of datasets you choose beforehand. SimDesign is
  well established and does much more: a better choice when fits are
  quick, or when you know how many datasets you need.
- [adempR](https://github.com/adamrsophie/adempR) can also add datasets
  until a target is reached, for one measure and one target per run, and
  has many ready-made measures and reports.
- [targets](https://docs.ropensci.org/targets/) is for whole analysis
  pipelines.

SimScheduler uses [crew](https://wlandau.github.io/crew/) for its
workers and [cached](https://dm-k1.github.io/cached/) to see whether
code has changed.

## Citation

``` r
citation("SimScheduler")
To cite package 'SimScheduler' in publications use:

  Kloppenburg D (2026). _SimScheduler: Run Simulation Studies Until
  They Are Precise Enough_. R package version 0.1.0.9000,
  <https://github.com/dm-k1/SimScheduler>.

A BibTeX entry for LaTeX users is

  @Manual{,
    title = {SimScheduler: Run Simulation Studies Until They Are Precise Enough},
    author = {D.M. Kloppenburg},
    year = {2026},
    note = {R package version 0.1.0.9000},
    url = {https://github.com/dm-k1/SimScheduler},
  }
```

## AI statement

I used Claude (Claude Code) to help write, test and review the code and
the documentation. I checked and tested every change before it was
merged.
