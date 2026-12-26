
<!-- README.md is generated from README.Rmd. Please edit that file -->

# SimScheduler

<!-- badges: start -->

[![CI](https://github.com/dm-k1/SimScheduler/actions/workflows/ci.yaml/badge.svg)](https://github.com/dm-k1/SimScheduler/actions/workflows/ci.yaml)
[![Codecov test
coverage](https://codecov.io/gh/dm-k1/SimScheduler/graph/badge.svg)](https://app.codecov.io/gh/dm-k1/SimScheduler)
[![R-universe
version](https://dm-k1.r-universe.dev/SimScheduler/badges/version)](https://dm-k1.r-universe.dev/SimScheduler)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

SimScheduler runs simulation studies until each part is precise enough.
You write a table with what to run and how precise you want it, and a
few plain R functions that make and analyse one dataset. SimScheduler
does the rest: the workers, the seeds, saving, and working out how many
datasets it takes.

It is made for studies where one dataset takes seconds or minutes, such
as Bayesian models fitted with Stan and other computational methods.
Running more datasets than you need is then expensive, and so is losing
them.

- **Every row has its own target.** A task gets more datasets until its
  measured precision, such as a Monte Carlo standard error, is good
  enough. Any function can measure it, and tasks can be measured
  together.
- **Nothing waits.** A task that needs more joins the end of the queue
  while the others go on, which helps when one fit takes a second and
  another minutes.
- **You can stop it at any time.** Every batch is saved, and the next
  run goes on from there. A budget in core hours stops it for you.
- **Old and new results are not mixed.** When the code has changed since
  the saved results were made, the run stops and says what changed.
- **Any dataset can be made again**, with the same numbers, on its own.

## Installation

``` r
install.packages("SimScheduler", repos = c("https://dm-k1.r-universe.dev", "https://cloud.r-project.org"))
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
task:

    generate,shape,n,precision_measure,precision_target,sample_size_rule,first,batch,measured_together
    sample_of,normal,10,mcse,0.015,square_root,100,50,
    sample_of,normal,50,mcse,0.015,square_root,100,50,
    sample_of,skewed,10,mcse,0.015,square_root,100,50,
    sample_of,skewed,50,mcse,0.015,square_root,100,50,

The functions it names are in `studies/t_interval.R`:

    ## How often does the 95% t interval of a mean contain the true mean?

    ## One dataset. Both shapes have mean 1
    sample_of <- function(condition, dataset) {
      switch(condition$shape, normal = rnorm(condition$n, mean = 1), skewed = rexp(condition$n))
    }

    ## Its results: one row
    analyse <- function(condition, data, dataset) {
      interval <- t.test(data)$conf.int
      data.frame(
        lower = interval[1],
        upper = interval[2],
        covered = interval[1] <= 1 && 1 <= interval[2]
      )
    }

    ## How precise is the coverage now?
    mcse <- function(results) SimScheduler::mcse_proportion(results$covered)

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
            mcse = mcse(one),
            row.names = NULL
          )
        })
      )
    }

You can write the plan by hand, or make it in R:

``` r
create_plan(
  generate = "sample_of",
  shape = c("normal", "skewed"),
  n = c(10, 50),
  precision_measure = "mcse",
  precision_target = 0.015,
  first = 100,
  batch = 50
)
#>    generate  shape  n precision_measure precision_target sample_size_rule first
#> 1 sample_of normal 10              mcse            0.015      square_root   100
#> 2 sample_of normal 50              mcse            0.015      square_root   100
#> 3 sample_of skewed 10              mcse            0.015      square_root   100
#> 4 sample_of skewed 50              mcse            0.015      square_root   100
#>   batch measured_together
#> 1    50                NA
#> 2    50                NA
#> 3    50                NA
#> 4    50                NA
```

`write_plan()` saves it as the CSV, and `run_plans()` also takes the
data frame itself, with the study’s R file.

Run it, and look at how many datasets each task needed:

``` r
progress <- run_plans(plan, workers = 2, budget = 1)
#> t_interval/sample_of_normal_n10: done, 250 datasets
#> t_interval/sample_of_normal_n50: done, 350 datasets
#> t_interval/sample_of_skewed_n50: done, 400 datasets
#> t_interval/sample_of_skewed_n10: done, 450 datasets
#> 4 of 4 groups done, 0 set aside. Core hours: 0.0 spent, about 0.0 more expected.
#> t_interval: all results in /var/folders/84/bfstdm3j2gd3m4dfyvsb8g2m0000gn/T//RtmpSjIX8w/example-17f377a4a209/results/per_dataset/t_interval.csv
progress[c("task", "status", "asked_for", "precision", "precision_target")]
#>                   task status asked_for  precision precision_target
#> 1 sample_of_normal_n10   done       250 0.01277171            0.015
#> 2 sample_of_normal_n50   done       350 0.01336158            0.015
#> 3 sample_of_skewed_n10   done       450 0.01456270            0.015
#> 4 sample_of_skewed_n50   done       400 0.01324229            0.015
summarise_plan(plan)
#>    shape  n datasets  coverage       mcse
#> 1 normal 10      250 0.9640000 0.01277171
#> 2 normal 50      350 0.9371429 0.01336158
#> 3 skewed 10      450 0.8955556 0.01456270
#> 4 skewed 50      400 0.9275000 0.01324229
```

Coverage near 95% is known sooner than lower coverage, so those tasks
stop earlier. One dataset again, with its results:

``` r
run_one(plan, "sample_of_skewed_n10", 7)
#> $data
#>  [1] 0.9295297 1.0636623 0.8536976 1.0412764 0.3211099 1.5747546 1.2363254
#>  [8] 0.3757332 0.3551556 0.6914473
#> 
#> $results
#>       lower    upper covered
#> 1 0.5486048 1.139934    TRUE
```

`?plans` explains the columns of a plan, the functions of a study, and
how the number of datasets is worked out.

## What it does not do

- It does not make data or compute bias and coverage for you: that is
  your own R code. The only ready-made measure is `mcse_proportion()`.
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

The names of a study’s parts (generate, analyse, summarise, condition)
follow SimDesign.

## Citation

``` r
citation("SimScheduler")
To cite package 'SimScheduler' in publications use:

  Kloppenburg D (2026). _SimScheduler: Run Simulation Studies Until
  They Are Precise Enough_. R package version 0.0.0.9000,
  <https://github.com/dm-k1/SimScheduler>.

A BibTeX entry for LaTeX users is

  @Manual{,
    title = {SimScheduler: Run Simulation Studies Until They Are Precise Enough},
    author = {D.M. Kloppenburg},
    year = {2026},
    note = {R package version 0.0.0.9000},
    url = {https://github.com/dm-k1/SimScheduler},
  }
```

## AI statement

I used Claude (Claude Code) to help write, test and review the code and
the documentation. I checked and tested every change before it was
merged.
