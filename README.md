
<!-- README.md is generated from README.Rmd. Please edit that file -->

# SimScheduler

<!-- badges: start -->

[![CI](https://github.com/dm-k1/SimScheduler/actions/workflows/ci.yaml/badge.svg)](https://github.com/dm-k1/SimScheduler/actions/workflows/ci.yaml)
[![Full
check](https://github.com/dm-k1/SimScheduler/actions/workflows/R-CMD-check.yaml/badge.svg?branch=main)](https://github.com/dm-k1/SimScheduler/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/dm-k1/SimScheduler/graph/badge.svg)](https://app.codecov.io/gh/dm-k1/SimScheduler)
[![R-universe
version](https://dm-k1.r-universe.dev/SimScheduler/badges/version)](https://dm-k1.r-universe.dev/SimScheduler)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

**Keeps all your cores busy until every result is precise enough.**

SimScheduler runs simulation studies until each part is precise enough.
You write what to vary, a function that makes a dataset, a function that
analyses it, and how precise you want it. SimScheduler does the rest:
the workers, the seeds, saving, and working out how many datasets it
takes.

It is made for studies where one dataset takes seconds or minutes, such
as Bayesian models fitted with Stan and other computational methods.
Running more datasets than you need is then expensive, and so is losing
them.

- **Nothing waits.** A setting that needs more joins the queue again
  while the others go on, which helps when one fit takes a second and
  another minutes. In a small test, with fits that differed up to 12
  times in length and targets that took a second round, four workers
  were busy 97% of the time, from the first batch to the last.
- **Every setting stops by itself.** It gets more datasets until its
  measured precision, such as a Monte Carlo standard error, is good
  enough. Any function can measure it.
- **Methods run next to each other.** Methods you compare get the same
  datasets, each on its own worker, and one can be added later.
- **You see how far it is.** `watch_progress()` shows every setting
  live, and how long it still takes at least.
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
setwd(example_study("t_interval_example"))
```

The plan says what runs, and until when. This is `plan/t_interval.R`:

    ## What the study t_interval runs, and until when. Run this file again after a
    ## change in it, from the folder of the project: only the CSV counts

    library(SimScheduler)

    plan <- create_plan(
      generate = "sample_of",
      analyse = create_analysis("t_interval", .from_generate = c(truth = "mean")),
      tasks = create_task(shape = c("normal", "skewed"), n = c(10, 50), mean = 1),
      precision_measure = measure_mcse(0.015),
      summarise = "coverage_table",
      first_datasets = 100,
      batch = 50,
      rfile = "studies/t_interval.R"
    )
    write_plan(plan, "plan/t_interval.csv")

    ## Then: simulation("plan/t_interval.csv", workers = 2)

`create_task()` has the values to vary. Every combination of them is a
setting, with data of its own. The analysis gets only the data, and what
the plan says: here the mean that the data were made with, as `truth`.

This makes `plan/t_interval.csv`, with a row per setting:

    rfile,task,generate,arg_sample_of_shape,arg_sample_of_n,arg_sample_of_mean,analyse,from_generate,precision_measure,target,first_datasets,batch,summarise
    studies/t_interval.R,1,sample_of,normal,10,1,t_interval,truth = mean,measure_mcse,0.015,100,50,coverage_table
    studies/t_interval.R,1,sample_of,normal,50,1,t_interval,truth = mean,measure_mcse,0.015,100,50,coverage_table
    studies/t_interval.R,1,sample_of,skewed,10,1,t_interval,truth = mean,measure_mcse,0.015,100,50,coverage_table
    studies/t_interval.R,1,sample_of,skewed,50,1,t_interval,truth = mean,measure_mcse,0.015,100,50,coverage_table

Your functions are in `studies/t_interval.R`, which the plan names as
`rfile`. Of what the analysis returns, `measured` must become precise
enough, and `other` is only saved:

    ## How often does the 95% t interval of a mean contain the true mean? These are
    ## the functions of the study; plan/t_interval.csv says what runs, and with which
    ## of them

    library(SimScheduler)

    ## One dataset
    sample_of <- function(shape, n, mean) {
      switch(shape, normal = rnorm(n, mean), skewed = rexp(n, rate = 1 / mean))
    }

    ## Its analysis. The plan says that the true mean comes from sample_of()
    t_interval <- function(data, truth) {
      interval <- t.test(data)$conf.int
      list(
        measured = data.frame(
          covered = interval[1] <= truth && truth <= interval[2]
        ),
        other = data.frame(lower = interval[1], upper = interval[2])
      )
    }

    ## The results table
    coverage_table <- function(results) {
      settings <- unname(split(results, results$setting))
      do.call(
        rbind,
        lapply(settings, function(one) {
          data.frame(
            shape = one$shape[1],
            n = one$n[1],
            datasets = nrow(one),
            coverage = mean(one$covered),
            mcse = mcse_proportion(one$covered)
          )
        })
      )
    }

So a new target changes the plan, and not the functions. For a small
study you can leave out the plan, and give the same to `simulation()`
itself, as below. For a fixed number of datasets, use
`precision_measure = measure_count(500)`.

Run it, and look at how many datasets each setting needed. The column
`setting` has its name:

``` r
progress <- simulation("plan/t_interval.csv", workers = 2)
#> Initialising SimScheduler
#> Loading study t_interval
#> Running 4 tasks on 2 workers. To see how far it is: watch_progress()
#> 04:36:50 t_interval/sample_of_skewed_n50_mean1: not precise enough yet, 350
#> more datasets
#> 04:36:50 t_interval/sample_of_normal_n10_mean1: not precise enough yet, 150
#> more datasets
#> 04:36:50 t_interval/sample_of_skewed_n10_mean1: not precise enough yet, 350
#> more datasets
#> 04:36:50 t_interval/sample_of_normal_n50_mean1: not precise enough yet, 150
#> more datasets
#> 04:36:50 t_interval/sample_of_skewed_n50_mean1: done, 450 datasets, precise
#> enough
#> 04:36:50 t_interval/sample_of_normal_n10_mean1: done, 250 datasets, precise
#> enough
#> 04:36:50 t_interval/sample_of_skewed_n10_mean1: done, 450 datasets, precise
#> enough
#> 04:36:50 t_interval/sample_of_normal_n50_mean1: done, 250 datasets, precise
#> enough
#> t_interval: all results in 'results/per_dataset/t_interval.csv'
#> t_interval: results tables in 'results/tables/t_interval': table.csv
#> 04:36:50 Finished after 0:00:02. 4 of 4 tasks done, 0 set aside. Datasets: 1400
#> of 1400.
#>   Nothing more is needed.
progress[c("setting", "status", "asked_for", "precision", "target")]
#>                      setting status asked_for  precision target
#> 1 sample_of_normal_n10_mean1   done       250 0.01431921  0.015
#> 2 sample_of_normal_n50_mean1   done       250 0.01331214  0.015
#> 3 sample_of_skewed_n10_mean1   done       450 0.01416202  0.015
#> 4 sample_of_skewed_n50_mean1   done       450 0.01268106  0.015
summarise_results("t_interval")
#>    shape  n datasets  coverage       mcse
#> 1 normal 10      250 0.9520000 0.01431921
#> 2 normal 50      250 0.9600000 0.01331214
#> 3 skewed 10      450 0.9022222 0.01416202
#> 4 skewed 50      450 0.9244444 0.01268106
```

In a terminal you see every setting while it runs, and the time that is
left. In a script or a log file there is a line for each step, and one
when a setting is done or needs more. To see how far such a run is, also
on a server, open a second terminal:

``` r
watch_progress()
```

When a study is done, `results/` in the project folder has everything:
all results in `per_dataset/` and the tables of `summarise` in
`tables/`, as CSV files, and a receipt in `receipts/`, with the plan,
the seed and the versions of R and the packages. What the workers print
is in `logs/`: after a crash, look there first.

Coverage near 95% is known sooner than lower coverage, so those settings
stop earlier. Any dataset can run again, with its data and its results:

``` r
again <- rerun_datasets("t_interval", "sample_of_skewed_n10_mean1", 7)
#> Compared with what is saved: 1 the same, 0 different and 0 not saved. See
#> `$compared`.
again$data
#> $`7`
#>  [1] 0.3788591 0.2615586 0.9951058 0.7699759 0.5401111 0.0808740 0.7032811
#>  [8] 1.3553004 0.2607377 2.8475410
again$results
#>   covered     lower   upper dataset  shape  n mean                    setting
#> 1    TRUE 0.2407186 1.39795       7 skewed 10    1 sample_of_skewed_n10_mean1
#>   error
#> 1  <NA>
```

### Comparing methods

To compare methods fairly, everything must be the same except the
method. So methods are not an argument of a task, but have an argument
of their own: a list with a name and a function for each. `analyse` gets
one of them as `method`:

``` r
estimate <- function(data, method, truth) {
  list(measured = data.frame(error = method(data) - truth))
}

simulation(
  generate = sample_of,
  analyse = create_analysis(estimate, .from_generate = c(truth = "mean")),
  tasks = create_task(shape = c("normal", "skewed"), n = c(10, 50), mean = 1),
  methods = list(
    mean = function(x) mean(x),
    trimmed_mean = function(x) mean(x, trim = 0.1)
  ),
  precision_measure = measure_mcse(0.02)
)
```

Every method gets the same data and as many datasets, on its own worker.
The results have a column `method` with these names, and you can add a
method later without running the others again.

To compare several values of an argument of a method, such as the scale
of a prior, make it with `create_method()`. Every combination is then a
method:

``` r
methods = list(
  bayes = create_method(
    fit_bayes,
    prior = c("normal", "cauchy"),
    scale = c(0.5, 1)
  ),
  t_test = fit_t
)
```

The names are such as `bayes_normal_scale0.5`, and the results also have
the columns `prior` and `scale`. So you can plot an estimate by all of
them.

### Before a long run

`mode` tries things out, from quick to slow:

- `mode = "dry"`: does your own code work? Three datasets for the first
  setting of each task, with quick stand-ins for the slow functions, in
  a temporary folder.
- `mode = "smoke"`: do the real functions work too? The same, without
  stand-ins. Put a quick value first, as in `n = c(10, 50)`.
- `mode = "estimate"`: how long will it take? Runs the first round of
  every setting and says what is still needed, and how long the longest
  batches take. The full run goes on from there.

``` r
simulation("plan/t_interval.csv", mode = "dry", dry_replacements = list(
  t.test = function(x) list(conf.int = mean(x) + c(-1, 1) * runif(1))
))
```

``` r
simulation("plan/t_interval.csv", mode = "estimate", workers = 2)
```

`?studies` explains tasks and settings, what the functions get and
return, and how the number of datasets is worked out.

## What it does not do

- It does not make data or compute bias and coverage for you: that is
  your own R code. It only calculates the MCSE of one mean or
  proportion; for anything else you make a measure of your own, with
  `create_measure()`.
- It runs on one machine. For a cluster, start it in a job on one node.
- Stopping on a measured precision has a small price: results that look
  precise by chance stop earlier. Start with enough datasets
  (`first_datasets`).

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
  They Are Precise Enough_. R package version 0.4.0.9000,
  <https://github.com/dm-k1/SimScheduler>.

A BibTeX entry for LaTeX users is

  @Manual{,
    title = {SimScheduler: Run Simulation Studies Until They Are Precise Enough},
    author = {D.M. Kloppenburg},
    year = {2026},
    note = {R package version 0.4.0.9000},
    url = {https://github.com/dm-k1/SimScheduler},
  }
```

## AI statement

I used Claude (Claude Code) to help write, test and review the code and
the documentation. I checked and tested every change before it was
merged.
