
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

- **Nothing waits.** A task that needs more joins the queue again while
  the others go on, which helps when one fit takes a second and another
  minutes. In a small test, with fits that differed up to 12 times in
  length and targets that took a second round, four workers were busy
  97% of the time, from the first batch to the last.
- **Every row has its own target.** A task gets more datasets until its
  measured precision, such as a Monte Carlo standard error, is good
  enough. Any function can measure it.
- **Methods run next to each other.** Methods you compare get the same
  datasets, each on its own worker, and one can be added later.
- **You see how far it is.** `watch_progress()` shows every task live,
  and how long it still takes at least.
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
study <- example_study("t_interval_example")
```

The plan says what runs, and until when. This is `plan/t_interval.R`:

    ## What the study t_interval runs, and until when. Run this file again after a
    ## change in it, from the folder of the project: only the CSV counts

    library(SimScheduler)

    plan <- create_plan(
      create_design(shape = c("normal", "skewed"), n = c(10, 50)),
      target = 0.015,
      first_datasets = 100,
      batch = 50
    )
    write_plan(plan, "plan/t_interval.csv")

It makes `plan/t_interval.csv`, with a row per task:

    shape,n,target,first_datasets,batch
    normal,10,0.015,100,50
    normal,50,0.015,100,50
    skewed,10,0.015,100,50
    skewed,50,0.015,100,50

The study, `studies/t_interval.R`, has your functions, and ends with
`simulation()`: which functions to use. It finds the plan by its name.
Of what the analysis returns, `measured` must become precise enough, and
`other` is only saved:

    ## How often does the 95% t interval of a mean contain the true mean?

    library(SimScheduler)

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
    coverage_table <- function(results) {
      tasks <- unname(split(results, results$task))
      do.call(
        rbind,
        lapply(tasks, function(one) {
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

    simulation(
      generate = sample_of,
      analyse = t_interval,
      stop_rule = mcse_of_means,
      summarise = coverage_table
    )

So a new target changes the plan, and not the study. For a small study
you can leave out the plan, and give `design`, `target` and the others
to `simulation()` itself. For a fixed number of datasets, give
`datasets_needed = 500` and no `stop_rule`.

Run it, and look at how many datasets each task needed:

``` r
progress <- run_simulations(study, workers = 2)
#> 11:39:49 t_interval/sample_of_skewed_n50: not precise enough yet, 150 more
#> datasets
#> 11:39:49 t_interval/sample_of_skewed_n10: not precise enough yet, 500 more
#> datasets
#> 11:39:50 t_interval/sample_of_normal_n10: not precise enough yet, 200 more
#> datasets
#> 11:39:50 t_interval/sample_of_normal_n50: not precise enough yet, 100 more
#> datasets
#> 11:39:50 t_interval/sample_of_normal_n10: done, 300 datasets, precise enough
#> 11:39:50 t_interval/sample_of_skewed_n50: not precise enough yet, 50 more
#> datasets
#> 11:39:50 t_interval/sample_of_skewed_n10: done, 600 datasets, precise enough
#> 11:39:50 t_interval/sample_of_normal_n50: not precise enough yet, 50 more
#> datasets
#> 11:39:50 t_interval/sample_of_skewed_n50: done, 300 datasets, precise enough
#> 11:39:51 t_interval/sample_of_normal_n50: done, 250 datasets, precise enough
#> 11:39:51 Ran 0:00:04. 4 of 4 tasks done, 0 set aside. Datasets: 1450 of 1450.
#>   Nothing more is needed.
#> t_interval: all results in
#> 't_interval_example/results/per_dataset/t_interval.csv'
#> t_interval: results tables in 't_interval_example/results/tables/t_interval':
#> table.csv
progress[c("task", "status", "asked_for", "precision", "target")]
#>                   task status asked_for  precision target
#> 1 sample_of_normal_n10   done       300 0.01486023  0.015
#> 2 sample_of_normal_n50   done       250 0.01382705  0.015
#> 3 sample_of_skewed_n10   done       600 0.01160975  0.015
#> 4 sample_of_skewed_n50   done       300 0.01421883  0.015
summarise_results(study)
#>    shape  n datasets  coverage       mcse
#> 1 normal 10      300 0.9333333 0.01486023
#> 2 normal 50      250 0.9560000 0.01382705
#> 3 skewed 10      600 0.9133333 0.01160975
#> 4 skewed 50      300 0.9400000 0.01421883
```

In a terminal you see every task while it runs, and the time that is
left. In a script or a log file there are messages, and a summary every
minute. To look at such a run from a second terminal, also on a server:

``` r
watch_progress()
```

When a study is done, `results/` in the project folder has everything:
all results in `per_dataset/` and the tables of `summarise` in
`tables/`, as CSV files, and the plan and the versions of R and the
packages in `versions/`.

Coverage near 95% is known sooner than lower coverage, so those tasks
stop earlier. Any dataset can run again, with its data and its results:

``` r
again <- rerun_datasets(study, "sample_of_skewed_n10", 7)
#> Compared with what is saved: 1 the same, 0 different and 0 not saved. See
#> `$compared`.
again$data
#> $`7`
#>  [1] 0.25635442 2.18955380 0.62254875 0.15051882 0.40430442 0.76588685
#>  [7] 1.88298213 2.85555746 0.08187675 0.03131204
again$results
#>   covered     lower    upper dataset  shape  n                 task error
#> 1    TRUE 0.2012907 1.646888       7 skewed 10 sample_of_skewed_n10  <NA>
```

### Comparing methods

To compare methods fairly, everything must be the same except the
method. So methods are not a column of the design, but have an argument
of their own: a list with a name and a function for each. `analyse` gets
one of them as `method`:

``` r
estimate <- function(data, method) {
  list(measured = data.frame(error = method(data) - 1))
}

simulation(
  design = create_design(shape = c("normal", "skewed"), n = c(10, 50)),
  generate = sample_of,
  analyse = estimate,
  methods = list(
    mean = function(x) mean(x),
    trimmed_mean = function(x) mean(x, trim = 0.1)
  ),
  stop_rule = mcse_of_means,
  target = 0.02,
  first_datasets = 100,
  batch = 50
)
```

Every method gets the same data and as many datasets, on its own worker.
The results have a column `method` with these names, and you can add a
method later without running the others again.

To compare settings of a method, such as the scale of a prior, make it
with `create_method()`. Every combination of the settings is then a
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
the columns `prior` and `scale`. So you can plot an estimate by the
design and a setting.

### Before a long run

`mode` tries things out, from quick to slow:

- `mode = "dry"`: does your own code work? Three datasets per task, with
  quick stand-ins for the slow functions, in a temporary folder.
- `mode = "smoke"`: do the real functions work too? The same, without
  stand-ins. When that takes too long, `smoke` in the plan says what to
  try, such as `smoke = list(rows = list(n = 10), batches = c(2, 1))`.
- `mode = "estimate"`: how long will it take? Runs the first round of
  every task and says what is still needed, and how long the longest
  batches take. The full run goes on from there.

``` r
run_simulations(study, mode = "dry", replace = list(
  t.test = function(x) list(conf.int = mean(x) + c(-1, 1) * runif(1))
))
```

``` r
run_simulations(study, mode = "estimate", workers = 2)
```

`?studies` explains the design, what the functions get and return, and
how the number of datasets is worked out.

## What it does not do

- It does not make data or compute bias and coverage for you: that is
  your own R code. It only calculates the MCSE of means and proportions;
  for anything else you give a `stop_rule` of your own.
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
