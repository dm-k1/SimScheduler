# Watch a run while it is busy

Shows how far a run is, in a terminal, and keeps it up to date. At the
top is the whole run: how long it runs, the time that is left, the
workers and each study. Below that is a line for each task (with
`methods`: each method) that is running, and then what happened, newest
first: what is done, needs more datasets or has a dataset that failed.

## Usage

``` r
watch_progress(folder = NULL, seconds = 2, once = !isatty(stdout()))
```

## Arguments

- folder:

  The project folder, with `progress/` in it. `NULL`: the working
  folder, or one in it. When there are more, the run that wrote last.

- seconds:

  How often it looks for something new.

- once:

  Show it once, and do not wait for the end?

## Value

Nothing. It is called for what it shows.

## Details

Start it in a second terminal, in the folder where the run was started:

    Rscript -e 'SimScheduler::watch_progress()'

It only reads the small files that the run writes in `progress/`, every
few seconds. So you can start it and stop it (Ctrl+C) at any time, and
more than once: the run does not notice. It waits when there is no run
yet, and stops by itself when the run is over.

As many tasks are shown as fit in the window, and the others are
counted. A task with a batch that takes more than three times as long as
usual is on top, in red. After that come the tasks that a worker has
now, with the newest batch first, and those that wait for their turn. A
name that is too long for the window loses the parts that all tasks like
it have, and then its middle.

When there is no terminal, as in a log file or the console of RStudio,
it shows once how far the run is.

## On another computer

For a run on a server or a cluster, start it there, for instance with
`ssh -t <server>`. It also works on a copy of the folder `progress/`, if
you keep that up to date.

## See also

Other running:
[`create_design()`](https://dm-k1.github.io/SimScheduler/reference/create_design.md),
[`example_study()`](https://dm-k1.github.io/SimScheduler/reference/example_study.md),
[`mcse_of_means()`](https://dm-k1.github.io/SimScheduler/reference/mcse_of_means.md),
[`mcse_proportion()`](https://dm-k1.github.io/SimScheduler/reference/mcse_proportion.md),
[`needed_for_mcse()`](https://dm-k1.github.io/SimScheduler/reference/needed_for_mcse.md),
[`read_study()`](https://dm-k1.github.io/SimScheduler/reference/read_study.md),
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md),
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md),
[`studies`](https://dm-k1.github.io/SimScheduler/reference/studies.md)

## Examples

``` r
study <- example_study()
run_simulations(study, workers = 0, budget = 1)
#> 19:29:28 t_interval/sample_of_normal_n10: not precise enough yet, 200 more
#> datasets
#> 19:29:28 t_interval/sample_of_normal_n50: not precise enough yet, 100 more
#> datasets
#> 19:29:28 t_interval/sample_of_skewed_n50: not precise enough yet, 150 more
#> datasets
#> 19:29:28 t_interval/sample_of_normal_n10: done, 300 datasets, precise enough
#> 19:29:28 t_interval/sample_of_normal_n50: not precise enough yet, 50 more
#> datasets
#> 19:29:28 t_interval/sample_of_skewed_n50: not precise enough yet, 50 more
#> datasets
#> 19:29:28 t_interval/sample_of_normal_n50: done, 250 datasets, precise enough
#> 19:29:28 t_interval/sample_of_skewed_n50: done, 300 datasets, precise enough
#> 19:29:28 t_interval/sample_of_skewed_n10: not precise enough yet, 500 more
#> datasets
#> 19:29:29 t_interval/sample_of_skewed_n10: done, 600 datasets, precise enough
#> 19:29:29 Ran 0:00:02. 4 of 4 groups done, 0 set aside. Datasets: 1450 of 1450.
#>   Core hours: less than 0.1 spent, nothing more is needed.
#> t_interval: all results in
#> /tmp/RtmpfZ3bSx/example-193a39bfece8/results/per_dataset/t_interval.csv
#> t_interval: results tables in
#> /tmp/RtmpfZ3bSx/example-193a39bfece8/results/tables/t_interval: table.csv
watch_progress(dirname(dirname(study)), once = TRUE)
#> Run: finished at 19:29:29, after 0:00:02.
#> No failed datasets.     Core hours: 0.0 of 1
#>   t  ██████████  4 of 4 groups done   1,450 of 1,450 datasets
#> 
#> WHAT HAPPENED, newest first
#> 19:29:29  t  sample_of_skewed_n10   done 600 datasets
#> 19:29:28  t  sample_of_normal_n10  needs 200 datasets more
#> 19:29:28  t  sample_of_normal_n50  needs 100 datasets more
#> 19:29:28  t  sample_of_skewed_n50  needs 150 datasets more
#> 19:29:28  t  sample_of_normal_n10   done 300 datasets
#> 19:29:28  t  sample_of_normal_n50  needs  50 datasets more
#> 19:29:28  t  sample_of_skewed_n50  needs  50 datasets more
#> 19:29:28  t  sample_of_normal_n50   done 250 datasets
#> 19:29:28  t  sample_of_skewed_n50   done 300 datasets
#> 19:29:28  t  sample_of_skewed_n10  needs 500 datasets more
```
