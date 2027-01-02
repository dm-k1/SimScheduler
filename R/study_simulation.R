#' How to write a study
#'
#' A study is a function that makes one dataset, a function that analyses it, and
#' what varies. [simulation()] runs it until it is precise enough:
#'
#' ```
#' library(SimScheduler)
#'
#' sample_of <- function(n, mean) rnorm(n, mean)
#' t_interval <- function(data, truth) ...
#' coverage_table <- function(results) ...
#'
#' simulation(
#'   generate = sample_of,
#'   analyse = create_analysis(t_interval, .from_generate = c(truth = "mean")),
#'   tasks = create_task(n = c(10, 50), mean = 1),
#'   precision_measure = measure_mcse(0.015),
#'   summarise = coverage_table,
#'   study = "intervals"
#' )
#' ```
#'
#' The analysis needs the true mean to see if the interval contains it, so it gets
#' `mean` as `truth`. When it needs only the data, `analyse = t_interval` is
#' enough.
#'
#' The folders `batches/`, `progress/`, `logs/` and `results/` come in the
#' working folder. From there the results are read by the name of the study:
#' `read_results("intervals")`.
#'
#' @section Three ways to write it:
#' They give the same results, and a change from one to another keeps the saved
#' batches, as long as the code of the functions and the name of the study stay the
#' same.
#'
#' * **Everything in the call**, as above: for a small study.
#' * **A plan in R**: [create_plan()] makes a table with what runs and until when,
#'   with a row per setting, and `simulation(plan)` runs it. So you can look at
#'   every row first.
#' * **A CSV file and an R file**, for a study that lasts. [write_plan()] saves
#'   the plan as a CSV file, which has the names of the functions, and of the R file
#'   that has the functions themselves (`rfile`). `simulation("plan/intervals.csv")`
#'   is then enough. Git shows which rows changed, and a new target leaves the
#'   functions as they were. Only the CSV counts, so make it again after a change in
#'   the plan. [example_study()] makes a small one to look at and change.
#'
#' The plan that the results were made with is saved next to them, in
#' `results/receipts/<study>.csv`. The receipt is `results/receipts/<study>.md`: it
#' has the call that runs the study again, with its seed, and the versions of R and
#' the packages.
#'
#' @section Where the functions come from:
#' **Without `rfile`** they come from your session: from where you call
#' `simulation()`. What they use goes along to the workers: your other functions
#' and your variables, with the value that they have at that moment. A message says
#' which, because a variable that is still there from an hour ago is easily missed:
#'
#' ```
#' intervals: taken from your session: `cut_off` = 0.05 and draw()
#' ```
#'
#' They are saved in `batches/`, so the results can also be read in a new
#' session. A name that is made from text while it runs, as in `get("cut_off")`, is
#' not seen: name it in the code. A connection or a compiled model that lives only
#' in this session cannot go along: make it inside the function that uses it.
#'
#' **With `rfile`** all of them come from that file, by their name, and nothing of
#' your session is used. So a study gives the same results tomorrow, and for
#' someone else. The file can also call `simulation()` or [write_plan()] itself:
#' they do nothing while it is read. It can use another file with
#' `source("shared.R", local = TRUE)`. The path of `rfile` is seen from the working
#' folder; if it is not there, the folder of the CSV file is tried.
#'
#' @section Tasks and settings:
#' A task is what you write: one [create_task()], with one or more values for each
#' argument of the `generate` function. Every combination of the values is a
#' setting. A setting is one kind of dataset: it has data of its own, and stops
#' by itself. Methods are compared within a setting: see below.
#'
#' The plan has a number for each task, and a row for each setting:
#'
#' | `task` | `generate` | `arg_sample_of_n` |
#' |---|---|---|
#' | 1 | `sample_of` | 10 |
#' | 1 | `sample_of` | 50 |
#'
#' The results and the progress table have the name of the setting:
#'
#' | `mean` | `dataset` | `n` | `setting` |
#' |---|---|---|---|
#' | 0.93 | 1 | 10 | `sample_of_n10` |
#' | 1.02 | 1 | 50 | `sample_of_n50` |
#'
#' Every argument must be one of the `generate` function. It gets `dataset` too,
#' the number of the dataset, if it has an argument with that name.
#'
#' * An `NA` is not passed, so the function's default counts.
#' * A name that begins with `.label_` is only for the results tables:
#'   `.label_criterion` is the column `criterion` there.
#' * What differs only in the analysis, such as the `alpha` of a test, is a method:
#'   see below. One value for all goes in [create_analysis()].
#' * An argument holds only text, numbers, `TRUE` and `FALSE`. A formula, a model
#'   or a function is an error: make it in the function, and give its name.
#'   So is a number that is almost whole, because a calculation such as `0.29 *
#'   100` gives 28.999999999999996, and [rnorm()] then makes 28 numbers: use
#'   `round(0.29 * 100)`.
#'
#' Only the functions and their arguments decide what a dataset is. The labels
#' and how many datasets run can change without making saved results invalid.
#'
#' @section The functions:
#' **`generate`** makes one dataset, in any form.
#'
#' **`analyse`** gets it as `data`. Everything else that it needs, such as the
#' true value, you say with [create_analysis()]: nothing is passed because the
#' names happen to be the same. It returns a list:
#'
#' * `measured`: a data frame with what must become precise enough. For
#'   [measure_mcse()] that is one column, with one number per dataset. A measure
#'   of your own can use more columns and rows.
#' * `other`: a data frame with as many rows, with what is only saved, such as
#'   diagnostics. May be left out. It is not used to decide when a setting stops.
#'
#' Their columns need other names than the arguments and labels, `method` and
#' the arguments of the methods (with `methods`), `setting`, `dataset`, `master_seed` and `error`: the results get
#' those from the plan and from SimScheduler. A name that is taken is an
#' error, unless it is of a column that is `NA` in that row.
#'
#' **`summarise`** makes the results tables: a data frame, or a list of them
#' with names. [simulation()] saves them when the study is done, and
#' [summarise_results()] gives them. It gets the rows of all datasets, with
#' `measured`, `other`, `dataset`, `setting`, the arguments and the labels, and
#' also the datasets that failed: see below.
#'
#' @section Datasets that fail:
#' When `generate`, `analyse` or a method gives an error, that dataset failed.
#' Others take its place, so it never counts for the precision. It stays in
#' the results, so that you can see it: as one row without `measured` and
#' `other`, and with the error in the column `error`, which is empty for the
#' others.
#'
#' `summarise` gets these rows too, so a plain `mean()` gives `NA` and you
#' notice. Not everything does: `aggregate()` with a formula leaves out an `NA`
#' silently, and `nrow()` counts the row. A run says how many datasets failed.
#' With `drop_failed = TRUE`, `summarise` gets only the
#' datasets that count, without the column `error`.
#'
#' A model that ran but did not converge has not failed. Return that as a column
#' in `other`, and decide in `summarise` what to do with it.
#'
#' @section Several methods:
#' To compare methods fairly, everything must be the same except the method: the
#' same settings, the same data and as many datasets. That is why
#' methods have an argument of their own, and are not an argument of a task.
#'
#' `methods` is a list with a function per method, and
#' `analyse` gets one of them as `method`:
#'
#' ```
#' compared <- list(mean = function(x) mean(x), median = function(x) median(x))
#' ```
#'
#' A batch is a few datasets for one method, and this is what a worker does with
#' it:
#'
#' ```
#' for each dataset:
#'   set the dataset's seed
#'   data   <- generate(n)
#'   result <- analyse(data, method)
#' ```
#'
#' * **The same data.** `generate` never sees the method, so every method gets
#'   the same data. They are made again for each, not sent around.
#' * **The same number of datasets** for every method: the one that needs most
#'   decides. When a method is back and not precise enough, more datasets start
#'   for all of them, without waiting for the others.
#' * **A dataset that fails with one method** does not count for the others
#'   either. They do run it, so the results show what they gave there.
#'   `drop_failed = TRUE` leaves it out for all of them.
#' * **A method that fails too often** sets the whole setting aside, with all its
#'   methods: see `max_failed_datasets` in [simulation()].
#' * **A method can be added or changed** later, and only that one has to run.
#'   Every setting is saved for each method apart, so a change in one method leaves
#'   the others as they are. When `generate` or `analyse` changes, everything has
#'   to run again.
#'
#' The results have a column `method`, with its name in the list.
#'
#' To compare several values of an argument of a method, make it with
#' [create_method()]. Every combination is then a method:
#'
#' ```
#' fit_bayes <- function(data, prior, scale) ...
#' fit_t <- function(data) ...
#'
#' methods = list(
#'   bayes = create_method(
#'     fit_bayes,
#'     prior = c("normal", "cauchy"),
#'     scale = c(0.5, 1)
#'   ),
#'   t_test = fit_t
#' )
#' ```
#'
#' * `analyse` still calls `method(data)`: the arguments are filled in. Only the
#'   method gets them, and not `generate` or `analyse`.
#' * The name has the arguments in it, such as `bayes_normal_scale0.5`. The
#'   results also have a column for each argument, `NA` for a method without it,
#'   so you can plot an estimate by any of them.
#' * New values can be added later, and only those run. A new argument changes the
#'   names, so that method runs again, except where the argument is `NA`.
#' * Use arguments for other values in the same code, and separate methods for
#'   other code, such as `fit_normal()` and `fit_cauchy()`. A change in a function
#'   is a change for all its arguments.
#' * The data are made again for every combination. When that is slow and the
#'   method is quick, let one method return a row for each value in `measured`,
#'   with a measure of your own.
#'
#' @section When a setting stops:
#' `precision_measure` says it: `measure_mcse(0.015)` until the Monte Carlo
#' standard error (MCSE) of the mean is at most 0.015, and `measure_count(500)`
#' for a fixed number of datasets. For several means, or anything else than a
#' mean, make a measure of your own with [create_measure()].
#'
#' The first `first_datasets` datasets run before anything is measured. Then it
#' is worked out how many a setting needs, and those run in batches.
#'
#' @section Seeds:
#' Every dataset has one seed, made from the master seed (`seed` in [simulation()]),
#' the name of the `generate` function, the arguments that it gets with their
#' values, and the dataset's number. R's generator starts there, so
#' everything random in the dataset follows from it, whatever the size of the
#' batches. So the same dataset always gives the same numbers, and can be made
#' again on its own with [rerun_datasets()].
#'
#' The order in which you write arguments, methods, tasks or rows does not
#' change the seeds, and neither does the name of the study. Nor do the values that
#' only the analysis gets. Renaming the
#' `generate` function or one of its arguments does: that gives other random
#' numbers.
#'
#' Two studies with the same `generate` function, arguments and master seed get
#' the same data, which is good to compare them, but they are not independent. For
#' independent data, give [simulation()] another `seed`. The methods of a
#' setting get the same data too.
#'
#' The analysis starts at a seed of its own, made from the dataset's seed and
#' number. It is the same for every method, so that only the method differs. Two
#' methods that do the same give the same answers; a method that draws more
#' random numbers than another gets out of step with it. A measure and
#' `summarise` that draw random numbers have a seed too, so they give the same answer every time. The
#' functions can also use `master_seed`.
#'
#' A program outside R, such as Stan, needs a seed of its own: draw it in the
#' function, as in `seed <- sample.int(1e9, 1)`. Random numbers drawn inside
#' [parallel::mclapply()] on several cores do not follow from the seed either.
#'
#' @references Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using
#'   simulation studies to evaluate statistical methods. *Statistics in
#'   Medicine, 38*(11), 2074-2102. \doi{10.1002/sim.8086}
#' @name studies
#' @family running
NULL

#' Run a simulation study until it is precise enough
#'
#' Makes datasets, analyses them, and goes on until the answer is precise enough.
#' Give it what runs and until when, in the call itself or as a plan. What the
#' functions get and return, and the ways to write a study, are in [studies].
#'
#' The settings run on several workers. A setting is one combination of the
#' arguments of a task, and a batch some of its datasets. With `methods`, a batch is
#' for one method, and the methods of a setting are measured together: it is done
#' when all of them are. When the last batch of a setting is back, its precision is
#' measured. If that is not enough, the datasets it still lacks join the queue.
#' No setting waits for another.
#'
#' Every setting first gets one batch, so that you soon know how long all of it
#' takes. Then come the rest of the first datasets of each setting, and after that
#' all others. Within these the longest batch goes first. The order never
#' changes the results.
#'
#' When you change `target`, the next run measures again from `first_datasets`
#' on. It uses the saved batches, so nothing runs twice.
#'
#' Batches are saved in `batches/` in the working folder, in one file per setting
#' and method. That is at once, or within a minute or so when they are short and
#' many. So a run that stopped goes on where it was when you call
#' `simulation()` again. Two runs cannot work on the same study at the same
#' time: the second one stops with an error. `progress/` shows how far each setting
#' is, and a study whose settings are all done gets its final table in
#' `results/per_dataset/` and its results tables in `results/tables/`, and a
#' receipt in `results/receipts/` (see [save_results()]).
#'
#' @section Several studies at once:
#' `plan` can be more than one: `simulation(c("plan/a.csv", "plan/b.csv"))`, or a
#' list of plans from [create_plan()]. They share the workers, the `budget`, the
#' `seed` and the progress. So when one is waiting for its last batches, the
#' workers go on with another. Each keeps its own name, functions, folder and
#' results tables, and gives the same results as when it runs alone. Two studies
#' with the same name are an error.
#'
#' @section Before the full run:
#' `mode` says what kind of run it is. From quick to slow:
#'
#' * `"dry"`: does your own code work? The first setting of each task, with every
#'   method: three datasets, in a batch of two and a batch of one. Quick
#'   stand-ins (`dry_replacements`) take the place of functions that take long, such as a
#'   fit with Stan. Everything around them is real.
#' * `"smoke"`: do the real functions work too? The same without stand-ins. It
#'   says which settings are slowest, and what the first round will cost when
#'   every task has one setting. So put a quick value first, as in `n = c(50,
#'   1000)`. Must another one be tried too, give it a [create_task()] of its own.
#' * `"estimate"`: how long will it take? Runs the first round of every setting
#'   (`first_datasets`, or one batch when the number of datasets is fixed),
#'   works out what is still needed, and stops. Nothing is lost: the full run
#'   goes on from there. When the first round is there already nothing runs, so
#'   you can also ask what is left of a run that stopped. It also says how long
#'   the longest batches take. Start with a small `batch` if you do not
#'   know that yet, and change it before the full run if needed. Then leave
#'   it as it is: datasets come in whole batches, so another `batch` can give a
#'   few more or less of them.
#' * `"full"`: until every setting is precise enough. At the end it says which
#'   settings were slowest.
#'
#' `"dry"` and `"smoke"` work in a temporary folder, so nothing in your working
#' folder changes. The numbers mean nothing. They check that no dataset fails, that the
#' precision can be measured, that `summarise` makes its tables, and that a
#' dataset gives the same results when it is run again. The folder stays until
#' you close R, and they say how to look at the tables in it. It is an error
#' when a study has a problem; the other studies are tried first. You get a
#' warning when a results table is empty or has `NaN` or `Inf`; with so few
#' datasets that is not always a mistake.
#'
#' @section How far is it:
#' In a terminal, also that of VS Code, a run shows the dashboard of
#' [watch_progress()], renewed every few seconds. At the end you get back what
#' was on the screen, with a short summary below it. In the console of RStudio it
#' is one line with the time that is left. With `workers = 0` both wait until a
#' batch is ready.
#'
#' Elsewhere, such as with `Rscript` or in a log file, there are messages: a line
#' for each step, such as loading a study, and one when a setting is done, needs
#' more datasets, is set aside or has a dataset that failed. In between there is
#' nothing, so with slow fits it can be quiet for hours. [watch_progress()] then
#' shows that it still runs, and the time that is left. That is "not known yet"
#' until every setting is timed, and "at least" while a setting can still need
#' more once it is measured. An estimate gives two times: its own, and that of the
#' full run after it.
#'
#' The dashboard can also be opened in a second terminal, with
#' [watch_progress()]. Core hours are shown when there is a `budget`, and for an
#' estimate and a smoke test.
#'
#' @section When the code changes:
#' Before anything runs, the code of each setting, its arguments and the versions
#' of the packages it uses are compared with those its saved batches were made
#' with. If they differ the run stops, says what changed, and leaves the batches
#' alone. What is compared, and what is not, is in the help of
#' [cached::cached()].
#'
#' With `methods`, every setting is compared and saved for each method apart. A
#' method counts as changed when code that it uses has changed. Code that several
#' methods share, such as a function that all of them call, counts for all of
#' them, also when the change matters for only one.
#'
#' Of a package only the version counts, and its commit when it was installed
#' from GitHub. So a change in a package without a new version goes unnoticed:
#' give your own package a new version when you change it.
#'
#' If you are sure that the change cannot affect the results, such as a clearer
#' message, name it as the error does: `ignore_changed_code = "draw"`. The saved
#' batches are then kept, and count as made with the code you have now. Use it
#' for one run, and leave it out after that. Otherwise delete the folder of the
#' setting in `batches/`, and it runs again.
#'
#' The arguments of a method share its function: see [create_method()]. If you
#' repaired something that only matters for `prior = "cauchy"`, delete the folders
#' of those combinations, such as `batches/<study>/*/bayes_cauchy_*`, and run once
#' with `ignore_changed_code = "method"`. The others then keep their batches. It ignores every
#' change in a method, so look at the list that the error gives first.
#'
#' @section When a study goes on:
#' Results can also depend on something that the code does not show, such as a
#' data file or a program outside R. So before anything new runs, the last saved
#' dataset that did not fail runs again, for each setting that still has something
#' to run. A message says that the results are the same, or a warning says which
#' setting and dataset are not. The run goes on in both cases: a difference can be
#' meant, and another kind of processor can give small ones.
#'
#' Only `measured` decides: what is in `other`, such as a time, may change. It
#' costs one dataset per setting, on the workers, and that is not in the core
#' hours.
#'
#' For a program outside R, such as CmdStan, you can also stop the run as soon as
#' its version changes: see `stop_if_changed`.
#'
#' @section When something goes wrong:
#' A dataset that failed stays failed, also in later runs: with the same seed it
#' mostly fails again. If the reason was outside the code, such as a full disk,
#' delete the folder of the setting in `batches/`, and all of it runs again.
#'
#' What the workers print is kept in `logs/` in the working folder, next to
#' `batches/`. Each run has a folder there with its date and time. After a crash
#' it is the first place to look. Nothing is deleted from it, so you can do that
#' yourself.
#'
#' There is no time limit. A fit that never ends keeps its worker busy until you
#' stop the run, so give such an analysis a limit of its own.
#'
#' @param plan What runs, as one table: what [create_plan()] gives, or the path
#'   of a CSV file. For several studies: a list of them, or several paths. `NULL`:
#'   the arguments up to `drop_failed` say it. With a plan these are in the plan,
#'   and only `analyse`, `methods` and `summarise` can still be given here, when the
#'   plan does not name them.
#' @param generate The function that makes one dataset. It needs a name of its
#'   own, because the seeds are made from it.
#' @param analyse The function that analyses it. When it needs more than the data,
#'   such as the true value: what [create_analysis()] gives.
#' @param tasks What varies: a [create_task()], such as `create_task(n = c(10,
#'   50))`, a list of them, or a data frame with a row per task. Without it, one
#'   kind of dataset runs.
#' @param precision_measure When a setting has enough datasets:
#'   `measure_mcse(0.02)`, until the mean is that precise, `measure_count(500)`, a fixed number, or
#'   one of your own. See [measure_mcse()].
#' @param methods Methods to compare when all the rest must stay the same: a
#'   list of functions with names, or of what [create_method()] gives when a
#'   method has arguments to compare. Each gets the same datasets, on its own worker. See
#'   [studies].
#' @param summarise A function of all results, that makes the results tables.
#' @param first_datasets How many datasets run before the first measurement.
#'   `NULL`: 100, and none with `measure_count()`.
#' @param batch How many datasets one worker does at a time. When fewer are
#'   needed, the batch is smaller. Take fewer when one dataset takes long.
#' @param max_failed_datasets A setting with more failed datasets than this is set
#'   aside. With `methods` that is the whole setting when one of them has more,
#'   because the setting is the comparison. The message and the progress table name
#'   that method. Others take the place of a failed dataset. What ran early and is
#'   not needed does not count here. With a larger number the next run goes on
#'   with the saved batches.
#' @param drop_failed Leave the datasets that failed out of what `summarise`
#'   gets? They are always in the saved results. See [studies].
#' @param study The name of the study: that of its folder in `batches/` and its
#'   files in `results/`. `NULL`: the name in the plan, or else that of the CSV
#'   file, or else `"study"`.
#' @param rfile The R file that has the functions, such as
#'   `"studies/intervals.R"`. `NULL`: what the plan says, or else the functions come
#'   from your session. See [studies].
#' @param mode What kind of run: `"full"`, `"estimate"`, `"smoke"` or `"dry"`.
#'   See below.
#' @param seed The master seed, one whole number: every other seed is made from
#'   it. Another one repeats the whole simulation with fresh random numbers. It is
#'   only here, and not in a plan. A study goes on with the seed that it began with:
#'   for another one, give it another name or delete its folder in `batches/`.
#' @param workers How many batches run at the same time, each in an R process of
#'   its own. More is faster, up to the number of cores of the computer. `0`: one
#'   by one in this process, for finding an error.
#' @param budget Core hours, over all runs so far. The run stops when what it
#'   has spent and still expects is more; what is running is finished and saved.
#'   For `"estimate"` only the first round counts. `0`: nothing new starts.
#'   `NULL`: no limit.
#' @param cores_per_worker How many cores the code of one batch may use, such as
#'   4 for a fit with four chains. It is the option `mc.cores` while a batch
#'   runs, which brms, rstan, cmdstanr and [parallel::mclapply()] use if the
#'   study gives them no number itself. Core hours are counted with it. You get
#'   a warning when all workers together need more cores than there are (on a
#'   cluster: than the job has).
#' @param progress What you see while it runs: `"dashboard"`, `"messages"` or
#'   `"nothing"`, which leaves only warnings and errors. `NULL`: the dashboard
#'   when you work in a terminal, and messages elsewhere.
#' @param dry_replacements For `mode = "dry"`: a named list of stand-ins.
#'   `list(slow_fit = function(...) 1)` replaces `slow_fit()` wherever the
#'   studies call it. This can be a function of the study or one of a package,
#'   when it is called without `package::`. A stand-in must return what the real
#'   one does, with the same columns. Give random numbers: with constant ones an
#'   MCSE or an SD can be 0.
#' @param max_batch_crashes How often the worker of a batch may crash before its
#'   setting is set aside. It counts the crashes of one batch, not of all batches
#'   together. Until then the batch runs again.
#' @param stop_if_changed Something that the results depend on and the code does
#'   not show, such as the version of a program outside R. Give the value, which
#'   you look up yourself, and not the program:
#'   `stop_if_changed = list(cmdstan = cmdstanr::cmdstan_version())`. It is saved
#'   with the batches and compared in the next run. When it has changed, or when
#'   you leave it out, the run stops before anything runs. To go on with the saved
#'   batches: `ignore_changed_code = "stop_if_changed"`.
#' @param ignore_changed_code Names of changes that do not matter, so that the
#'   saved batches are kept; see below.
#' @returns The progress table, invisibly: a row per setting (and method) with its
#'   status, how many datasets it was given, how many failed or gave a warning,
#'   how precise it is, the median time of a dataset (`seconds_per_dataset`),
#'   and the core hours it took and still needs (`core_hours_left`). Both are
#'   `NA` when none has run yet. After a dry run the times say nothing, because
#'   of the stand-ins. [read_batch()] has the errors and warnings themselves.
#' @family running
#' @export
#' @examples
#' # everything is saved in the working folder: here a temporary one
#' old <- setwd(tempdir())
#'
#' # how often does a 95% interval contain the true mean?
#' sample_of <- function(n, mean) rnorm(n, mean)
#' interval <- function(data, truth) {
#'   limits <- t.test(data)$conf.int
#'   covered <- limits[1] <= truth && truth <= limits[2]
#'   list(measured = data.frame(covered))
#' }
#' progress <- simulation(
#'   generate = sample_of,
#'   analyse = create_analysis(interval, .from_generate = c(truth = "mean")),
#'   tasks = create_task(n = c(10, 50), mean = 1),
#'   precision_measure = measure_mcse(0.02),
#'   study = "intervals",
#'   workers = 0
#' )
#' progress[c("setting", "status", "asked_for", "precision", "target")]
#' head(read_results("intervals"))
#'
#' # a study in files: its plan is a CSV file, which names the R file
#' setwd(example_study())
#' simulation("plan/t_interval.csv", workers = 0)
#' summarise_results("t_interval")
#'
#' # before a long run: with a stand-in for a slow function, here t.test()
#' simulation(
#'   "plan/t_interval.csv",
#'   mode = "dry",
#'   workers = 0,
#'   dry_replacements = list(
#'     t.test = function(x) list(conf.int = mean(x) + c(-1, 1) * runif(1))
#'   )
#' )
#' setwd(old)
simulation <- function(
  plan = NULL,
  generate = NULL,
  analyse = NULL,
  tasks = NULL,
  precision_measure = NULL,
  methods = NULL,
  summarise = NULL,
  first_datasets = NULL,
  batch = 50,
  max_failed_datasets = 5,
  drop_failed = FALSE,
  study = NULL,
  rfile = NULL,
  mode = "full",
  seed = 0,
  workers = 1,
  budget = NULL,
  cores_per_worker = 1,
  progress = NULL,
  dry_replacements = list(),
  max_batch_crashes = 3,
  stop_if_changed = NULL,
  ignore_changed_code = NULL
) {
  # in the file of a study that is being read
  if (being_read$now) {
    return(invisible())
  }
  env <- parent.frame()
  direct <- list(
    analyse = given_analyse(analyse, name_in_code(substitute(analyse))),
    methods = given_methods(methods, name_in_code(substitute(methods))),
    summarise = given_function(
      summarise,
      name_in_code(substitute(summarise)),
      "summarise"
    )
  )
  if (is.null(plan)) {
    direct$generate <- task_function(
      generate,
      name_in_code(substitute(generate)),
      "generate"
    )
    direct$precision_measure <- given_measure(precision_measure)
    plan <- plan_build(
      tasks,
      direct$generate,
      NULL,
      precision_measure,
      first_datasets,
      batch,
      max_failed_datasets,
      drop_failed
    )
  } else {
    check_only_in_plan(c(
      generate = !is.null(generate),
      tasks = !is.null(tasks),
      precision_measure = !is.null(precision_measure),
      first_datasets = !is.null(first_datasets),
      batch = !missing(batch),
      max_failed_datasets = !missing(max_failed_datasets),
      drop_failed = !missing(drop_failed)
    ))
  }
  table <- schedule(list(
    studies = project_given_all(plan, direct, env, study, rfile),
    mode = mode,
    dry_replacements = dry_replacements,
    seed = seed,
    workers = workers,
    workers_given = !missing(workers),
    budget = budget,
    cores_per_worker = cores_per_worker,
    ignore_changed_code = ignore_changed_code,
    stop_if_changed = stop_if_changed,
    max_batch_crashes = max_batch_crashes,
    progress = progress
  ))
  invisible(table)
}

## What simulation() gets itself: list(name, fn). Only a name: `fn` is NULL, and
## it is looked up. `nameless`: TRUE when it has none, so that it cannot be
## looked up. Then it is called after its argument
given_function <- function(given, code, argument) {
  if (is.null(given)) {
    return(NULL)
  }
  if (is.function(given) && is.null(code)) {
    return(list(fn = given, nameless = TRUE))
  }
  task_function(given, code, argument)
}

## The same for `analyse`, which create_analysis() can have made: list(name, fn,
## values, from_generate)
given_analyse <- function(given, code) {
  if (!inherits(given, "simulation_analysis")) {
    given <- given_function(given, code, "analyse")
  } else if (is.null(given$name)) {
    given$nameless <- TRUE
  }
  if (isTRUE(given$nameless)) {
    given$name <- "analyse"
  }
  given
}

## A list of methods, or the name of one
given_methods <- function(given, code) {
  if (is.null(given)) {
    return(NULL)
  }
  if (is.character(given) && length(given) == 1) {
    return(list(name = given))
  }
  check_methods(given)
  if (is.null(code)) {
    return(list(fn = given, nameless = TRUE))
  }
  list(name = code, fn = given)
}

given_measure <- function(given) {
  if (is.null(given)) {
    return(NULL)
  }
  measure_check(given)
  list(
    name = given$name %||% measure_unnamed,
    fn = given,
    nameless = is.null(given$name)
  )
}

## With a plan, its options are only there. `inside`: which are given to
## simulation() itself, by name
check_only_in_plan <- function(inside) {
  if (any(inside)) {
    cli::cli_abort(
      c(
        "With {.arg plan}, {.fn simulation} cannot have {.arg {names(inside)[inside]}} too.",
        i = "The plan says what runs, and until when."
      ),
      call = called_function()
    )
  }
}

## Can `fn` be called with this many values, and with the arguments `also` by
## name?
takes_arguments <- function(fn, how_many, also = NULL) {
  if (!is.function(fn)) {
    return(FALSE)
  }
  takes <- formals(args(fn))
  has_default <- !vapply(takes, identical, NA, quote(expr = ))
  rest <- setdiff(names(takes)[-seq_len(how_many)], c(also, "..."))
  (length(takes) >= how_many || "..." %in% names(takes)) &&
    all(has_default[rest])
}

check_numbers <- function(x, name, whole = FALSE, least = 1) {
  ok <- is.numeric(x) && length(x) > 0 && all(is.finite(x)) && all(x > 0)
  if (ok && whole) {
    ok <- all(x %% 1 == 0) && all(x >= least)
  }
  if (!ok) {
    # nolint next: object_usage_linter. In the message.
    what <- if (whole) paste("whole numbers,", least, "or more") else "above 0"
    cli::cli_abort("{.arg {name}} must be {what}.", call = called_function())
  }
}

## `sample_of` for sample_of and package::sample_of, NULL for code without a
## name
name_in_code <- function(code) {
  if (is.call(code) && as.character(code[[1]])[1] %in% c("::", ":::")) {
    code <- code[[3]]
  }
  if (is.name(code)) as.character(code)
}

## A task is named after its arguments, and compared by them in later sessions.
## A formula, a fitted model or a function is different in every session
check_plain_columns <- function(columns) {
  for (name in names(columns)) {
    column <- columns[[name]]
    one_kind <- is.factor(column) ||
      is.character(column) ||
      is.numeric(column) ||
      is.logical(column)
    if (!one_kind || !is.null(dim(column))) {
      cli::cli_abort(
        c(
          "{.code {name}} is {.obj_type_friendly {column}}, but an argument can only be text, numbers, {.val {TRUE}} and {.val {FALSE}}.",
          i = "Make it inside {.arg generate}, and give its name here as text."
        ),
        call = called_function()
      )
    }
  }
}
