#' Run simulation studies until they are precise enough
#'
#' Runs the settings of one or more studies on several workers. A setting is a row of
#' the plan, and a batch some of its datasets. With `methods`, a batch is for
#' one method, and the methods of a setting are measured together: it is done when
#' all of them are. When the last batch of a setting is back, its precision is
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
#' Batches are saved in `batches/` in the project folder, in one file per setting
#' and method. That is at once, or within a minute or so when they are short and
#' many. So a run that stopped goes on where it was when you call
#' `run_simulations()` again. Two runs cannot work on the same study at the same
#' time: the second one stops with an error. `progress/` shows how far each setting
#' is, and a study whose settings are all done gets its final table in
#' `results/per_dataset/` and its results tables in `results/tables/`, and the
#' versions of R and the packages in `results/versions/` (see [save_results()]).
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
#' `"dry"` and `"smoke"` work in a temporary folder, so nothing in your project
#' changes. The numbers mean nothing. They check that no dataset fails, that the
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
#' What the workers print is kept in `logs/` in the project folder, next to
#' `batches/`. Each run has a folder there with its date and time. After a crash
#' it is the first place to look. Nothing is deleted from it, so you can do that
#' yourself.
#'
#' There is no time limit. A fit that never ends keeps its worker busy until you
#' stop the run, so give such an analysis a limit of its own.
#'
#' @param ... The studies: their files `studies/<study>.R`, or names as in
#'   [rerun_datasets()]. How to write one is in [studies].
#' @param mode What kind of run: `"full"`, `"estimate"`, `"smoke"` or `"dry"`.
#'   See below.
#' @param dry_replacements For `mode = "dry"`: a named list of stand-ins.
#'   `list(slow_fit = function(...) 1)` replaces `slow_fit()` wherever the
#'   studies call it. This can be a function of the study or one of a package,
#'   when it is called without `package::`. A stand-in must return what the real
#'   one does, with the same columns. Give random numbers: with constant ones an
#'   MCSE or an SD can be 0.
#' @param seed The master seed, one whole number: every other seed is made from
#'   it. Another one repeats the whole simulation with fresh random numbers.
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
#' @param ignore_changed_code Names of changes that do not matter, so that the
#'   saved batches are kept; see below.
#' @param stop_if_changed Something that the results depend on and the code does
#'   not show, such as the version of a program outside R. Give the value, which
#'   you look up yourself, and not the program:
#'   `stop_if_changed = list(cmdstan = cmdstanr::cmdstan_version())`. It is saved
#'   with the batches and compared in the next run. When it has changed, or when
#'   you leave it out, the run stops before anything runs. To go on with the saved
#'   batches: `ignore_changed_code = "stop_if_changed"`.
#' @param max_failed_datasets A setting with more failed datasets than this is set aside.
#'   With `methods` that is the whole setting when one of them has more, because the
#'   setting is the comparison. The message and the progress table name that method.
#'   Others take the place of a failed dataset. What ran early and is not needed
#'   does not count here.
#' @param max_batch_crashes How often the worker of a batch may crash before its
#'   setting is set aside. It counts the crashes of one batch, not of all batches
#'   together. Until then the batch runs again.
#' @param progress What you see while it runs: `"dashboard"`, `"messages"` or
#'   `"nothing"`, which leaves only warnings and errors. `NULL`: the dashboard
#'   when you work in a terminal, and messages elsewhere.
#' @returns The progress table, invisibly: a row per setting (and method) with its
#'   status, how many datasets it was given, how many failed or gave a warning,
#'   how precise it is, the median time of a dataset (`seconds_per_dataset`),
#'   and the core hours it took and still needs (`core_hours_left`). Both are
#'   `NA` when none has run yet. After a dry run the times say nothing, because
#'   of the stand-ins. [read_batch()] has the errors and warnings themselves.
#' @family running
#' @export
#' @examples
#' study <- example_study()
#' progress <- run_simulations(study, workers = 0)
#' progress[c("setting", "status", "asked_for", "precision", "target")]
#' summarise_results(study)
#'
#' # before a long run: with a stand-in for a slow function, here t.test()
#' run_simulations(study, mode = "dry", workers = 0, dry_replacements = list(
#'   t.test = function(x) list(conf.int = mean(x) + c(-1, 1) * runif(1))
#' ))
run_simulations <- function(
  ...,
  mode = "full",
  dry_replacements = list(),
  seed = 0,
  workers = 1,
  budget = NULL,
  cores_per_worker = 1,
  ignore_changed_code = NULL,
  stop_if_changed = NULL,
  max_failed_datasets = 5,
  max_batch_crashes = 3,
  progress = NULL
) {
  table <- schedule(list(
    studies = list(...),
    mode = mode,
    dry_replacements = dry_replacements,
    seed = seed,
    workers = workers,
    workers_given = !missing(workers),
    budget = budget,
    cores_per_worker = cores_per_worker,
    ignore_changed_code = ignore_changed_code,
    stop_if_changed = stop_if_changed,
    max_failed_datasets = max_failed_datasets,
    max_batch_crashes = max_batch_crashes,
    progress = progress
  ))
  invisible(table)
}
