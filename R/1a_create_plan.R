#' Plans and studies
#'
#' A study is two files with the same name in one project folder: a plan
#' (`plan/<study>.csv`) that says what to run and until when, and an R file
#' (`studies/<study>.R`) with its functions. [example_study()] makes a small
#' one to look at and change.
#'
#' @section The plan:
#' Make it with [create_plan()], or write the CSV yourself. A row is one
#' condition: a new row for every kind of dataset. Methods that are compared on
#' the same datasets do not need rows of their own: `analyse()` runs them all.
#'
#' Every plan has these columns in this order, blank where
#' not used. The columns of the condition, such as the sample size, go between
#' `generate` and `precision_measure`, and are free.
#'
#' | Column | Meaning |
#' | --- | --- |
#' | `generate` | The study's function that makes one dataset |
#' | `precision_measure` | The study's function that measures how precise the results are now, such as `mcse`. `none`: exactly `first` datasets, nothing is measured |
#' | `precision_target` | How precise is enough: the measure must be at most this |
#' | `sample_size_rule` | The function that says how many datasets would reach the target, such as `square_root`. Blank where nothing is measured |
#' | `first` | Datasets before the first measurement |
#' | `batch` | Datasets per batch: what one worker does at a time |
#' | `measured_together` | Tasks with the same text here are measured as one group |
#'
#' The columns before `precision_measure` are the condition. The others only say
#' how much to run, so a change there leaves saved results valid.
#'
#' @section The study:
#' Its functions, in the order they are used:
#'
#' * the one named in `generate`, called with `(condition, dataset)`: makes one
#'   dataset. `condition` is a list with those columns of the row, without
#'   the blank ones, and `dataset` the number of the dataset.
#' * `analyse(condition, data, dataset)`: a data frame with the results.
#' * the one named in `precision_measure`, called with `(results)`: a number per
#'   quantity, smaller when more precise, such as a Monte Carlo standard error.
#'   For a target that depends on the results: a data frame with columns
#'   `precision` and `target`.
#' * `summarise_study(results)`: the results tables, for [summarise_plan()].
#'
#' `results` has the rows of all datasets so far, with `dataset`, `task` and
#' the columns of the plan.
#'
#' The names follow the package SimDesign, where a study also is a table of
#' conditions and the steps generate, analyse and summarise. Two things differ:
#' `generate` is a column of the plan, so one study can make its data in
#' several ways, and `summarise_study()` gets the results of the whole study,
#' not of one condition.
#'
#' @section When is it enough?:
#' When the batches of a group are back, two functions named in the plan are
#' asked in turn:
#'
#' 1. `precision_measure`: how precise are the results now? The group is done
#'    when every quantity is at most its target.
#' 2. `sample_size_rule`: if not, how many datasets would reach the target? It
#'    is called with `(precision, target, datasets)` for the quantity furthest
#'    from its target, and its answer is rounded up to whole batches.
#'
#' The package has one rule, `square_root`: `datasets * (precision / target)^2`.
#' An MCSE is the SD divided by the square root of the number of datasets, so
#' half the MCSE takes four times the datasets. The SD is only an estimate, so
#' the group is measured again when the new batches are back. For another rule,
#' write a function in the study's file and name it in the plan.
#'
#' Stopping on the precision you measured has a small price: results that look
#' precise by chance stop earlier. Take `first` large enough for a fair
#' estimate of the SD.
#'
#' @section Seeds:
#' Every dataset has one seed, made from the master seed of [run_plans()], the
#' study, the task and the dataset's number. R's generator starts there before
#' `generate`, so everything random in the dataset follows from it, in
#' `analyse()` too. So the batch size, the order and the number
#' of workers do not change the results, and any dataset can be made again with
#' [run_one()]. A program outside R, such as Stan, needs a seed of its own: draw it
#' in `analyse()`, as in `seed <- sample.int(1e9, 1)`. The functions can also use
#' `master_seed`.
#'
#' @name plans
#' @family running
NULL

#' Make a plan in R
#'
#' `create_plan()` makes a row for every combination of the values you give it.
#' For a study with several kinds of conditions, make a plan of each and put them
#' together with [dplyr::bind_rows()]. `write_plan()` checks a plan and saves it
#' as the CSV file that [run_plans()] reads. Any data frame with the right
#' columns will do; missing columns are added blank.
#'
#' @param generate The study's function that makes one dataset, or several.
#' @param ... The columns of the condition, each with one or more values, such
#'   as `n = c(50, 200)`.
#' @param precision_measure,precision_target,sample_size_rule,first,batch,measured_together
#'   How much to run, the same for all these rows; see [plans].
#' @returns `create_plan()`: a data frame. `write_plan()`: the name of the file,
#'   invisibly.
#' @family running
#' @export
#' @examples
#' plan <- create_plan(
#'   generate = "sample_of",
#'   shape = c("normal", "skewed"),
#'   n = c(10, 50),
#'   precision_measure = "mcse",
#'   precision_target = 0.015,
#'   first = 100,
#'   batch = 50
#' )
#' plan
#'
#' write_plan(plan, file.path(tempdir(), "t_interval.csv"))
create_plan <- function(
  generate,
  ...,
  precision_measure = "none",
  precision_target = NA,
  sample_size_rule = if (precision_measure == "none") NA else "square_root",
  first,
  batch = first,
  measured_together = NA
) {
  # the first column changes slowest
  conditions <- rev(expand.grid(
    rev(list(generate = generate, ...)),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  ))
  data.frame(
    conditions,
    precision_measure,
    precision_target,
    sample_size_rule,
    first,
    batch,
    measured_together,
    check.names = FALSE
  )
}

#' @rdname create_plan
#' @param plan A data frame.
#' @param file The CSV file: `plan/<study>.csv` in the project folder.
#' @export
write_plan <- function(plan, file) {
  plan <- as.data.frame(plan)
  plan[setdiff(how_much, names(plan))] <- NA
  first <- intersect("generate", names(plan)) # check_plan() says so when it is not there
  plan <- plan[c(first, setdiff(names(plan), c(first, how_much)), how_much)]
  # quotes only around text that needs them, so the file stays easy to read
  plan[] <- lapply(plan, function(column) {
    if (is.numeric(column)) {
      missing <- is.na(column)
      column <- vapply(column, format, "", digits = 15, scientific = FALSE) # 100000, not 1e+05
      column[missing] <- NA
    }
    special <- grepl("[,\"\n]", column)
    column[special] <- paste0('"', gsub('"', '""', column[special], fixed = TRUE), '"')
    column
  })
  write_whole(file, function(partial) {
    utils::write.csv(plan, partial, na = "", row.names = FALSE, quote = FALSE)
    check_plan(read_columns(partial), file)
  })
  invisible(file)
}
