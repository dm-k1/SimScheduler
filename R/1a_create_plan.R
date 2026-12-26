#' Plans and studies
#'
#' A study is two files with the same name in one project folder: a plan
#' (`plan/<study>.csv`) that says what to run and until when, and an R file
#' (`studies/<study>.R`) with its functions. [example_study()] makes a small
#' one to look at and change.
#'
#' @section The plan:
#' Make it with [create_plan()], or write the CSV yourself. A row is one kind of
#' dataset. Methods that are compared on the same datasets do not get rows of
#' their own: name them in `methods`, or let the function run them all. Kinds of data that need other
#' arguments are easier to read as two studies, each with its own plan.
#'
#' The beginning of a column's name says who uses it:
#'
#' | Column | Meaning |
#' | --- | --- |
#' | `function_name` | The study's function that does one dataset from start to finish |
#' | `arg_...` | An argument of that function: `arg_n` is passed as `n` |
#' | `target_type` | When is it enough? `count`: after `target` datasets. `mcse`: when the Monte Carlo standard error of every mean is at most `target`. Or a function of the study that measures something else |
#' | `target` | The number of datasets, or how precise is enough |
#' | `first` | Datasets before the first measurement. Blank for `count` |
#' | `batch` | Datasets per batch: what one worker does at a time |
#' | `label_...` | For the results tables only: `label_criterion` is the column `criterion` there. The function does not get it |
#'
#' Two more are only needed sometimes:
#'
#' | Column | Meaning |
#' | --- | --- |
#' | `methods` | Methods to compare on the same datasets, each on its own worker: the name of a list in the study. See below |
#' | `measured_together` | Rows with the same text here are measured as one group, such as for a slope over several sample sizes |
#' | `sample_size_rule` | Another function that says how many datasets would reach the target. Blank: `square_root` |
#'
#' A blank argument is not passed, so the function's default counts. Every
#' value has a column of its own: two slopes are `arg_x1` and `arg_x2`.
#'
#' Only the function and its arguments decide what a dataset is. All other
#' columns can change without making saved results invalid.
#'
#' @section Data and analysis apart:
#' Instead of `function_name`, a plan can have two columns, each with the name of a function
#' of the study: `generate` makes the data. `analyse` gets what that returned as `data`, and
#' returns the list with `measured` and `other`. Each gets the `arg_...` columns it has an
#' argument for.
#'
#' With `methods`, the study's list then has a function per method, and `analyse` gets one of
#' them as `method`:
#'
#' ```
#' compared <- list(mean = function(x) mean(x), median = function(x) median(x))
#' ```
#'
#' A batch is a few datasets for one method, and this is what a worker does with it:
#'
#' ```
#' for each dataset:
#'   set the dataset's seed
#'   data   <- generate(n)
#'   result <- analyse(data, method)
#' ```
#'
#' `generate` never sees the method, so every method gets the same data. They are made again
#' for each, not sent around. The precision is measured over all batches of a method that are
#' back. If one method needs more, all methods get more.
#'
#' When you add or change a method, only that one has to run: the code of the others is still
#' the same. When `generate` or `analyse` changes, everything has to.
#'
#' @section Methods next to each other:
#' With `compared` in the column `methods`, the study's file has
#' `compared <- c("mean", "median")`, and the function an argument `method`. Every worker
#' then does one method, so slow ones run at the same time.
#'
#' * **The same data.** All methods of a dataset start with the same seed. Make the data
#'   first, before anything that depends on `method`, and they are the same for each.
#' * **The same number of datasets** for every method: the least precise one decides. When
#'   a method is back and not precise enough, more datasets start for all of them, without
#'   waiting for the others.
#' * **A dataset that fails with one method** does not count for the others either.
#' * **A method can be added** later: only that one runs. The results have a column
#'   `method`, so the function does not give one.
#'
#' @section The study:
#' **The function in `function_name`** makes one dataset and analyses it. It gets
#' the arguments of its row, and also `dataset`, the number of the dataset, if it has
#' an argument with that name. It returns a list:
#'
#' * `measured`: a data frame with what must become precise enough. Columns with
#'   text, such as `method`, say what a number belongs to.
#' * `other`: a data frame with as many rows, with what is only saved, such as
#'   diagnostics. May be left out.
#' * `data`: the dataset, or anything else to look at with [run_one()]. It is not
#'   saved. May be left out.
#'
#' **The function in `target_type`**, when it is one of the study's own, is called with
#' `(results)`. It returns a number per quantity, smaller when more precise, such as a
#' Monte Carlo standard error. For a target that depends on the results: a data
#' frame with columns `precision` and `target`.
#'
#' **`summarise_study(results)`** makes the results tables, for [summarise_plan()].
#'
#' `results` has the rows of all datasets so far, with `dataset`, `task`, the
#' arguments and the labels.
#'
#' @section When is it enough?:
#' When the batches of a group are back, two questions are asked:
#'
#' 1. How precise are the results now (`target_type`)? The group is done when
#'    every quantity is at most its target.
#' 2. If not, how many datasets would reach the target (`sample_size_rule`)? The
#'    function is called with `(precision, target, datasets)` for the quantity
#'    furthest from its target, and its answer is rounded up to whole batches.
#'
#' The usual rule is `square_root`: `datasets * (precision / target)^2`. An
#' MCSE is the SD divided by the square root of the number of datasets, so half
#' the MCSE takes four times the datasets. The SD is only an estimate, so the
#' group is measured again when the new batches are back.
#'
#' With `mcse`, a mean's MCSE is `sd(x) / sqrt(length(x))`, and that of a column of
#' `TRUE` and `FALSE` is [mcse_proportion()]. It is measured for every numeric column
#' of `measured`, apart for every combination of its other columns.
#'
#' Stopping on the precision you measured has a small price: results that look
#' precise by chance stop earlier. Take `first` large enough for a fair
#' estimate of the SD.
#'
#' @section Seeds:
#' Every dataset has one seed, made from the master seed of [run_plans()], the
#' study, the task and the dataset's number. R's generator starts there, so
#' everything random in the dataset follows from it, whatever the size of the
#' batches. So the same dataset always gives the same numbers, and can be made
#' again on its own with [run_one()]. A program outside R, such as Stan, needs a
#' seed of its own: draw it in the function, as in `seed <- sample.int(1e9, 1)`.
#' The functions can also use `master_seed`.
#' @name plans
#' @family running
NULL

#' Make a plan in R
#'
#' `create_plan()` makes a row for every combination of the values you give it.
#' For a study with several kinds of rows, make a plan of each and put them
#' together with [dplyr::bind_rows()]. `write_plan()` checks a plan and saves it
#' as the CSV file that [run_plans()] reads. Any data frame with the right
#' columns will do.
#'
#' @param function_name The study's function that does one dataset.
#' @param generate,analyse Instead of `function_name`: the function that makes the
#'   data, and the one that analyses them.
#' @param ... The columns `arg_...` and `label_...`, each with one or more
#'   values, such as `arg_n = c(50, 200)` for two rows.
#' @param methods,target_type,target,first,batch,sample_size_rule,measured_together
#'   How much to run, the same for all these rows; see [plans].
#' @returns `create_plan()`: a data frame. `write_plan()`: the name of the file,
#'   invisibly.
#' @family running
#' @export
#' @examples
#' plan <- create_plan(
#'   function_name = "t_interval",
#'   arg_shape = c("normal", "skewed"),
#'   arg_n = c(10, 50),
#'   target_type = "mcse",
#'   target = 0.015,
#'   first = 100,
#'   batch = 50
#' )
#' plan
#'
#' write_plan(plan, file.path(tempdir(), "t_interval.csv"))
create_plan <- function(
  function_name = NULL,
  ...,
  generate = NULL,
  analyse = NULL,
  methods = NA,
  target_type = "count",
  target,
  first = NA,
  batch = if (target_type == "count") target else first,
  sample_size_rule = NA,
  measured_together = NA
) {
  columns <- list(
    function_name = function_name,
    generate = generate,
    analyse = analyse,
    ...
  )
  columns <- Filter(Negate(is.null), columns)
  if (is.null(names(columns)) || !all(nzchar(names(columns)))) {
    stop("Everything in `...` needs a name that begins with arg_ or label_", call. = FALSE)
  }
  # the first column changes slowest
  rows <- rev(expand.grid(rev(columns), KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE))
  rows <- data.frame(
    rows,
    methods,
    target_type,
    target,
    sample_size_rule,
    first,
    batch,
    measured_together,
    check.names = FALSE
  )
  in_order(rows)
}

#' @rdname create_plan
#' @param plan A data frame.
#' @param file The CSV file: `plan/<study>.csv` in the project folder.
#' @export
write_plan <- function(plan, file) {
  plan <- in_order(as.data.frame(plan))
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

## The function, its arguments, how much to run, the labels. Without the columns that
## are blank in every row and not always needed
in_order <- function(plan) {
  names <- names(plan)
  labels <- startsWith(names, "label_")
  first <- names %in% what_runs
  target <- how_much[how_much %in% names]
  sometimes <- c("methods", "first", "sample_size_rule", "measured_together")
  blank <- Filter(function(name) all(is.na(plan[[name]])), intersect(sometimes, names))
  middle <- names[!labels & !first & !names %in% how_much]
  plan[setdiff(c(names[first], middle, target, names[labels]), blank)]
}
