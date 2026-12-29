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
#' their own: name them in `methods`. Kinds of data that need other
#' arguments are easier to read as two studies, each with its own plan.
#'
#' The beginning of a column's name says who uses it:
#'
#' | Column | Meaning |
#' | --- | --- |
#' | `generate`, `analyse` | The study's functions that make one dataset and analyse it |
#' | `arg_...` | An argument of those functions: `arg_n` is passed as `n` |
#' | `target_type` | When is it enough? `count`: after `target` datasets. `mcse`: when the Monte Carlo standard error of every mean is at most `target`. Or a function of the study that measures something else |
#' | `target` | The number of datasets, or how precise is enough |
#' | `first` | Datasets before the first measurement. Blank for `count` |
#' | `batch` | Datasets per batch: what one worker does at a time |
#' | `label_...` | For the results tables only: `label_criterion` is the column `criterion` there. The functions do not get it |
#'
#' Two more are only needed sometimes:
#'
#' | Column | Meaning |
#' | --- | --- |
#' | `methods` | Methods to compare on the same datasets, each on its own worker: the name of a list in the study |
#' | `measured_together` | Rows with the same text here are measured as one group, such as for a slope over several sample sizes |
#'
#' A blank argument is not passed, so the function's default counts. Every
#' value has a column of its own: two slopes are `arg_x1` and `arg_x2`. `TRUE`
#' and `FALSE` in capitals are passed as such; all other text stays text.
#'
#' Only the functions and their arguments decide what a dataset is. All other
#' columns can change without making saved results invalid.
#'
#' @section The study:
#' **The function in `generate`** makes one dataset, in any form.
#'
#' **The function in `analyse`** gets it as `data`, and returns a list:
#'
#' * `measured`: a data frame with what must become precise enough. Columns with
#'   text say what a number belongs to, such as the name of a slope.
#' * `other`: a data frame with as many rows, with what is only saved, such as
#'   diagnostics. May be left out. It is not used to decide when it is enough.
#'
#' Their columns need other names than the arguments and labels of the plan,
#' `method` (with `methods`), `task`, `dataset`, `master_seed` and
#' `measured_together`: the results get those from the plan and from
#' SimScheduler. A name that is taken is an error, unless it is of an argument
#' or label that is blank in that row.
#'
#' Each of them gets the `arg_...` columns it has an argument for, and
#' `dataset`, the number of the dataset, if it has an argument with that name.
#'
#' **The function in `target_type`**, when it is one of the study's own, is
#' called with `(results, target)`; see below.
#'
#' There `results` has the columns of `measured`, with `task`, `method`,
#' `dataset` and the arguments, and nothing else. Using another column, such as
#' one of `other`, is an error: put it in `measured` if the precision needs it.
#'
#' **`summarise_study(results)`** makes the results tables: a data frame, or a
#' list of them with names. [run_plans()] saves them when the study is done, and
#' [summarise_plan()] gives them.
#'
#' Its `results` has the rows of all datasets, with `measured`, `other`,
#' `dataset`, `task`, the arguments and the labels.
#'
#' @section Several methods:
#' With `compared` in the column `methods`, the study has a list with a function
#' per method, and `analyse` gets one of them as `method`:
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
#'   either.
#' * **A method can be added or changed** later, and only that one has to run:
#'   the code of the others is still the same. When `generate` or `analyse`
#'   changes, everything has to.
#'
#' The results have a column `method`, with its name in the list.
#'
#' @section When is it enough?:
#' When the batches of a group are back, the function in `target_type` says how
#' precise the results are, and how many datasets they need. It returns a data
#' frame with a row per quantity, such as each method:
#'
#' | Column | Meaning |
#' | --- | --- |
#' | `precision` | How precise it is now: smaller is more precise, such as a Monte Carlo standard error (MCSE) |
#' | `target` | What that should be at most. Often the plan's `target`, or a share of something |
#' | `needed` | How many datasets would reach it, in all, for each row of the plan |
#'
#' The group is done when every precision is at most its target. If not, every
#' task of the group gets the largest number that is needed, in whole batches
#' and at least one batch more. Then it is measured again. For an MCSE,
#' [datasets_needed()] calculates `needed`:
#'
#' ```
#' mcse_of_median <- function(results, target) {
#'   mcse <- 1.25 * sd(results$value) / sqrt(nrow(results))
#'   data.frame(
#'     precision = mcse,
#'     target = target,
#'     needed = datasets_needed(mcse, target, datasets_now = nrow(results))
#'   )
#' }
#' ```
#'
#' With `mcse`, a mean's MCSE is `sd(x) / sqrt(length(x))`, and that of a column
#' of `TRUE` and `FALSE`, or 1 and 0, is [mcse_proportion()]. It is measured for
#' every numeric column of `measured`, apart for every combination of its other
#' columns. With `count`, nothing is measured: `target` is the number that is
#' needed. A function `mcse(results, target)` in the study is used instead of
#' the usual one, so give a helper another name.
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
#' Random numbers drawn inside [parallel::mclapply()] on several cores do not
#' follow from the seed either. The analysis starts at a seed of its own, made
#' from the dataset's and the method's name. The functions can also use
#' `master_seed`.
#'
#' @references Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using
#'   simulation studies to evaluate statistical methods. *Statistics in
#'   Medicine, 38*(11), 2074-2102. \doi{10.1002/sim.8086}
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
#' A plan holds only text, numbers, `TRUE` and `FALSE`. A formula, a model or a
#' function is an error: make it in the study's R file, and give its name. Text
#' that a CSV file cannot keep, such as "01", is an error too: use "a01".
#'
#' @param generate,analyse The study's functions that make one dataset and
#'   analyse it.
#' @param ... The columns `arg_...` and `label_...`, each with one or more
#'   values, such as `arg_n = c(50, 200)` for two rows.
#' @param methods,target_type,target,first,batch,measured_together
#'   How much to run, the same for all these rows; see [plans].
#' @returns `create_plan()`: a data frame. `write_plan()`: the name of the file,
#'   invisibly.
#' @family running
#' @export
#' @examples
#' plan <- create_plan(
#'   generate = "sample_of",
#'   analyse = "t_interval",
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
  generate,
  analyse,
  ...,
  methods = NA,
  target_type = "count",
  target,
  first = NA,
  batch = if (target_type == "count") target else first,
  measured_together = NA
) {
  columns <- list(generate = generate, analyse = analyse, ...)
  if (is.null(names(columns)) || !all(nzchar(names(columns)))) {
    cli::cli_abort(
      "Everything in {.arg ...} needs a name that begins with arg_ or label_."
    )
  }
  check_plain_columns(columns)
  # the first column changes slowest
  rows <- rev(expand.grid(
    rev(columns),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  ))
  rows <- data.frame(
    rows,
    methods,
    target_type,
    target,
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
  check_plain_columns(plan)
  factors <- vapply(plan, is.factor, NA)
  plan[factors] <- lapply(plan[factors], as.character)
  given <- plan
  # quotes only around text that needs them, so the file stays easy to read
  plan[] <- lapply(plan, function(column) {
    if (is.numeric(column)) {
      missing <- is.na(column)
      # 100000, not 1e+05
      column <- vapply(column, format, "", digits = 15, scientific = FALSE)
      column[missing] <- NA
    }
    special <- grepl("[,\"\n]", column)
    column[special] <- paste0(
      '"',
      gsub('"', '""', column[special], fixed = TRUE),
      '"'
    )
    column
  })
  write_whole(file, function(partial) {
    utils::write.csv(plan, partial, na = "", row.names = FALSE, quote = FALSE)
    saved <- read_columns(partial)
    check_plan(saved, file)
    check_text_kept(given, saved)
  })
  invisible(file)
}

## The plan is a CSV file. A formula, a fitted model or a date would be saved as
## text, and the study would get that text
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
          "{.code {name}} is {.obj_type_friendly {column}}, but a plan holds only text, numbers, {.val {TRUE}} and {.val {FALSE}}.",
          i = "Make it in the study's R file, and give its name here as text."
        ),
        call = called_function()
      )
    }
  }
}

## A CSV file does not say what is text: "01" is read as the number 1, and " a"
## as "a". A blank is an argument that is not passed
check_text_kept <- function(given, saved) {
  for (name in grep("^arg_", names(given), value = TRUE)) {
    text <- given[[name]]
    if (!is.character(text)) {
      next
    }
    text[!nzchar(text)] <- NA
    if (!all(is.na(text)) && !identical(text, saved[[name]])) {
      cli::cli_abort(
        c(
          "The text in {.code {name}} changes when it is saved as a CSV file: to a number, or without the spaces around it.",
          i = "Use text that stays the same, such as {.val a01} for {.val 01}."
        ),
        call = called_function()
      )
    }
  }
}

## The function, its arguments, how much to run, the labels. Without the columns
## that are blank in every row and not always needed
in_order <- function(plan) {
  names <- names(plan)
  labels <- startsWith(names, "label_")
  first <- names %in% what_runs
  target <- how_much[how_much %in% names]
  sometimes <- c("methods", "first", "measured_together")
  blank <- Filter(
    function(name) all(is.na(plan[[name]])),
    intersect(sometimes, names)
  )
  middle <- names[!labels & !first & !names %in% how_much]
  plan[setdiff(c(names[first], middle, target, names[labels]), blank)]
}
