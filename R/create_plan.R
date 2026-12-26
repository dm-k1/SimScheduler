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
