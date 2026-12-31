## =====================================================================
##  A plan of the user: a table with the design, and a column for each setting.
##  In R, or as a CSV file, that must give the same tasks
## =====================================================================

## The columns that are not of the design. simulation() has arguments with these
## names
plan_numbers <- c(
  "target",
  "first_datasets",
  "datasets_needed",
  "batch"
)

## The arguments of simulation() that a plan has: the design, and the numbers
## and settings that are there
plan_parts <- function(plan) {
  numbers <- intersect(plan_numbers, names(plan))
  design <- plan[setdiff(names(plan), c(numbers, plan_settings))]
  c(list(design = design), as.list(plan[numbers]), settings_from(plan))
}

## `plan`: the argument of simulation(), a CSV file or a data frame
plan_given <- function(plan) {
  if (is.character(plan) && length(plan) == 1 && !is.na(plan)) {
    plan <- read_plan(check_plan_there(plan))
  }
  if (!is.data.frame(plan)) {
    cli::cli_abort(
      "{.arg plan} must be a CSV file, or what {.fn create_plan} gives.",
      call = called_function()
    )
  }
  plan_parts(plain_design(plan))
}

## Without a path: plan/<study>.csv, next to studies/. With one: that file, seen
## from the working folder as any path in R. NULL: no study is being read
plan_of_study <- function() being_loaded$plan

check_plan_there <- function(file) {
  if (!file.exists(file)) {
    cli::cli_abort(
      c(
        "The plan {.file {file}} is not there.",
        i = "Make it with {.fn write_plan}, or give {.fn simulation} its path in {.arg plan}, or a {.arg design}."
      ),
      call = called_function()
    )
  }
  file
}


## ---- The CSV file -----------------------------------------------------------

## Numbers as short as they can be: 0.1, and 100000 instead of 1e+05. The same
## line ends on every system, so Git sees no change that is none
write_plan_file <- function(plan, file) {
  columns <- lapply(plan, function(column) {
    text <- if (is.numeric(column)) {
      vapply(column, number_as_text, "")
    } else {
      enc2utf8(as.character(column))
    }
    ifelse(is.na(text), "", quoted(text))
  })
  header <- paste(quoted(enc2utf8(names(plan))), collapse = ",")
  rows <- do.call(paste, c(unname(columns), sep = ","))
  connection <- file(file, "wb")
  on.exit(close(connection))
  writeLines(c(header, rows), connection, useBytes = TRUE)
}

## Quotes only where a CSV needs them, so the file stays easy to read
quoted <- function(text) {
  special <- grepl("[,\"\r\n]", text)
  text[special] <- paste0(
    "\"",
    gsub("\"", "\"\"", text[special], fixed = TRUE),
    "\""
  )
  text
}

## The fewest digits that give the same number again
number_as_text <- function(x) {
  if (is.na(x)) {
    return(NA_character_)
  }
  for (digits in 15:17) {
    text <- format(x, digits = digits, scientific = 15)
    if (identical(as.numeric(text), x)) break
  }
  text
}

## A column is TRUE and FALSE, or numbers, when all its values are. Everything
## else is text, also T, true and Inf
read_plan <- function(file) {
  lines <- readLines(file, encoding = "UTF-8", warn = FALSE)
  # a mark that Excel puts at the start
  lines[1] <- sub("^\ufeff", "", lines[1])
  plan <- tryCatch(
    utils::read.csv(
      text = lines,
      colClasses = "character",
      na.strings = c("", "NA"),
      strip.white = TRUE,
      check.names = FALSE,
      encoding = "UTF-8"
    ),
    error = function(e) {
      cli::cli_abort(
        "The plan {.file {file}} cannot be read as a CSV file.",
        parent = e,
        call = called_function()
      )
    }
  )
  # "3" is there a batch of three, and not a number
  values <- !names(plan) %in% c("smoke", "smoke_methods")
  plan[values] <- lapply(plan[values], as_values)
  plan
}

as_values <- function(text) {
  there <- text[!is.na(text)]
  number <- "^[-+]?([0-9]+[.]?[0-9]*|[.][0-9]+)([eE][-+]?[0-9]+)?$"
  if (all(there %in% c("TRUE", "FALSE"))) {
    as.logical(text)
  } else if (all(grepl(number, there))) {
    as.numeric(text)
  } else {
    text
  }
}

## A CSV has no types, so the text "007" would come back as the number 7, and
## the task would be another one
check_same_when_read <- function(plan, again) {
  same <- vapply(
    names(plan),
    function(name) {
      # an empty column is not passed, so its type does not matter
      all(is.na(plan[[name]])) &&
        all(is.na(again[[name]])) ||
        isTRUE(all.equal(plan[[name]], again[[name]]))
    },
    NA
  )
  if (!all(same)) {
    cli::cli_abort(
      c(
        "{.code {names(plan)[!same][1]}} would not be the same when the CSV file is read.",
        i = "Text that looks like a number, {.val {TRUE}} or {.val {NA}} is read as such. Write something else, such as {.val k7} for {.val 7}."
      ),
      call = called_function()
    )
  }
}
