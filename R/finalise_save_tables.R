## =====================================================================
##  The results tables of a study: what its function `summarise` makes of the
##  results, a table or a list of them, and their CSV files
##
##  <project>/results/tables/<study>/
##    <name>.csv    a table of the list, by its name there (its number when it
##                  has none)
##    table.csv     when it is one table
## =====================================================================

has_summary <- function(opened) is.function(opened$simulation$summarise)

## From a seed, for a study that draws random numbers here (a bootstrap).
## `results`: with the datasets that failed
make_tables <- function(opened, results, ...) {
  if (!has_summary(opened)) {
    cli::cli_abort(
      "The {.fn simulation} of {opened$name} has no {.arg summarise}.",
      call = called_function()
    )
  }
  if (opened$simulation$drop_failed) {
    results <- without_failed(results)
  }
  from_seed(
    summary_seed(opened$seed, opened$name),
    opened$simulation$summarise(results, ...)
  )
}

summary_seed <- function(master_seed, study) {
  seeds_from("summary", master_seed, study)
}

## Gives the names of the files, and says what is not in them
save_tables <- function(tables, folder) {
  tables <- tables_in(tables)
  can_be_saved <- vapply(tables, is_table, NA)
  left_out <- names(tables)[!can_be_saved]
  if (length(left_out) > 0) {
    cli::cli_inform("Not saved, because it is not a table: {left_out}")
  }
  tables <- tables[can_be_saved]
  files <- table_files(names(tables))
  for (i in seq_along(tables)) {
    save_table(tables[[i]], file.path(folder, files[i]))
  }
  older <- setdiff(list.files(folder, "[.]csv$"), files)
  if (length(older) > 0) {
    cli::cli_inform("Not from this run, but also in {.file {folder}}: {older}")
  }
  files
}

## Every table with its name. One in a list in the list is called list$table
tables_in <- function(tables, name = NULL) {
  if (!is.list(tables) || is.object(tables) || length(tables) == 0) {
    return(stats::setNames(list(tables), name %||% "table"))
  }
  names <- names(tables) %||% rep("", length(tables))
  names <- ifelse(nzchar(names), names, seq_along(tables))
  if (!is.null(name)) {
    names <- paste0(name, "$", names)
  }
  do.call(c, unname(Map(tables_in, tables, names)))
}

is_table <- function(x) is.data.frame(x) || (is.atomic(x) && !is.null(x))

## File names that every computer takes, also one that sees no difference
## between a and A
table_files <- function(names) {
  names <- gsub("[^[:alnum:]_.-]+", "_", names)
  again <- make.unique(tolower(names), sep = "_")
  paste0(ifelse(duplicated(tolower(names)), again, names), ".csv")
}

save_table <- function(table, file) {
  if (is.null(dim(table))) {
    table <- if (is.null(names(table))) {
      data.frame(value = table)
    } else {
      data.frame(name = names(table), value = unname(table))
    }
  }
  table <- as.data.frame(table)
  rows <- attr(table, "row.names")
  if (is.character(rows)) {
    table <- cbind(row = rows, table)
  }
  # a cell cannot hold a table
  lists <- vapply(
    table,
    function(column) is.list(column) && !is.data.frame(column),
    NA
  )
  if (any(lists)) {
    cli::cli_inform(
      "Not in {basename(file)}, because it is a list: {names(table)[lists]}"
    )
  }
  write_whole(file, function(partial) {
    utils::write.csv(table[!lists], partial, row.names = FALSE, na = "")
  })
}
