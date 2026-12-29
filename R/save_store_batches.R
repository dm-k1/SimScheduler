## =====================================================================
##  Adding batches to the file of a task. What is in it: see
##  project_read_batches.R
## =====================================================================

## Adds batches, by their number, to those in the file
store_batches <- function(new, folder) {
  file <- batches_file(folder)
  batches <- c(read_batches(folder), new)
  if (anyDuplicated(names(batches))) {
    cli::cli_abort(
      "{.file {file}} has such a batch already: is another run using this study?",
      call = called_function()
    )
  }
  batches <- batches[order(as.integer(names(batches)))]
  write_whole(file, function(partial) saveRDS(batches, partial))
}
