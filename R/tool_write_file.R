## =====================================================================
##  Writing any file, so that there is never half a file
## =====================================================================

## Write under another name, then rename: a run that stops leaves no half files
write_whole <- function(file, write) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  partial <- tempfile(tmpdir = dirname(file), fileext = ".partial")
  on.exit(unlink(partial))
  write(partial)
  if (!file.rename(partial, file)) {
    cli::cli_abort("Could not write {.file {file}}.", call = called_function())
  }
}
