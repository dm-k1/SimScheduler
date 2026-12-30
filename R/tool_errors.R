## =====================================================================
##  What an error says: which function failed, and its text when it is saved or
##  passed on
## =====================================================================

## The function that the user called, for `call` in cli_abort(): the first
## exported one in the calls. A mistake in a study is found many functions
## deeper, and those names say nothing to the user. Without one (a worker, or a
## test of an internal function): the function that asks
called_function <- function() {
  asks <- parent.frame()
  package <- topenv()
  exported <- mget(getNamespaceExports(package), package)
  for (i in seq_len(sys.nframe())) {
    if (any(vapply(exported, identical, NA, sys.function(i)))) {
      return(sys.frame(i))
    }
  }
  asks
}

## The text of an error or warning, to save or to use in another message. As it
## is shown it can have colours and is cut into lines as wide as the console, so
## it would differ per computer
condition_text <- function(condition) {
  withr::local_options(cli.condition_width = Inf, cli.num_colors = 1L)
  cli::ansi_strip(rlang::cnd_message(condition))
}

## Text that is part of the message itself, and not a value in it: cli would run
## what is between { }
as_plain_text <- function(text) gsub("([{}])", "\\1\\1", text)

## Lines below another one in a message of cli
indented <- function(lines) stats::setNames(lines, rep(" ", length(lines)))
