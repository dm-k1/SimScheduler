## =====================================================================
##  A study without the global variables of the session
##
##  A study is one file, and its workers have no global variables of the session
##  that started them. But in this session its functions would find those. So
##  they are hidden here, when the code is compared and when it runs: then a
##  study is the same everywhere, and a column that is called like a global
##  variable is no change in its code.
## =====================================================================

## Runs `code` while the functions in `fns` find what belongs to their study
## and what is in `outside`: the attached packages
without_globals <- function(fns, code, outside = parent.env(globalenv())) {
  studies <- unique(lapply(Filter(is.function, fns), study_environment))
  studies <- Filter(Negate(is.null), studies)
  on.exit(
    for (study in studies) {
      parent.env(study) <- globalenv()
    }
  )
  for (study in studies) {
    parent.env(study) <- outside
  }
  force(code)
}

## The same, for code that runs the functions
run_without_globals <- function(fns, code) {
  without_globals(fns, code, outside = attached_packages())
}

## The environment with the functions of a study: the last one before the global
## environment. NULL for a function that was not made in a file of a study: one
## of a package, or one made in the global environment itself
study_environment <- function(fn) {
  env <- environment(fn)
  while (!is.null(env) && !identical(env, emptyenv())) {
    if (isNamespace(env) || identical(env, globalenv())) {
      return(NULL)
    }
    if (identical(parent.env(env), globalenv())) {
      return(env)
    }
    env <- parent.env(env)
  }
  NULL
}

## An environment from which the attached packages are found, also one that the
## study attaches while it runs. R puts that one between the global environment
## and the others, so after library() and require() the first is looked up again
attached_packages <- function() {
  outside <- new.env(parent = parent.env(globalenv()))
  then_look_again <- function(attach) {
    force(attach)
    function(...) {
      on.exit(parent.env(outside) <- parent.env(globalenv()))
      call <- sys.call()
      call[[1]] <- attach
      eval(call, parent.frame())
    }
  }
  outside$library <- then_look_again(base::library)
  outside$require <- then_look_again(base::require)
  # R itself keeps the random state as a global variable
  makeActiveBinding(
    ".Random.seed",
    function() get(".Random.seed", globalenv()),
    outside
  )
  outside
}
