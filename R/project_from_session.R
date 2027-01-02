## =====================================================================
##  Functions from the session, for a study without an R file. A worker has
##  nothing of the session, so what these functions use goes along: other
##  functions and variables, and what those use. They are copied to an
##  environment of the study's own. From then on the study is the same as one
##  that was read from a file: see tool_without_globals.R
##
##  What belongs to a package stays there. A function that was made by another
##  one keeps the variables of that one, in a copy
## =====================================================================

## `env`: where simulation() was called. Gives a list with
##   functions     the environment of the study
##   take(x)       a function, or a list with functions, as the study has it
##   taken()       what came along, by name
##   copies()      every environment that was made
project_from_session <- function(env) {
  functions <- new.env(parent = globalenv())
  # each environment, and the copy of it
  seen <- new.env()
  seen$from <- list(globalenv())
  seen$to <- list(functions)
  session <- environments_up_to_global(env)
  taken <- list()

  copy_of <- function(env) {
    if (stays_as_it_is(env)) {
      return(env)
    }
    for (i in seq_along(seen$from)) {
      if (identical(seen$from[[i]], env)) {
        return(seen$to[[i]])
      }
    }
    copy <- new.env(parent = copy_of(parent.env(env)))
    seen$from <- c(seen$from, list(env))
    seen$to <- c(seen$to, list(copy))
    copy
  }

  take <- function(x) {
    if (is.list(x) && !is.data.frame(x)) {
      for (i in seq_along(x)) {
        if (!is.null(x[[i]])) {
          x[[i]] <- take(x[[i]])
        }
      }
      return(x)
    }
    if (!is.function(x) || is.primitive(x)) {
      return(x)
    }
    env <- environment(x)
    copy <- copy_of(env)
    if (identical(copy, env)) {
      return(x)
    }
    uses <- codetools::findGlobals(x, merge = FALSE)
    for (name in uses$functions) {
      bring(name, env, "function")
      for (method in methods_in_session(name, session)) {
        bring(method, env, "function")
      }
    }
    for (name in uses$variables) {
      bring(name, env, "any")
    }
    environment(x) <- copy
    x
  }

  # looks where R would, and stops at the first package
  bring <- function(name, env, mode) {
    while (!stays_as_it_is(env)) {
      if (exists(name, env, mode = mode, inherits = FALSE)) {
        copy <- copy_of(env)
        if (!exists(name, copy, inherits = FALSE)) {
          value <- get(name, env, mode = mode, inherits = FALSE)
          check_can_go_along(value, name)
          # first, because functions can call each other
          assign(name, value, copy)
          assign(name, take(value), copy)
          if (any(vapply(session, identical, NA, env))) {
            taken[[name]] <<- value
          }
        }
        return(invisible())
      }
      if (identical(env, globalenv())) {
        return(invisible())
      }
      env <- parent.env(env)
    }
  }

  list(
    functions = functions,
    take = take,
    taken = function() taken,
    copies = function() seen$to
  )
}

environments_up_to_global <- function(env) {
  found <- list()
  while (!stays_as_it_is(env)) {
    found <- c(found, list(env))
    if (identical(env, globalenv())) {
      break
    }
    env <- parent.env(env)
  }
  found
}

## Of a package, or of R itself: a worker has that too
stays_as_it_is <- function(env) {
  is.null(env) ||
    identical(env, emptyenv()) ||
    identical(env, baseenv()) ||
    isNamespace(env) ||
    grepl("^(package|imports):", attr(env, "name") %||% "")
}

## print() uses print.my_class() without naming it. Without that one a worker
## would silently use print.default()
methods_in_session <- function(generic, session) {
  groups <- c("Ops", "Math", "Summary")
  begins <- paste0(c(generic, groups), ".")
  unlist(lapply(session, function(env) {
    names <- ls(env, all.names = TRUE)
    fits <- Reduce(`|`, lapply(begins, function(one) startsWith(names, one)))
    names <- names[fits]
    names[vapply(names, exists, NA, where = env, mode = "function")]
  }))
}

## These are about this R process only
check_can_go_along <- function(value, name) {
  if (typeof(value) == "externalptr" || inherits(value, "connection")) {
    cli::cli_abort(
      c(
        "The study uses {.code {name}} of your session, which cannot go to a worker: it is {.obj_type_friendly {value}}.",
        i = "Make it inside the function that uses it."
      ),
      call = called_function()
    )
  }
}

## `cut_off` = 0.05, and of a function or something large only the name
taken_in_words <- function(taken) {
  vapply(
    names(taken),
    function(name) {
      value <- taken[[name]]
      if (is.function(value)) {
        paste0(name, "()")
      } else if (is.atomic(value) && length(value) == 1) {
        text <- if (is.character(value)) {
          encodeString(value, quote = "\"")
        } else {
          format(value, digits = 15)
        }
        paste0("`", name, "` = ", text)
      } else {
        paste0("`", name, "`")
      }
    },
    "",
    USE.NAMES = FALSE
  )
}
