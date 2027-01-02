## =====================================================================
##  Reading a study: its functions, from its R file or from the session, and what
##  a task gets of them. project_find_study.R says which study
## =====================================================================

## What one task runs: list(generate, analyse, assigned, method, settings), the
## last two only with `methods`. `assigned`: what `analyse` gets next to the
## data. `settings`: the arguments of the method itself. A method in the list is
## a function of its own, so a change in one says nothing about the others
functions_of <- function(row, simulation) {
  with_method <- !is.na(row$methods)
  settings <- paste0("arg_", names(simulation$settings), recycle0 = TRUE)
  list(
    generate = simulation$generate[[row$generate]],
    analyse = simulation$analyse[[row$analyse]],
    assigned = analysis_assigned(row),
    method = if (with_method) simulation$methods[[row$arg_method]],
    settings = if (with_method) arguments_of(row[settings], 1)
  )
}

## The arguments a function has, of those that are there
arguments_for <- function(fn, arguments) {
  takes <- names(formals(fn))
  if ("..." %in% takes) {
    takes <- c(takes, setdiff(names(arguments), "dataset"))
  }
  arguments[names(arguments) %in% takes]
}

## The plan with a row per method, that `analyse` gets as `method`, and its
## settings, which are arguments of that task only. `setting` stays
## that of the plan's row; `id` is unique
with_methods <- function(plan, simulation) {
  if (is.null(simulation$methods)) {
    plan$id <- plan$setting
    return(plan)
  }
  methods <- names(simulation$methods)
  rows <- rep(seq_len(nrow(plan)), each = length(methods))
  each <- plan[rows, , drop = FALSE]
  each$arg_method <- rep(methods, nrow(plan))
  each$id <- file.path(each$setting, as_file_name(each$arg_method))
  for (name in names(simulation$settings)) {
    each[[paste0("arg_", name)]] <- rep(
      simulation$settings[[name]],
      nrow(plan)
    )
  }
  rownames(each) <- NULL
  each
}

## Before anything runs: do the functions take what the plan gives them? `row`:
## of the plan with a row per method
check_task_arguments <- function(fns, row) {
  task <- row$setting
  given <- setdiff(names(arguments_of(row, 1)), of_the_method(fns))
  takes <- list(
    generate = names(formals(fns$generate)),
    analyse = names(formals(fns$analyse))
  )
  if ("method" %in% takes$generate && !is.null(fns$method)) {
    cli::cli_abort(
      "{task}: the function in {.code generate} must not depend on {.arg method}.",
      call = called_function()
    )
  }
  if (!is.null(fns$method) && !any(c("method", "...") %in% takes$analyse)) {
    cli::cli_abort(
      "{task}: the function in {.code analyse} needs an argument {.arg method}, because there are {.arg methods}.",
      call = called_function()
    )
  }
  check_settings_not_taken(takes, names(fns$settings), task)
  if (!"data" %in% takes$analyse) {
    cli::cli_abort(
      "{task}: the function in {.code analyse} needs an argument {.arg data}.",
      call = called_function()
    )
  }
  plan_check_arguments(row$generate, fns$generate, given)
  lacking <- lacking_values(fns$generate, given)
  if (length(lacking) > 0) {
    cli::cli_abort(
      "{task}: there is no value for the argument {.arg {lacking}}.",
      call = called_function()
    )
  }
  check_not_shortened(fns$generate, given, task)
  from <- from_of_text(row$from_generate)
  analysis_check(fns, from, given, task, row[what_runs])
}

## Only the method gets its settings. An argument with that name would silently
## keep its default
check_settings_not_taken <- function(takes, settings, task) {
  for (part in names(takes)) {
    both <- intersect(takes[[part]], settings)
    if (length(both) > 0) {
      cli::cli_abort(
        c(
          "{task}: the function in {.code {part}} has an argument {.arg {both[1]}}, but that is also one of a method.",
          i = "Only the method gets it. Give one of them another name."
        ),
        call = called_function()
      )
    }
  }
}

## The arguments without a default that get no value from `given`
lacking_values <- function(fn, given) {
  no_default <- vapply(
    formals(fn),
    function(x) is.name(x) && !nzchar(as.character(x)),
    NA
  )
  setdiff(names(formals(fn))[no_default], c(given, "dataset", "..."))
}

## With `...`, R takes `n` for an argument that begins with it, such as
## `n_draws`, and says nothing
check_not_shortened <- function(fn, given, task) {
  takes <- names(formals(fn))
  if (!"..." %in% takes) {
    return(invisible())
  }
  before_dots <- takes[seq_len(match("...", takes) - 1)]
  can_be_taken <- setdiff(before_dots, given)
  for (name in setdiff(given, takes)) {
    longer <- can_be_taken[startsWith(can_be_taken, name)]
    if (length(longer) > 0) {
      cli::cli_abort(
        c(
          "{task}: R would use the argument {.arg {name}} as {.arg {longer[1]}}, because the function has {.arg ...}.",
          i = "Give one of them another name."
        ),
        call = called_function()
      )
    }
  }
}


## ---- Its functions ----------------------------------------------------------

## The study with all its functions, checked against its plan. `given`: from
## project_given() or project_find(). With `functions`, the environment that they
## are in. The functions find the master seed there as `master_seed`. `taken`:
## what came along from the session. `replaced`: the stand-ins that were used
load_study <- function(given, seed = 0) {
  if (!is.null(given$small) && !is.null(given$saved)) {
    return(given$saved)
  }
  from_file <- !is.null(given$rfile)
  source <- if (from_file) {
    source_file(given, seed)
  } else {
    source_session(given)
  }
  plan <- given$plan
  named <- function(names, column) {
    names <- unique(names)
    fns <- lapply(names, source$find, column, "function")
    stats::setNames(fns, names)
  }
  methods <- expand_methods(source$find(plan$methods[1], "methods", "list"))
  simulation <- structure(
    list(
      plan = plan,
      generate = named(plan$generate, "generate"),
      analyse = named(plan$analyse, "analyse"),
      measures = measures_of(plan, source$find),
      summarise = source$find(plan$summarise[1], "summarise", "function"),
      methods = methods$methods,
      settings = methods$settings,
      names = list(
        summarise = plan$summarise[1] %||% "summarise",
        # found only in what was saved, because nothing else has them
        nameless = source$nameless
      )
    ),
    class = "simulation"
  )
  simulation$functions <- source$functions
  simulation$taken <- source$taken()
  # last, because the session can have a variable with that name
  assign("master_seed", as.integer(seed), source$functions)
  simulation$taken$master_seed <- NULL
  if (!is.null(given$small)) {
    simulation <- small_simulation(simulation, given$small, source$copies())
  }
  check_simulation(simulation)
  simulation
}

## Both give list(functions, find, taken, copies, nameless). `find`: gives the
## function or the list that the plan names in a column, NULL for no name

## Only what is in the file and in packages, and not the global variables of
## this session: the workers do not have those
source_file <- function(given, seed) {
  functions <- new.env(parent = globalenv())
  functions$master_seed <- as.integer(seed)
  while_reading(tryCatch(
    withr::with_dir(
      given$home %||% given$project,
      sys.source(given$rfile, functions, keep.source = FALSE)
    ),
    error = function(e) {
      cli::cli_abort(
        "The file {.file {given$rfile}} of the study {given$name} cannot be read.",
        parent = e,
        call = called_function()
      )
    }
  ))
  list(
    functions = functions,
    find = function(name, column, mode) {
      if (!is.null(name)) {
        plan_function(name, functions, column, mode, file = given$rfile)
      }
    },
    taken = list,
    copies = function() list(functions),
    nameless = character()
  )
}

source_session <- function(given) {
  session <- project_from_session(given$env)
  # the names of what simulation() or the plan names
  used <- new.env()
  # it is there for the next one that uses it, and is no news for the user
  take <- function(x, name) {
    x <- session$take(x)
    used$roles <- c(used$roles, name)
    if (is.function(x) && !is.null(name)) {
      if (!stays_as_it_is(environment(x))) {
        assign(name, x, session$functions)
      }
    }
    x
  }
  find <- if (is.null(given$saved)) {
    function(name, column, mode) {
      take(find_given(name, column, mode, given), name)
    }
  } else {
    function(name, column, mode) {
      find_saved(name, column, mode, given, take)
    }
  }
  nameless <- names(Filter(
    function(one) isTRUE(one$nameless),
    given$direct
  ))
  list(
    functions = session$functions,
    find = find,
    taken = function() {
      taken <- session$taken()
      taken[setdiff(names(taken), used$roles)]
    },
    copies = session$copies,
    nameless = given$saved$names$nameless %||% nameless
  )
}

## First what simulation() got itself, and then by its name where it was called
find_given <- function(name, column, mode, given) {
  direct <- given$direct[[column]]
  if (is.null(name)) {
    return(direct$fn)
  }
  if (is.null(direct$fn) || !identical(direct$name, name)) {
    return(plan_function(name, given$env, column, mode))
  }
  if (isTRUE(direct$also_in_plan)) {
    check_same_function(direct, given$env)
  }
  direct$fn
}

check_same_function <- function(direct, env) {
  other <- get0(direct$name, env, mode = "function")
  if (!is.null(other) && !identical(other, direct$fn)) {
    cli::cli_abort(
      "Two functions for {.arg analyse} are called {.fn {direct$name}}. Give one of them another name.",
      call = called_function()
    )
  }
}

## For a study that is read: what the session has now under that name, and
## otherwise what it had in the last run
find_saved <- function(name, column, mode, given, take) {
  saved <- given$saved
  before <- switch(
    column,
    generate = ,
    analyse = saved[[column]][[name]],
    precision_measure = saved$measures[[name]],
    summarise = saved$summarise,
    methods = saved_methods(saved)
  )
  if (is.null(name) || column %in% saved$names$nameless) {
    return(before)
  }
  now <- Find(
    Negate(is.null),
    lapply(environments_up_to_global(given$env), function(env) {
      get0(name, env, mode = mode, inherits = FALSE)
    })
  )
  if (is.null(now)) {
    return(before)
  }
  now <- take(now, name)
  # for the others the code is compared with that of the batches
  if (column == "summarise" && !same_function(now, before)) {
    cli::cli_inform(
      "{.fn {name}} is not as it was in the last run: this uses the one of now."
    )
  }
  now
}

## As the user gave them, for expand_methods()
saved_methods <- function(saved) {
  if (is.null(saved$methods)) {
    return(NULL)
  }
  structure(
    list(methods = saved$methods, settings = saved$settings),
    class = "expanded_methods"
  )
}

same_function <- function(one, other) {
  plain <- function(fn) {
    fn <- utils::removeSource(fn)
    list(formals(fn), body(fn))
  }
  identical(plain(one), plain(other))
}

## The measures that the plan names: of SimScheduler, or of the study. `find`:
## see source_file()
measures_of <- function(plan, find) {
  names <- unique(plan$precision_measure)
  measures <- lapply(names, function(name) {
    ready_made()[[name]] %||%
      measure_found(find(name, "precision_measure", "function"), name)
  })
  stats::setNames(measures, names)
}

## While a file is read, simulation() and write_plan() in it do nothing. Else a
## script with everything in it would start itself again
while_reading <- function(code) {
  before <- being_read$now
  on.exit(being_read$now <- before)
  being_read$now <- TRUE
  force(code)
}

being_read <- new.env(parent = emptyenv())
being_read$now <- FALSE
