## =====================================================================
##  The workers: R processes that each run one batch at a time (crew), or with
##  workers = 0 this process, for tests and for finding an error
##
##    size           how many batches can run at once
##    start(batch)   starts a batch: list(id, work), `work` run_batch()'s
##                   arguments
##    next_back(wait) waits for a batch: list(id, result), or list(id, lost)
##                   with the reason when its worker stopped. NULL: none was
##                   back within `wait` seconds stop() ends the workers
##
##  A batch that takes longer than `max_minutes` is cancelled and comes back as
##  lost. crew has a time limit of its own, but in version 1.3.3 that gives an
##  error.
## =====================================================================
start_workers <- function(
  workers,
  log_folder = NULL,
  max_minutes = Inf,
  cores_per_worker = 1
) {
  if (workers == 0) {
    back <- NULL
    return(list(
      size = 1,
      start = function(batch) {
        back <<- list(
          id = batch$id,
          result = run_without_globals(
            batch$work$fns,
            with_cores(cores_per_worker, do.call(run_batch, batch$work))
          )
        )
      },
      next_back = function(wait) back,
      stop = function() invisible()
    ))
  }

  controller <- crew::crew_controller_local(
    workers = workers,
    crashes_max = 1000, # run_simulations() itself counts how often a batch is lost
    options_local = crew::crew_options_local(log_directory = log_folder)
  )
  controller$start()
  # the study's functions go along with each batch, as they were checked:
  # nothing is read again. A worker loads this package itself, for run_batch()
  attached <- rev(setdiff(.packages(), c("base", getOption("defaultPackages"))))
  folders <- .libPaths()
  started <- list() # when, of the batches that run
  minutes <- function(id) {
    as.numeric(difftime(Sys.time(), started[[id]], units = "mins"))
  }
  list(
    size = workers,
    start = function(batch) {
      started[[batch$id]] <<- Sys.time()
      controller$push(
        command = {
          # again: a startup file such as .Rprofile can have changed them
          .libPaths(folders)
          with_cores(cores_per_worker, do.call(run_batch, work))
        },
        data = list(
          work = batch$work,
          cores_per_worker = cores_per_worker,
          folders = folders
        ),
        globals = list(run_batch = run_batch, with_cores = with_cores),
        packages = attached,
        library = folders,
        name = batch$id
      )
    },
    next_back = function(wait) {
      finished <- controller$pop()
      if (is.null(finished)) {
        left <- max_minutes - max(vapply(names(started), minutes, 1))
        finished <- wait_for_one(controller, min(wait, max(0.1, 60 * left)))
        late <- Filter(function(id) minutes(id) >= max_minutes, names(started))
        if (length(late) > 0) {
          controller$cancel(names = late)
        }
        finished <- finished %||% controller$pop()
      }
      if (is.null(finished)) {
        return(NULL)
      }
      started[[finished$name]] <<- NULL
      if (identical(finished$status, "success")) {
        return(list(id = finished$name, result = finished$result[[1]]))
      }
      if (identical(finished$status, "cancel")) {
        return(list(
          id = finished$name,
          lost = paste("it took more than", max_minutes, "minutes")
        ))
      }
      list(id = finished$name, lost = paste(finished$status, finished$error))
    },
    stop = function() controller$terminate()
  )
}

## The number of cores that brms, rstan, cmdstanr and parallel::mclapply() use,
## when the study gives them none itself
with_cores <- function(cores, code) {
  withr::with_options(list(mc.cores = cores), code)
}

## Linear algebra on one thread: a thread per core in every worker overloads the
## machine. A value set from outside is kept. And workers find packages where
## this process does, also after .libPaths()
settings_for_workers <- function() {
  threads <- c(
    OPENBLAS_NUM_THREADS = "1",
    OMP_NUM_THREADS = "1",
    MKL_NUM_THREADS = "1",
    VECLIB_MAXIMUM_THREADS = "1" # macOS
  )
  c(
    threads[!nzchar(Sys.getenv(names(threads)))],
    R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)
  )
}

## Waits until a batch is back, at most `seconds`. Gives it, or NULL. In an
## interactive session with short sleeps: the wait of crew loses a Ctrl+C that
## comes while it waits (nanonext 1.10.4)
wait_for_one <- function(controller, seconds, sleeps = interactive()) {
  if (!sleeps) {
    controller$wait(mode = "one", seconds_timeout = seconds)
    return(controller$pop())
  }
  started <- Sys.time()
  repeat {
    finished <- controller$pop()
    waited <- seconds_since(started)
    if (!is.null(finished) || waited >= seconds) {
      return(finished)
    }
    # shorter at first, so that fast batches do not wait for it
    Sys.sleep(min(0.02, 0.001 + waited / 50))
  }
}
