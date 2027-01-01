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
##  There is no time limit: an analysis that may never end needs one of its own
## =====================================================================
start_workers <- function(
  workers,
  log_folder = NULL,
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
  list(
    size = workers,
    start = function(batch) {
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
        finished <- wait_for_one(controller, wait)
      }
      if (is.null(finished)) {
        return(NULL)
      }
      if (identical(finished$status, "success")) {
        return(list(id = finished$name, result = finished$result[[1]]))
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
