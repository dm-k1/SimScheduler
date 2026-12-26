## =====================================================================
##  The workers: R processes that each run one batch at a time (crew), or with
##  workers = 0 this process, for tests and for finding an error
##
##    size           how many batches can run at once
##    start(batch)   starts a batch: list(id, work), `work` run_batch()'s arguments
##    next_back()    waits for a batch: list(id, result), or list(id, lost) with
##                   the reason when its worker stopped
##    stop()         ends the workers
## =====================================================================
start_workers <- function(workers, log_folder = NULL) {
  if (workers == 0) {
    back <- NULL
    return(list(
      size = 1,
      start = function(batch) {
        back <<- list(id = batch$id, result = do.call(run_batch, batch$work))
      },
      next_back = function() back,
      stop = function() invisible()
    ))
  }

  controller <- crew::crew_controller_local(
    workers = workers,
    crashes_max = 1000, # run_plans() itself counts how often a batch is lost
    options_local = crew::crew_options_local(log_directory = log_folder)
  )
  controller$start()
  # the study's functions go along with each batch, as they were checked: nothing is
  # read again. A worker loads this package itself, for run_batch()
  attached <- rev(setdiff(.packages(), c("base", getOption("defaultPackages"))))
  list(
    size = workers,
    start = function(batch) {
      controller$push(
        command = do.call(run_batch, work),
        data = list(work = batch$work),
        globals = list(run_batch = run_batch),
        packages = attached,
        name = batch$id
      )
    },
    next_back = function() {
      while (is.null(finished <- controller$pop())) {
        controller$wait(mode = "one", seconds_timeout = 60)
      }
      if (identical(finished$status, "success")) {
        return(list(id = finished$name, result = finished$result[[1]]))
      }
      list(id = finished$name, lost = paste(finished$status, finished$error))
    },
    stop = function() controller$terminate()
  )
}
