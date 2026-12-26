## =====================================================================
##  The queue: which batches run, and what a group does when its batches are back.
##  Everything about the run is in `run`, an environment that run_plans() makes
## =====================================================================

## ---- The loop ----------------------------------------------------------------------------

work <- function(run, workers, budget) {
  # before the workers start, so they inherit it
  one_thread_each()
  pool <- start_workers(workers, run$settings$log_folder)
  on.exit(pool$stop())
  last_report <- Sys.time()
  over <- FALSE
  expected <- hours_expected(run)
  repeat {
    over <- over || hours_spent(run) + sum(expected) > budget
    # nothing new starts; what is running comes back
    if (over) {
      run$queue <- list()
    }
    while (length(run$queue) > 0 && length(run$running) < pool$size) {
      batch <- run$queue[[1]]
      run$queue <- run$queue[-1]
      run$running[[batch$id]] <- batch
      pool$start(batch)
    }
    if (length(run$running) == 0) {
      break
    }
    back <- pool$next_back()
    changed <- run$groups[[run$running[[back$id]]$group]]
    take_back(run, back)
    expected[changed] <- hours_expected(run, changed)
    if (difftime(Sys.time(), last_report, units = "mins") > 10) {
      report(run)
      last_report <- Sys.time()
    }
  }
  if (over) {
    message("Stopped: more than the budget of ", budget, " core hours is needed.")
    for (group in names(run$groups)) {
      if (run$status[[group]]$state == "running") run$status[[group]]$state <- "stopped"
    }
  }
}

## Linear algebra on one thread: a thread per core in every worker overloads the
## machine. A value set from outside is kept.
one_thread_each <- function() {
  threads <- c(OPENBLAS_NUM_THREADS = "1", OMP_NUM_THREADS = "1", MKL_NUM_THREADS = "1")
  unset <- threads[!nzchar(Sys.getenv(names(threads)))]
  if (length(unset) > 0) do.call(Sys.setenv, as.list(unset))
}


## ---- One group ---------------------------------------------------------------------------

## What a group does now: called at the start, and when one of its batches is back.
## Its datasets come in rounds. When every task has those of the round, the group is measured,
## and it is done or the next round begins.
next_step <- function(run, group) {
  ids <- run$groups[[group]]
  failed <- vapply(run$tasks[ids], function(task) length(failed_datasets(task)), 1L)
  if (any(failed > run$settings$max_failed)) {
    return(set_aside(run, group, too_many_failed(run$tasks[ids])))
  }
  repeat {
    queue_missing(run, group)
    tasks <- lapply(run$tasks[ids], in_this_round)
    back <- vapply(tasks, function(task) length(datasets_missing(task, run$tasks)) == 0, NA)
    if (!all(back)) {
      return(start_early(run, group, tasks, back))
    }
    if (tasks[[1]]$row$target_type == "count") {
      return(finish(run, group))
    }

    now <- tryCatch(measure(run, tasks), error = identity)
    if (inherits(now, "error")) {
      return(set_aside(run, group, rlang::cnd_message(now)))
    }
    run$status[[group]][c("precision", "target")] <- now[c("precision", "target")]
    if (now$precision <= now$target) {
      return(finish(run, group))
    }
    asked <- tryCatch(ask_more(run, group, tasks, now), error = identity)
    if (inherits(asked, "error")) {
      return(set_aside(run, group, rlang::cnd_message(asked)))
    }
    for (id in ids) {
      run$tasks[[id]]$round <- run$tasks[[id]]$wanted
    }
    run$status[[group]]$measured_early <- NULL
    save_asked_for(run, tasks[[1]]$study_folder)
    if (run$settings$first_round_only) {
      run$status[[group]]$state <- "needs more"
      return(invisible())
    }
  }
}

## With `methods`: some have the datasets of this round, others not yet. When one of those is
## not precise enough, all methods need more, so these can join the queue now. The least
## precise method decides in the end, so this changes when a dataset runs and not how many
## there are.
start_early <- function(run, group, tasks, back) {
  method <- vapply(tasks, function(task) task$arguments$method %||% "", "")
  measured <- run$status[[group]]$measured_early
  new <- setdiff(method, c(method[!back], measured))
  if (
    length(new) == 0 ||
      is.na(tasks[[1]]$row$methods) ||
      tasks[[1]]$row$target_type == "count" ||
      run$settings$first_round_only
  ) {
    return(invisible())
  }
  run$status[[group]]$measured_early <- c(measured, new)
  tryCatch(
    {
      now <- measure(run, tasks[method %in% new])
      if (now$precision > now$target) {
        ask_more(run, group, tasks, now)
        queue_missing(run, group)
      }
    },
    # it may need the other methods too: then it waits for them
    error = function(e) NULL
  )
  invisible()
}

## A task with the datasets of the present round only
in_this_round <- function(task) {
  task$wanted <- task$round
  task
}

## Every task of the group gets what its sample size rule says, and never less than before
ask_more <- function(run, group, tasks, now) {
  rule <- sample_size_rule(
    run$studies[[tasks[[1]]$study_folder]]$functions,
    tasks[[1]]$row$sample_size_rule
  )
  wanted <- vapply(tasks, function(task) more_datasets(task, now, rule), 1)
  for (id in run$groups[[group]]) {
    run$tasks[[id]]$wanted <- max(run$tasks[[id]]$wanted, wanted[[id]])
  }
}

## How precise a group is now: a number per quantity, smaller when more precise (such as an
## MCSE), to compare with the plan's `target`; or a data frame with columns `precision` and
## `target`. The quantity furthest from its target counts.
measure <- function(run, tasks) {
  study <- run$studies[[tasks[[1]]$study_folder]]
  name <- tasks[[1]]$row$target_type
  results <- dplyr::bind_rows(lapply(tasks, results_of_task, run$tasks))
  own <- study$functions[[name]]
  now <- if (is.function(own)) {
    withr::with_seed(seeds_of(run$seed, study$name, tasks[[1]]$group, 0), own(results))
  } else {
    mcse_of_means(results, unique(unlist(lapply(tasks, measured_columns))))
  }
  if (!is.data.frame(now)) {
    targets <- vapply(tasks, function(task) as.numeric(task$row$target), 1)
    now <- list(precision = now, target = min(targets))
  }
  numbers <- c(now$precision, now$target)
  if (
    length(now$precision) == 0 ||
      length(now$target) == 0 ||
      !is.numeric(numbers) ||
      !all(is.finite(numbers)) ||
      any(now$target <= 0)
  ) {
    stop(name, "() gave no usable precision", call. = FALSE)
  }
  now <- data.frame(precision = now$precision, target = now$target)
  now[which.max(now$precision / now$target), ]
}

## `target_type` mcse: of the mean of every numeric column in `measured`, apart for each task
## and each combination of the other columns, such as a method
mcse_of_means <- function(results, measured) {
  number <- vapply(results[measured], function(x) is.numeric(x) || is.logical(x), NA)
  if (!any(number)) {
    stop("`measured` has no column with numbers", call. = FALSE)
  }
  belongs_to <- unique(c("task", intersect("method", names(results)), measured[!number]))
  quantity <- interaction(results[belongs_to], drop = TRUE)
  if (anyDuplicated(data.frame(quantity, results$dataset))) {
    stop(
      "A dataset has several numbers for one mean: add a column to `measured` that says ",
      "what each belongs to",
      call. = FALSE
    )
  }
  unlist(lapply(results[measured[number]], function(column) {
    tapply(column, quantity, function(x) {
      if (is.logical(x)) mcse_proportion(x) else stats::sd(x) / sqrt(length(x))
    })
  }))
}

## What a task is asked for next: in whole batches, and at least one more
more_datasets <- function(task, now, rule) {
  lacking <- rule(now$precision, now$target, task$wanted) - task$wanted
  if (!is.numeric(lacking) || length(lacking) != 1 || !is.finite(lacking)) {
    stop("The sample size rule did not give one number", call. = FALSE)
  }
  task$wanted + task$batch * max(1, ceiling(lacking / task$batch))
}

finish <- function(run, group) {
  run$status[[group]]$state <- "done"
  for (id in run$groups[[group]]) {
    run$tasks[[id]]$wanted <- run$tasks[[id]]$round
  }
  drop_waiting(run, group)
  tasks <- run$tasks[run$groups[[group]]]
  once <- !duplicated(vapply(tasks, `[[`, "", "name")) # methods share their datasets
  datasets <- sum(vapply(tasks[once], `[[`, 1, "wanted"))
  message(group, ": done, ", datasets, " datasets")
}

## With the first line of the first error, so it is clear at once what to look at
too_many_failed <- function(tasks) {
  errors <- unlist(lapply(tasks, function(task) stats::na.omit(task$datasets$error)))
  paste0("too many datasets failed: ", sub("\n.*", "", errors[[1]]))
}

## The other groups go on; this one's waiting batches do not
set_aside <- function(run, group, reason) {
  run$status[[group]]$state <- paste("set aside:", reason)
  drop_waiting(run, group)
  message(group, ": set aside, ", reason)
}

drop_waiting <- function(run, group) {
  run$queue <- Filter(function(batch) batch$group != group, run$queue)
}


## ---- Batches in the queue ----------------------------------------------------------------

## The datasets the group's tasks lack, that are not in a batch already, join the queue
queue_missing <- function(run, group) {
  for (id in run$groups[[group]]) {
    task <- run$tasks[[id]]
    datasets <- setdiff(datasets_missing(task, run$tasks), task$in_batches)
    if (length(datasets) == 0) {
      next
    }
    batches <- batches_of(run, id, datasets)
    run$tasks[[id]]$in_batches <- c(task$in_batches, datasets)
    run$tasks[[id]]$files <- c(task$files, vapply(batches, `[[`, "", "file"))
    run$queue <- c(run$queue, batches)
    run$status[[group]]$state <- "running"
  }
}

batches_of <- function(run, id, datasets) {
  task <- run$tasks[[id]]
  parts <- unname(split(datasets, ceiling(seq_along(datasets) / task$batch)))
  files <- free_files(task$folder, length(parts), task$files)
  Map(
    function(datasets, file) {
      list(
        id = file,
        task = id,
        group = task$group,
        file = file,
        lost = 0,
        work = list(
          fns = task$fns,
          arguments = task$arguments,
          datasets = datasets,
          seeds = seeds_of(run$seed, task$study, task$name, datasets)
        )
      )
    },
    parts,
    files,
    USE.NAMES = FALSE
  )
}

## A batch is back: save it, and if it was its group's last, take the next step
take_back <- function(run, back) {
  batch <- run$running[[back$id]]
  run$running[[back$id]] <- NULL
  # set aside, or done: then this batch is only saved
  over <- function() !run$status[[batch$group]]$state %in% c("waiting", "running")

  if (!is.null(back$lost)) {
    batch$lost <- batch$lost + 1
    message(batch$id, ": lost, ", back$lost)
    if (batch$lost >= run$settings$max_lost && !over()) {
      set_aside(run, batch$group, paste("a batch was lost", batch$lost, "times"))
    }
    if (!over()) {
      run$queue <- c(list(batch), run$queue)
    }
    return(invisible())
  }

  save_batch(c(back$result, master_seed = run$seed), batch$file)
  run$tasks[[batch$task]]$datasets <- rbind(run$tasks[[batch$task]]$datasets, back$result$datasets)
  failed <- length(failed_datasets(run$tasks[[batch$task]]))
  if (failed > run$settings$max_failed && !over()) {
    set_aside(run, batch$group, too_many_failed(run$tasks[batch$task]))
  }
  if (!over()) {
    next_step(run, batch$group)
  }
  # a table with every task takes a while to write, and some batches take no time
  if (
    is.null(run$progress_written) || difftime(Sys.time(), run$progress_written, units = "secs") > 5
  ) {
    write_progress(run)
    run$progress_written <- Sys.time()
  }
}

## One file per study, so the tasks of a group get their datasets in one step. A
## run that stops halfway then knows which round it was in.
save_asked_for <- function(run, folder) {
  file <- file.path(folder, "asked_for.csv")
  tasks <- run$studies[[folder]]$tasks
  now <- data.frame(
    task = vapply(tasks, `[[`, "", "id"),
    datasets = vapply(run$tasks[names(tasks)], `[[`, 1, "round")
  )
  if (file.exists(file)) {
    # rows that are not in the plan now
    before <- utils::read.csv(file, colClasses = c("character", NA))
    now <- rbind(now, before[!before$task %in% now$task, ])
  }
  write_whole(file, function(partial) utils::write.csv(now, partial, row.names = FALSE))
}
