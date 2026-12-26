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
  repeat {
    over <- over || hours_spent(run) + sum(hours_expected(run)) > budget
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
    take_back(run, pool$next_back())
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

## A group with no batches out: run what it lacks, or measure it
next_step <- function(run, group) {
  ids <- run$groups[[group]]
  tasks <- run$tasks[ids]
  failed <- vapply(tasks, function(task) length(failed_datasets(task)), 1L)
  if (any(failed > run$settings$max_failed)) {
    return(set_aside(run, group, "too many datasets failed"))
  }
  batches <- unlist(lapply(ids, function(id) batches_missing(run, id)), recursive = FALSE)
  if (length(batches) > 0) {
    run$status[[group]]$state <- "running"
    run$queue <- c(run$queue, batches)
    return(invisible())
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

  rule <- sample_size_rule(
    run$studies[[dirname(tasks[[1]]$folder)]]$functions,
    tasks[[1]]$row$sample_size_rule
  )
  wanted <- tryCatch(
    vapply(tasks, function(task) more_datasets(task, now, rule), 1),
    error = identity
  )
  if (inherits(wanted, "error")) {
    return(set_aside(run, group, rlang::cnd_message(wanted)))
  }
  for (id in ids) {
    run$tasks[[id]]$wanted <- wanted[[id]]
  }
  save_asked_for(run, dirname(tasks[[1]]$folder))
  if (run$settings$first_round_only) {
    run$status[[group]]$state <- "needs more"
  } else {
    next_step(run, group)
  }
}

## How precise a group is now: a number per quantity, smaller when more precise (such as an
## MCSE), to compare with the plan's `target`; or a data frame with columns `precision` and
## `target`. The quantity furthest from its target counts.
measure <- function(run, tasks) {
  study <- run$studies[[dirname(tasks[[1]]$folder)]]
  name <- tasks[[1]]$row$target_type
  results <- dplyr::bind_rows(lapply(tasks, results_of_task))
  own <- study$functions[[name]]
  now <- if (is.function(own)) {
    withr::with_seed(seeds_of(run$seed, study$name, tasks[[1]]$group, 0), own(results))
  } else {
    measured <- unique(unlist(lapply(tasks, measured_columns)))
    # without the columns of `other`: a bootstrap copies these a thousand times
    from_plan <- c("task", "dataset", "measured_together", names(for_results(tasks[[1]]$row)))
    results <- results[union(measured, from_plan)]
    mcse_of(results, measured, study$functions$estimates, relative = name == "relative_mcse")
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

## `target_type` mcse and relative_mcse: how precise the study's estimates() are, by a
## bootstrap. Without that function: every mean, by its formula. Relative: as a share of the
## estimate itself.
mcse_of <- function(results, measured, estimates = NULL, relative = FALSE) {
  if (is.function(estimates)) {
    now <- data.frame(
      estimate = estimates(results),
      mcse = bootstrap_mcse(results, estimates)
    )
  } else {
    now <- means_of(results, measured)
  }
  if (relative) {
    now$mcse <- ifelse(now$mcse == 0, 0, now$mcse / abs(now$estimate))
  }
  stats::setNames(now$mcse, rownames(now))
}

## The mean of every numeric column in `measured`, apart for each task and each combination
## of the other columns, such as a method
means_of <- function(results, measured) {
  number <- vapply(results[measured], function(x) is.numeric(x) || is.logical(x), NA)
  if (!any(number)) {
    stop("`measured` has no column with numbers", call. = FALSE)
  }
  quantity <- interaction(results[c("task", measured[!number])], drop = TRUE)
  if (anyDuplicated(data.frame(quantity, results$dataset))) {
    stop(
      "A dataset has several numbers for one mean: add a column to `measured` that says ",
      "what each belongs to, or a function estimates() to the study",
      call. = FALSE
    )
  }
  dplyr::bind_rows(lapply(results[measured[number]], function(column) {
    values <- split(column, quantity)
    data.frame(
      estimate = vapply(values, mean, 1),
      mcse = vapply(
        values,
        function(x) if (is.logical(x)) mcse_proportion(x) else stats::sd(x) / sqrt(length(x)),
        1
      )
    )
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
  datasets <- sum(vapply(run$tasks[run$groups[[group]]], `[[`, 1, "wanted"))
  message(group, ": done, ", datasets, " datasets")
}

## The other groups go on; this one's waiting batches do not
set_aside <- function(run, group, reason) {
  run$status[[group]]$state <- paste("set aside:", reason)
  run$queue <- Filter(function(batch) batch$group != group, run$queue)
  message(group, ": set aside, ", reason)
}


## ---- Batches in the queue ----------------------------------------------------------------

batches_missing <- function(run, id) {
  task <- run$tasks[[id]]
  datasets <- datasets_missing(task)
  parts <- unname(split(datasets, ceiling(seq_along(datasets) / task$batch)))
  files <- batch_file(task$folder, free_numbers(task$folder, length(parts)))
  Map(
    function(datasets, file) {
      list(
        id = file,
        task = id,
        group = task$group,
        file = file,
        lost = 0,
        work = list(
          fn = task$fn,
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
  aside <- function() startsWith(run$status[[batch$group]]$state, "set aside")

  if (!is.null(back$lost)) {
    batch$lost <- batch$lost + 1
    message(batch$id, ": lost, ", back$lost)
    if (batch$lost >= run$settings$max_lost && !aside()) {
      set_aside(run, batch$group, paste("a batch was lost", batch$lost, "times"))
    }
    if (!aside()) {
      run$queue <- c(list(batch), run$queue)
    }
    return(invisible())
  }

  save_batch(c(back$result, master_seed = run$seed), batch$file)
  run$tasks[[batch$task]]$datasets <- rbind(run$tasks[[batch$task]]$datasets, back$result$datasets)
  failed <- length(failed_datasets(run$tasks[[batch$task]]))
  if (failed > run$settings$max_failed && !aside()) {
    set_aside(run, batch$group, "too many datasets failed")
  }
  groups_out <- vapply(c(run$queue, run$running), `[[`, "", "group")
  if (!aside() && !batch$group %in% groups_out) {
    next_step(run, batch$group)
  }
  write_progress(run)
}

## One file per study, so the tasks of a group get their datasets in one step. A
## run that stops halfway then knows what it had asked for.
save_asked_for <- function(run, folder) {
  file <- file.path(folder, "asked_for.csv")
  tasks <- run$studies[[folder]]$tasks
  now <- data.frame(
    task = vapply(tasks, `[[`, "", "name"),
    datasets = vapply(run$tasks[names(tasks)], `[[`, 1, "wanted")
  )
  if (file.exists(file)) {
    # rows that are not in the plan now
    before <- utils::read.csv(file, colClasses = c("character", NA))
    now <- rbind(now, before[!before$task %in% now$task, ])
  }
  write_whole(file, function(partial) utils::write.csv(now, partial, row.names = FALSE))
}
