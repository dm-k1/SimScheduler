## =====================================================================
##  Does a study that goes on still give the same results? A manager:
##  load_scheduler.R starts it once, before anything new runs. The last saved
##  dataset of each task runs again and is compared with what was saved. That
##  also shows what the code does not: another data file, or another program
##  outside R
## =====================================================================

## Only for tasks that still have something to run. It only tells: a difference
## can be meant, or come from another kind of processor. Nothing is saved, and
## the time is not in the core hours
repeat_saved <- function(run, needed) {
  # over the budget nothing new starts
  if (!run$settings$check_saved || needed$hours >= run$settings$budget) {
    return(invisible())
  }
  runs <- Filter(function(task) length(task$datasets) > 0, needed$tasks)
  last <- vapply(run$tasks[names(runs)], last_good_dataset, 1)
  last <- last[!is.na(last)]
  if (length(last) == 0) {
    return(invisible())
  }
  cli::cli_inform(
    "Before it goes on: the last saved dataset of {count_rows(run$tasks[names(last)])} task{?s} runs again, to see if the results are still the same."
  )
  again <- run_again(run, last)
  found <- Map(
    function(id, dataset) {
      compare_again(read_batches(run$tasks[[id]]$folder), again[[id]], dataset)
    },
    names(last),
    last
  )
  tell_compared(run, found, last)
}

## NA: there is none
last_good_dataset <- function(task) {
  good <- task$datasets$dataset[is.na(task$datasets$error)]
  if (length(good) > 0) max(good) else NA_real_
}

## What each task gives for its dataset now, on the workers: a batch, or
## list(lost) with the reason when its worker stopped. `last`: the datasets, by
## the names of the tasks
run_again <- function(run, last) {
  start_pool(run)
  waiting <- lapply(names(last), function(id) {
    list(
      id = file.path(run$tasks[[id]]$folder, "again"),
      task = id,
      work = work_of(run, id, last[[id]])
    )
  })
  names(waiting) <- vapply(waiting, `[[`, "", "id")
  running <- list()
  again <- list()
  while (length(waiting) + length(running) > 0) {
    while (length(waiting) > 0 && length(running) < run$pool$size) {
      run$pool$start(waiting[[1]])
      running <- c(running, waiting[1])
      waiting <- waiting[-1]
    }
    run$busy <- length(running)
    back <- run$pool$next_back(seconds_per_write)
    if (!is.null(back)) {
      again[[running[[back$id]]$task]] <- back$result %||% back["lost"]
      running[[back$id]] <- NULL
    }
    check_locks(run$locks) # so that no other run takes over meanwhile
    report_progress(run)
  }
  run$busy <- 0
  again
}


## ---- Comparing --------------------------------------------------------------

## list(measured, other, lost): in words what changed in what decides when a
## task stops, the names of the other columns that changed, and why it could not
## be run. Each NULL when there is nothing. `batches`: all that is saved of the
## task. `again`: from run_again()
compare_again <- function(batches, again, dataset) {
  if (!is.null(again$lost)) {
    return(list(lost = again$lost))
  }
  error <- again$datasets$error
  if (!is.na(error)) {
    return(list(measured = paste("it fails now:", sub("\n.*", "", error))))
  }
  has_it <- function(batch) {
    any(batch$datasets$dataset == dataset & is.na(batch$datasets$error))
  }
  batch <- Filter(has_it, batches)[[1]]
  before <- as_compared(batch$results, dataset)
  now <- as_compared(again$results, dataset)
  if (nrow(before) != nrow(now)) {
    return(list(
      measured = sprintf("it had %d rows, and now %d", nrow(before), nrow(now))
    ))
  }
  columns <- union(names(before), names(now))
  changed <- Filter(
    function(name) !isTRUE(all.equal(before[[name]], now[[name]])),
    columns
  )
  measured <- intersect(changed, union(batch$measured, again$measured))
  other <- setdiff(changed, measured)
  list(
    measured = if (length(measured) > 0) {
      in_numbers(measured[1], before[[measured[1]]], now[[measured[1]]])
    },
    other = if (length(other) > 0) other
  )
}

## The rows of one dataset. In a batch the others can have given it empty
## columns, and made text of a factor
as_compared <- function(results, dataset) {
  results <- as.data.frame(dplyr::bind_rows(results))
  if (nrow(results) == 0) {
    return(results)
  }
  results <- results[results$dataset == dataset, , drop = FALSE]
  results[] <- lapply(results, function(column) {
    if (is.factor(column)) as.character(column) else column
  })
  results[!vapply(results, function(column) all(is.na(column)), NA)]
}

## The first number that changed: "`mean` was 1.25 and is now 1.31"
in_numbers <- function(name, before, now) {
  if (is.null(before) || is.null(now)) {
    return(sprintf(
      "`%s` is %s",
      name,
      if (is.null(now)) "empty now" else "new"
    ))
  }
  same <- mapply(function(a, b) isTRUE(all.equal(a, b)), before, now)
  first <- which(!same)[1]
  if (is.na(first) || is.list(before) || is.list(now)) {
    return(sprintf("`%s` is different", name))
  }
  shown <- function(x) format(x[[first]], digits = 7)
  sprintf("`%s` was %s and is now %s", name, shown(before), shown(now))
}

## Always says how it went. A warning normally waits until the run is over, and
## that can take days: so this one is shown at once
tell_compared <- function(run, found, last) {
  changed <- Filter(function(one) !is.null(one$measured), found)
  lost <- Filter(function(one) !is.null(one$lost), found)
  # a task counts as the same when it is with every method
  not_same <- run$tasks[c(names(changed), names(lost))]
  same <- count_rows(run$tasks[names(found)]) - count_rows(not_same)
  if (same > 0) {
    other <- unique(unlist(lapply(found, `[[`, "other")))
    cli::cli_inform(c(
      v = "The same results as before for {same} task{?s}.",
      i = if (length(other) > 0) {
        "In `other` this was different: {.code {other}}. That is fine for something like a time."
      }
    ))
  }
  if (length(changed) + length(lost) == 0) {
    return(invisible())
  }
  say <- function(some, part) {
    sprintf(
      "%s, dataset %.0f: %s",
      names(some),
      last[names(some)],
      vapply(some, `[[`, "", part)
    )
  }
  lines <- c(say(changed, "measured"), say(lost, "lost"))
  most <- 10
  more <- if (length(lines) > most) {
    sprintf("and %d more", length(lines) - most)
  }
  lines <- as_plain_text(c(utils::head(lines, most), more))
  withr::local_options(warn = 1)
  cli::cli_warn(c(
    if (length(changed) > 0) {
      "{count_rows(run$tasks[names(changed)])} task{?s} {?does/do} not give the same results as before:"
    } else {
      "The last saved dataset of {count_rows(run$tasks[names(lost)])} task{?s} could not be run again:"
    },
    stats::setNames(lines, rep("*", length(lines))),
    i = "The run goes on, and new datasets come next to the saved ones. If they do not belong together, stop it and find out what changed, such as a data file or a program outside R. Another kind of processor can give small differences too."
  ))
}
