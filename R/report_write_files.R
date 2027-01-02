## =====================================================================
##  The files in progress/ that say how far a run is. A run writes them for each
##  of its studies, and never reads them. watch_progress() only reads them
##
##    <study>.csv   the progress table, with what its tasks do now
##    <study>.dcf   the whole run: the same for all its studies
##    <study>.log   what happened to its tasks in this run, a line for each
##
##  Times are in UTC: who watches can be on another computer
## =====================================================================

progress_of <- function(run) {
  status <- run$status[vapply(run$tasks, `[[`, "", "group")]
  per_task <- function(value, type) unname(vapply(run$tasks, value, type))
  data.frame(
    study = per_task(function(task) task$study, ""),
    setting = per_task(function(task) task$name, ""),
    method = per_task(
      function(task) {
        if (is.na(task$row$methods)) NA_character_ else task$arguments$method
      },
      ""
    ),
    group = per_task(function(task) sub("^[^/]*/", "", task$group), ""),
    precision_measure = per_task(
      function(task) task$row$precision_measure,
      ""
    ),
    status = unname(vapply(
      names(run$tasks),
      function(id) state_of(run, id),
      ""
    )),
    asked_for = per_task(function(task) task$wanted, 1),
    still_needed = per_task(
      function(task) as.integer(datasets_short(task, run$tasks)),
      1L
    ),
    failed = per_task(
      function(task) length(failed_so_far(task, run$tasks)),
      1L
    ),
    warned = per_task(function(task) sum(!is.na(task$datasets$warning)), 1L),
    precision = unname(vapply(
      status,
      function(one) as.numeric(one$precision %||% NA),
      1
    )),
    target = unname(vapply(
      status,
      function(one) as.numeric(one$target %||% NA),
      1
    )),
    seconds_per_dataset = per_task(seconds_per_dataset, 1),
    core_hours = per_task(
      function(task) in_hours(run, sum(task$datasets$seconds)),
      1
    ),
    core_hours_left = unname(hours_expected(run))
  )
}

## What each task does now, for who watches. `to_run`: the datasets that this
## run still runs, so for an estimate not those of the full run
tasks_now <- function(run) {
  ids <- names(run$tasks)
  batches <- split(
    unname(run$running),
    factor(vapply(run$running, `[[`, "", "task"), ids)
  )
  data.frame(
    to_run = unname(datasets_to_run(run)),
    batch = unname(vapply(run$tasks, function(task) as.numeric(task$batch), 1)),
    batches_back = unname(vapply(
      ids,
      function(id) {
        length(run$tasks[[id]]$batches) + (run$back[[id]]$count %||% 0)
      },
      1
    )),
    last_back = in_utc(lapply(ids, function(id) run$back[[id]]$at)),
    batches_running = unname(lengths(batches)),
    # of the batch that runs longest
    running_since = in_utc(lapply(batches, function(some) {
      if (length(some) > 0) do.call(min, lapply(some, `[[`, "started"))
    }))
  )
}

## Times as text, NA for NULL
in_utc <- function(times) {
  unname(vapply(
    times,
    function(time) {
      if (is.null(time)) {
        return(NA_character_)
      }
      format(time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    },
    ""
  ))
}

log_file <- function(opened) sub("[.]csv$", ".log", opened$progress_file)
run_file <- function(opened) sub("[.]csv$", ".dcf", opened$progress_file)

write_progress <- function(run) {
  progress <- cbind(progress_of(run), tasks_now(run))
  write_events(run)
  for (opened in run$studies) {
    write_if_possible(opened$progress_file, function(partial) {
      utils::write.csv(
        progress[progress$study == opened$name, ],
        partial,
        row.names = FALSE
      )
    })
  }
  write_run(run)
}

## The run as a whole
write_run <- function(run) {
  left <- if (!run$state %in% c("starting", "stopped")) time_left(run)
  about <- list(
    run = run$id,
    mode = run$settings$mode,
    state = run$state,
    started = in_utc(list(run$started)),
    updated = in_utc(list(Sys.time())),
    workers = run$settings$workers,
    busy = run$busy,
    core_hours = if (length(run$tasks) > 0) signif(hours_spent(run), 6),
    budget = run$settings$budget,
    not_timed = left$not_timed,
    seconds_left = left$seconds,
    at_least = left$at_least,
    not_measured = left$not_measured,
    seconds_after = left$after,
    after_at_least = left$after_at_least
  )
  about <- as.data.frame(Filter(Negate(is.null), about))
  for (opened in run$studies) {
    write_if_possible(run_file(opened), function(partial) {
      write.dcf(about, partial)
    })
  }
}

## Adds what happened since the last time. A run never stops for it
write_events <- function(run) {
  for (opened in run$studies) {
    events <- Filter(function(event) event$study == opened$name, run$events)
    lines <- vapply(events, as_line, "")
    if (length(lines) > 0) {
      tryCatch(
        suppressWarnings({
          dir.create(dirname(log_file(opened)), recursive = TRUE)
          cat(lines, file = log_file(opened), sep = "\n", append = TRUE)
        }),
        error = function(e) NULL
      )
    }
  }
  run$events <- list()
}

## Its text can have more lines, such as the message of an error
as_line <- function(event) {
  note <- trimws(gsub("[[:space:]]+", " ", event$note))
  enc2utf8(paste(
    in_utc(list(event$at)),
    event$kind,
    event$setting,
    if (is.na(event$count)) "" else sprintf("%.0f", event$count),
    note,
    sep = "\t"
  ))
}

## These files only inform, so a run never stops for them. On Windows a file
## cannot be replaced while someone reads it: the next time is a few seconds
## later
write_if_possible <- function(file, write) {
  tryCatch(
    suppressWarnings(write_whole(file, write)),
    error = function(e) NULL
  )
}
