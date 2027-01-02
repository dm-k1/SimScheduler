## =====================================================================
##  The receipt of a study that is done: how to run it again, what it took, and
##  the versions of R and the packages that it started with
##
##  <project>/results/receipts/
##    <study>.md     the receipt
##    <study>.csv    its plan, with the name of the study and its R file, also
##                   when these were only in the call
##
##  Everything in it is from what is saved, so a run of a study that was done
##  already writes the same.
##
##  The versions are those that cached() saved in the task.rds of each task, when
##  it started: a study can be finished much later, with other versions. It is the
##  session of the main process, so a package that only the workers load is not
##  in it
## =====================================================================

## The plan first: the call in the receipt needs it
save_receipt <- function(run, opened) {
  write_whole(opened$plan_file, function(partial) {
    write_plan_file(plan_of_receipt(opened), partial)
  })
  lines <- receipt_lines(run, opened)
  write_whole(opened$receipt_file, function(partial) {
    writeLines(enc2utf8(lines), partial, useBytes = TRUE)
  })
}

plan_of_receipt <- function(opened) {
  plan <- opened$simulation$plan
  plan <- plan[setdiff(names(plan), c("study", "rfile"))]
  plan_add_once(plan, list(study = opened$name, rfile = opened$given$rfile))
}

receipt_lines <- function(run, opened) {
  tasks <- run$tasks[names(opened$tasks)]
  started <- lapply(tasks, function(task) {
    cached::cached_info("task", task$folder)
  })
  names(started) <- vapply(tasks, `[[`, "", "id")
  rfile <- opened$given$rfile
  plan <- paste0("results/receipts/", basename(opened$plan_file))
  settings <- count_rows(tasks)
  c(
    paste("#", opened$name),
    "",
    sprintf(
      "Finished on %s. %d of %d settings done.",
      receipt_time(last_saved(tasks)),
      settings,
      settings
    ),
    "",
    "To run it again, from the project folder:",
    "",
    sprintf(
      "    simulation(%s, seed = %s)",
      encodeString(plan, quote = "\""),
      number_as_text(as.double(opened$seed))
    ),
    "",
    receipt_session(opened),
    paste("- Seed:", number_as_text(as.double(opened$seed))),
    paste0("- Plan: `", plan, "`"),
    if (!is.null(rfile)) paste0("- R file: `", rfile, "`"),
    receipt_datasets(tasks),
    paste("- Core hours:", receipt_hours(run, tasks)),
    receipt_extra(run$settings$stop_if_changed),
    receipt_ignored(started),
    "",
    "## Versions",
    "",
    when_started(started),
    "The packages are those that were loaded at that moment, and those that the study's functions",
    "use with `::`, for at least one setting.",
    "",
    "```",
    versions_in_words(lapply(started, versions_of)),
    "```",
    "",
    "Not known: packages that a function of the study loads itself, with `library()` inside it.",
    "",
    "A run stops when a package that the study's functions use directly gets another version.",
    "It does not stop for the packages that such a package uses."
  )
}

last_saved <- function(tasks) {
  max(file.mtime(batches_file(vapply(tasks, `[[`, "", "folder"))))
}

## In English on every computer
receipt_time <- function(time) {
  part <- function(what) as.integer(format(time, what))
  paste0(
    part("%d"),
    " ",
    month.name[part("%m")],
    " ",
    format(time, "%Y, %H:%M")
  )
}

## The call alone does not have these functions
receipt_session <- function(opened) {
  if (!is.null(opened$given$rfile)) {
    return(NULL)
  }
  nameless <- opened$simulation$names$nameless
  c(
    "The functions came from the R session, so this receipt is not enough to run it again: run the",
    "script that makes them first.",
    if (length(nameless) > 0) {
      paste0(
        "In the call ",
        paste0("`", nameless, "`", collapse = ", "),
        " had no name, so the plan does not have ",
        if (length(nameless) == 1) "it" else "them",
        " either: use the call in that script."
      )
    },
    ""
  )
}

## Those up to the last one that was needed, as in the results. The methods of a
## setting have the same datasets
receipt_datasets <- function(tasks) {
  each <- split(tasks, vapply(tasks, `[[`, "", "group"))
  ran <- sum(vapply(each, function(one) last_dataset(one[[1]], tasks), 1))
  failed <- sum(vapply(
    each,
    function(one) {
      length(unique(unlist(lapply(one, failed_so_far, tasks))))
    },
    1L
  ))
  methods <- length(each[[1]])
  sprintf(
    "- Datasets: %.0f, of which %d failed%s",
    ran,
    failed,
    if (is.na(tasks[[1]]$row$methods)) {
      ""
    } else {
      paste(", each with", methods, if (methods == 1) "method" else "methods")
    }
  )
}

receipt_hours <- function(run, tasks) {
  seconds <- vapply(tasks, function(task) sum(task$datasets$seconds), 1)
  hours <- in_hours(run, sum(seconds))
  if (hours < 0.01) {
    "less than 0.01"
  } else {
    format(signif(hours, 3), scientific = FALSE)
  }
}

## `extra`: `stop_if_changed` of simulation(). It is the same as with the saved
## batches: otherwise the run had stopped
receipt_extra <- function(extra) {
  if (is.null(extra)) {
    return(NULL)
  }
  values <- vapply(
    as.list(extra),
    function(value) {
      if (is.function(value) || is.environment(value)) {
        class(value)[1]
      } else {
        toString(format(value))
      }
    },
    ""
  )
  named <- nzchar(names(values) %||% rep("", length(values)))
  values[named] <- paste(names(values)[named], "=", values[named])
  paste("- It depends on `stop_if_changed`:", paste(values, collapse = ", "))
}

## The saved batches of these are of other code than there is now: see
## ignore_changes(). `started`: from cached_info(), by the name of the task
receipt_ignored <- function(started) {
  lines <- unlist(Map(
    function(id, info) {
      part <- info$kept$part
      part[part == "extra"] <- "stop_if_changed"
      sprintf(
        "  - ignored on %s: `%s`, in %s",
        vapply(info$kept$time, receipt_time, ""),
        part,
        id
      )
    },
    names(started),
    started
  ))
  if (length(lines) == 0) {
    return(NULL)
  }
  c(
    "- Some batches were made with other code than the study has now, so a new run can give other",
    "  results. These changes were named in `ignore_changed_code`:",
    unname(lines)
  )
}

when_started <- function(started) {
  times <- range(do.call(c, unname(lapply(started, `[[`, "computed"))))
  times <- unique(c(receipt_time(times[1]), receipt_time(times[2])))
  if (length(times) == 1) {
    paste0("Saved when its settings started, on ", times, ".")
  } else {
    paste0(
      "Saved when each setting started, between ",
      times[1],
      " and ",
      times[2],
      "."
    )
  }
}

## R, the system and the packages, by name. `info`: from cached_info(). Its
## session has what was loaded, and its versions what the code uses, also when
## that is loaded later
versions_of <- function(info) {
  session <- info$session
  loaded <- c(session$otherPkgs, session$loadedOnly)
  later <- setdiff(names(info$versions), c(session$basePkgs, names(loaded)))
  # the version, and sometimes a commit
  later <- strsplit(info$versions[later], " ")
  loaded <- Filter(function(one) !identical(one$Priority, "base"), loaded)
  versions <- c(
    vapply(
      loaded,
      function(one) version_in_words(one$Version, one$RemoteSha),
      ""
    ),
    vapply(later, function(one) version_in_words(one[1], one[2]), "")
  )
  c(
    R = sub("^R (version )?", "", session$R.version$version.string),
    system = toString(c(session$running, session$platform)),
    versions
  )
}

## 7.3-66 as 7.3.66, like packageVersion(), so that the same version is always
## written the same. With the commit when it was installed from GitHub or
## R-universe: a version in development often keeps its number
version_in_words <- function(version, commit = NULL) {
  is_commit <- grepl("^[0-9a-f]{40}$", commit %||% "")
  paste0(
    as.character(package_version(version)),
    if (is_commit) paste0(" (commit ", substr(commit, 1, 7), ")")
  )
}

## `versions`: per task what versions_of() gives. First what is the same for all
## tasks, then the rest, with the tasks that have it
versions_in_words <- function(versions) {
  packages <- setdiff(unlist(lapply(versions, names)), c("R", "system"))
  what <- c("R", "system", packages[order(tolower(packages))])
  found <- lapply(what, function(name) {
    unique(stats::na.omit(vapply(versions, `[`, "", name)))
  })
  same <- lengths(found) == 1
  lines <- paste(format(what[same]), unlist(found[same]))
  if (all(same)) {
    return(lines)
  }
  each <- vapply(
    versions,
    function(one) {
      one <- one[intersect(what[!same], names(one))]
      paste(names(one), one, collapse = "\n")
    },
    ""
  )
  apart <- lapply(unique(each), function(these) {
    c(
      "",
      strsplit(these, "\n")[[1]],
      paste("  setting", names(each)[each == these])
    )
  })
  c(lines, "", "Not the same for all settings:", unlist(apart))
}
