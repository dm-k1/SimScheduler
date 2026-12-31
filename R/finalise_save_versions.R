## =====================================================================
##  The versions of R and the packages that a study started with, next to its
##  results: <project>/results/versions/<study>.txt
##
##  They are those that cached() saved in the task.rds of each task, when it
##  started: a study can be finished much later, with other versions. It is the
##  session of the main process, so a package that only the workers load is not
##  in it
## =====================================================================

## `tasks`: those of the study. Tasks that were added later can have started
## with other versions
save_versions <- function(tasks, opened) {
  started <- lapply(tasks, function(task) {
    cached::cached_info("task", task$folder)
  })
  names(started) <- vapply(tasks, `[[`, "", "id")
  lines <- c(
    paste("The versions that the study", opened$name, "started with"),
    "",
    when_started(started),
    "The packages are those that were loaded at that moment, and those that the study's functions",
    "use with ::, for at least one task.",
    "",
    versions_in_words(lapply(started, versions_of)),
    "",
    "Not known: packages that a function of the study loads itself, with library() inside it.",
    "",
    "A run stops when a package that the study's functions use directly gets another version.",
    "It does not stop for the packages that such a package uses."
  )
  write_whole(opened$versions_file, function(partial) {
    writeLines(lines, partial)
  })
}

## The plan that was used, next to the versions: results without their targets
## say little, and those can change later
save_plan <- function(opened) {
  simulation <- opened$simulation
  stopping <- simulation$stopping
  plan <- plain_design(simulation$design)
  numbers <- if (is.null(stopping$measure)) {
    list(datasets_needed = stopping$target)
  } else {
    list(target = stopping$target, first_datasets = stopping$first)
  }
  numbers$batch <- stopping$batch
  for (name in names(numbers)) {
    plan[[name]] <- rep_len(numbers[[name]], nrow(plan))
  }
  plan <- add_settings(plan, simulation$smoke, simulation$drop_failed)
  write_whole(opened$plan_file, function(partial) {
    write_plan_file(plan, partial)
  })
}

when_started <- function(started) {
  times <- range(do.call(c, unname(lapply(started, `[[`, "computed"))))
  times <- unique(format(times, "%Y-%m-%d %H:%M"))
  if (length(times) == 1) {
    paste0("Saved when its tasks started, on ", times, ".")
  } else {
    paste0(
      "Saved when each task started, between ",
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
      paste("  task", names(each)[each == these])
    )
  })
  c(lines, "", "Not the same for all tasks:", unlist(apart))
}
