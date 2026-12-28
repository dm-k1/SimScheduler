## =====================================================================
##  The versions of R and the packages that a study started with, next to its results:
##  <project>/results/versions/<study>.txt
##
##  They are those that cached() saved in the task.rds of each task, when it started: a study can be
##  finished much later, with other versions. It is the session of the main process, so a package
##  that only the workers load is not in it
## =====================================================================

## `tasks`: those of the study. Tasks that were added later can have started with other versions
save_versions <- function(tasks, opened) {
  started <- lapply(tasks, function(task) cached::cached_info("task", task$folder))
  names(started) <- vapply(tasks, `[[`, "", "id")
  lines <- c(
    paste("The versions that the study", opened$name, "started with"),
    "",
    when_started(started),
    "A package is in the list when it was loaded at that moment, for at least one task.",
    "",
    versions_in_words(lapply(started, function(one) versions_of(one$session))),
    not_loaded_in_words(started),
    "",
    "A run stops when a package that the study's functions use directly gets another version.",
    "It does not stop for the packages that such a package uses."
  )
  write_whole(opened$versions_file, function(partial) writeLines(lines, partial))
}

when_started <- function(started) {
  times <- range(do.call(c, unname(lapply(started, `[[`, "computed"))))
  times <- unique(format(times, "%Y-%m-%d %H:%M"))
  if (length(times) == 1) {
    paste0("Saved when its tasks started, on ", times, ".")
  } else {
    paste0("Saved when each task started, between ", times[1], " and ", times[2], ".")
  }
}

## R, the system and the packages, by name. `session`: from sessionInfo()
versions_of <- function(session) {
  packages <- c(session$otherPkgs, session$loadedOnly)
  packages <- Filter(function(one) !identical(one$Priority, "base"), packages)
  versions <- vapply(packages, version_of, "")
  c(
    R = sub("^R version ", "", session$R.version$version.string),
    system = toString(c(session$running, session$platform)),
    versions[order(tolower(names(versions)))]
  )
}

## With the commit when it was installed from GitHub or R-universe: a version in development often
## keeps its number
version_of <- function(package) {
  commit <- package$RemoteSha %||% ""
  is_commit <- grepl("^[0-9a-f]{40}$", commit)
  paste0(package$Version, if (is_commit) paste0(" (commit ", substr(commit, 1, 7), ")"))
}

## `versions`: per task what versions_of() gives. First what is the same for all tasks, then the
## rest, with the tasks that have it
versions_in_words <- function(versions) {
  what <- unique(c("R", "system", unlist(lapply(versions, names))))
  found <- lapply(what, function(name) unique(stats::na.omit(vapply(versions, `[`, "", name))))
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
    c("", strsplit(these, "\n")[[1]], paste("  task", names(each)[each == these]))
  })
  c(lines, "", "Not the same for all tasks:", unlist(apart))
}

## cached() knows which packages the functions use with ::, also when they are loaded later. One
## that a function loads itself, with library(), nobody knows
not_loaded_in_words <- function(started) {
  used <- unlist(lapply(started, function(one) grep("^package ", one$parts, value = TRUE)))
  used <- unique(sub("^package ", "", used))
  loaded <- unlist(lapply(started, function(one) {
    session <- one$session
    c(session$basePkgs, names(session$otherPkgs), names(session$loadedOnly))
  }))
  missing <- sort(setdiff(used, loaded))
  c(
    if (length(missing) > 0) {
      c(
        "",
        paste("Used by the study, but not loaded yet, so without a version:", toString(missing))
      )
    },
    "",
    "Not known: packages that a function of the study loads itself, with library() inside it."
  )
}
