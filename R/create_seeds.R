## =====================================================================
##  Which seeds does a batch need, and from which names? The queue makes them,
##  and a worker only uses them. All seeds of a study: see tool_make_seed.R
## =====================================================================

## Not one per batch, so the batch size does not change the results
dataset_seeds <- function(master_seed, study, task, datasets) {
  seeds_from("dataset", master_seed, study, task, datasets)
}

## `method`: NULL in a study without methods. Take it with [["method"]]: $method
## would also take an argument `method_x`
analysis_seeds <- function(dataset_seeds, method, datasets) {
  seeds_from("analysis", dataset_seeds, method %||% "", datasets)
}
