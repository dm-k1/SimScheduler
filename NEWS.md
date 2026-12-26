# SimScheduler (development version)

* First version, moved out of the flatcor simulation studies.
* A plan names two functions, `generate` and `analyse`, and a list of `methods` that each run on
  a worker of their own with the same data.
* A target function says how precise the results are and how many datasets they need. It can
  use `datasets_needed()`.
* `dry_run()` tries whole studies in seconds, with quick stand-ins for their slow functions.
