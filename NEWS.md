# SimScheduler (development version)

* First version, moved out of the flatcor simulation studies.
* A column `methods` in the plan runs the methods of a dataset on different workers.
* `dry_run()` tries whole studies in seconds, with quick stand-ins for their slow functions.
* A plan can name two functions, `generate` and `analyse`, with a function per method.
