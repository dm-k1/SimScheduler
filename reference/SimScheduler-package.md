# SimScheduler: Run Simulation Studies Until They Are Precise Enough

Runs the simulation studies you describe in a table (what to run, and
how precise is enough) and an R file (how to make and analyse one
dataset). Each task gets more datasets until its measured precision,
such as a Monte Carlo standard error, reaches its own target. Batches
run on parallel workers and are saved, so a run can be interrupted and
goes on where it was. A run stops when the code has changed since the
saved results were made, and any single dataset can be made again.

## See also

Useful links:

- <https://github.com/dm-k1/SimScheduler>

- <https://dm-k1.github.io/SimScheduler/>

- Report bugs at <https://github.com/dm-k1/SimScheduler/issues>

## Author

**Maintainer**: D.M. Kloppenburg <dm.kloppenburg@outlook.com>

Authors:

- D.M. Kloppenburg <dm.kloppenburg@outlook.com>
