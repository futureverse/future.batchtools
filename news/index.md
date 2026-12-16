# Changelog

## Version (development version)

### Significant Changes

- **future** is now imported, not attached, when **future.batchtools**
  is loaded. Code that relied on
  [`library(future.batchtools)`](https://future.batchtools.futureverse.org)
  also attaching **future**, e.g. to call
  [`plan()`](https://future.futureverse.org/reference/plan.html) or
  [`future()`](https://future.futureverse.org/reference/future.html)
  unqualified, now needs
  [`library(future)`](https://future.futureverse.org) or `future::`
  prefixes.

### Bug Fixes

- [`result()`](https://future.futureverse.org/reference/result.html) on
  a canceled `batchtools` future whose worker still produced a
  `FutureResult` (e.g. `cancel(f, interrupt = FALSE)` or after already
  collecting the result) returned the `FutureResult` instead of
  signaling a `FutureCanceledError`.

- `batchtools_bash` failed when the job script or log file path
  contained spaces (e.g. via working directory or `future.cache.path`).

- The built-in LSF and OpenLava job-script templates formatted resource
  declarations as `#BSUB -<key>=<value>` instead of
  `#BSUB -<key> <value>`.

- Unloading the **future.batchtools** package failed to remove the
  now-empty session cache directory (e.g. `.future/<session>/`).

- [`BatchtoolsBashFutureBackend()`](https://future.batchtools.futureverse.org/reference/BatchtoolsFutureBackend.md)
  (used by `plan(batchtools_bash)`) dropped its `fs.latency` argument,
  causing it to default to `65.0` instead of `0.0` and to ignore
  user-supplied `fs.latency` values.

- Deleting (or garbage collecting) an uncollected `BatchtoolsFuture`
  that had failed, expired, or been canceled aborted inside
  [`result()`](https://future.futureverse.org/reference/result.html)
  before unregistering the future from the backend and before cleaning
  up its **batchtools** registry folder (even with `delete = "always"`),
  leaking both the worker slot and the registry directory.

- In the built-in job-script templates, a non-zero exit status from
  `Rscript` running
  [`batchtools::doJobCollection()`](https://batchtools.mlr-org.com/reference/doJobCollection.html)
  triggered `set -e` and the `ERR` trap immediately, preventing the
  actual exit code from being relayed and skipping job summaries and
  `resources[["shutdown"]]`.

- The built-in job-script templates could produce Bash syntax errors or
  unquoted shell expressions when echoing `resources[["envs"]]` values
  or `resources[["asis"]]` directives containing single quotes or shell
  metacharacters.

- [`result()`](https://future.futureverse.org/reference/result.html) on
  a canceled and interrupted `BatchtoolsFuture` signaled a
  `FutureInterruptError` instead of a `FutureCanceledError`.

- When a **batchtools** job ended in status `"error"` (e.g. failing to
  load a package specified via `packages`),
  [`result()`](https://future.futureverse.org/reference/result.html)
  signaled a `BatchtoolsFutureError` without recording the error,
  updating the future’s state to `"failed"`, or unregistering the future
  from the backend. This left the future stuck in state `"running"`,
  occupying a worker slot and causing subsequent launches to fail with
  `Cannot reset a running future`.

## Version 0.32.0

CRAN release: 2026-11-22

### New Features

- The built-in job templates now report on the number of packages
  installed in each of the R package libraries, e.g.
  `'/opt/R/4.5.1/lib64/R/library' [n=16]`, when resource `details` is
  TRUE. Since this can be slow for large package libraries on slow file
  systems, only the library paths are reported otherwise.

### Miscellaneous

- When all workers are occupied, the waiting for a free worker now uses
  the `future.wait.timeout`, `future.wait.interval`, and
  `future.wait.alpha` settings recorded by the backend when it was
  created, instead of querying the R options each time. This is
  consistent with how the backend waits for results. As a result, the
  initial polling interval defaults to 0.01 seconds instead of 0.2
  seconds.

### Bug Fixes

- [`listFutures()`](https://future.futureverse.org/reference/FutureBackend-class.html)
  did not list the active futures of the backend.

- A batchtools future could get state `"finished"` before its result had
  been collected.

- If a job fails to submit, **batchtools** resubmits after a wait.
  Resubmits would ignore the `resources` specifications.

- `plan(future.batchtools::batchtools_custom, cluster.functions = cf)`
  would produce a warning on “Detected 1 unknown future arguments:
  ‘cluster.functions’”, unless **future.batchtools** was attached. The
  same happened for arguments `conf.file`, `registry`, `resources`,
  `finalize`, and `workers`.

- Similarly,
  [`plan()`](https://future.futureverse.org/reference/plan.html) with
  arguments `finalize` or `registry` for any of the other batchtools
  backends, e.g.
  `plan(future.batchtools::batchtools_local, finalize = FALSE)`, would
  produce a warning on “Detected 1 unknown future arguments”, unless
  **future.batchtools** was attached.

- A `batchtools_bash` future whose job script failed was resubmitted
  over and over, e.g. when the built-in template detected an invalid
  `rscript` resource. Now it gives a `FutureLaunchError` with the exit
  status and the last lines of the job output.

- Interrupting a batchtools future, e.g. via
  [`cancel()`](https://future.futureverse.org/reference/cancel.html),
  would mark it as interrupted also when **batchtools** did not find the
  job among the queued or running jobs and did not try to kill it. Now
  the state is changed only if the job was confirmed to be killed.

## Version 0.31.0

CRAN release: 2026-11-04

### New Features

- Progress updates by the **progressr** package, and
  `immediateCondition` conditions in general, are now relayed as soon as
  possible for all batchtools backend. They are relayed via the file
  system, specifically with the batchtools registry folder shared by the
  main R process and each worker.

- Add R option `future.batchtools.relay.immediate`, and environment
  variable `R_FUTURE_BATCHTOOLS_RELAY_IMMEDIATE`, to disable that
  immediate conditions are relayed as soon as possible.

- Job scripts generated from Bash templates are now validated with
  `bash -n` before they are submitted, so that a syntax error, e.g. in
  user-supplied `resources` fields such as `startup`, produces an
  immediate error instead of a failed job on the compute node.
  Validation can be disabled by setting R option
  `future.batchtools.script.validate` to FALSE.

### Bug Fixes

- Interrupting a batchtools future while it was being launched, could
  result in error
  `Error in if (is.na(jobid)) return("not submitted"): argument is of length zero`.

- Polling a batchtools future on a scheduler that reports job IDs with a
  host name suffix, e.g. Torque’s `1234.pbs-server`, failed with error
  “Unknown value of ‘batch.id’”. Such job IDs are now accepted.

- Launching a batchtools future with `workers = Inf` failed with error
  “‘is.finite(workers)’ is not TRUE”. An infinite number of workers is
  now supported, as
  [`nbrOfWorkers()`](https://future.futureverse.org/reference/nbrOfWorkers.html)
  already reported.

- Launching a batchtools future with a label that is not valid as a job
  name for the job scheduler, e.g. `label = "fz:2"` with SGE, which does
  not allow colons, would fail with an error from the scheduler. The
  label is now turned into a valid job name at submission.

- `tweak(batchtools_<hpc>, registry = ...)` for the LSF, OpenLava, SGE,
  Slurm, and Torque backends ignored argument `registry` with a warning
  on “unknown future arguments”.

## Version 0.30.0

CRAN release: 2026-10-18

### Significant Changes

- Update the license to LGPL (\>= 3) and clarify that the majority of
  the source code, with the exception of two files, are dual licensed
  under Apache License (\>= 2).

### New Features

- Added
  [`find_template_file()`](https://future.batchtools.futureverse.org/reference/find_template_file.md)
  and
  [`render_template()`](https://future.batchtools.futureverse.org/reference/render_template.md)
  for locating and previewing a batchtools job-script template, e.g. to
  inspect exactly how `resources` expand into scheduler directives
  without submitting a real job.

### Bug Fixes

- For `batchtools_slurm`, the `sacct` fallback to query job statuses
  when not showing up in `squeue` never happened due to a thinko.

- [`batchtools_multicore()`](https://future.batchtools.futureverse.org/reference/batchtools_multicore.md)
  ignored argument ‘delete’.

- [`batchtools_bash()`](https://future.batchtools.futureverse.org/reference/batchtools_bash.md)
  ignored ‘resources’ field ‘runtime’.

- Argument ‘delete’ for BatchtoolsFutureBackend() used the wrong R
  option as the default.

- The deletion of batchtools futures silently did not produce an error
  if it failed to remove the registry folder.

- Waiting for an available worker with a timeout greater than 60 seconds
  could take much longer than that.

## Version 0.22.0

CRAN release: 2026-04-24

### Significant Changes

- Package no longer attaches **parallelly** - it only imports it.

## Version 0.21.0

CRAN release: 2025-09-21

### Significant Changes

- [`batchtools_slurm()`](https://future.batchtools.futureverse.org/reference/batchtools_slurm.md)
  now uses
  [`makeClusterFunctionsSlurm2()`](https://future.batchtools.futureverse.org/reference/makeClusterFunctionsSlurm2.md).

### New Features

- Add support for controlling the ‘Rscript’ call in the built-in job
  script templates. This can be done via fields `rscript` and
  `rscript_args` of the `resources` argument.

- Add support for setting environment variables in the built-in job
  script templates. This can be done via field `envs` of the `resources`
  argument.

- The built-in job script templates assert that the `Rscript` launcher
  is found, and if not, they give an informative error message
  suggesting to declare environment modules, via the `resources`
  argument, that should be loaded by the job script.

- Add
  [`makeClusterFunctionsSlurm2()`](https://future.batchtools.futureverse.org/reference/makeClusterFunctionsSlurm2.md),
  which patches
  [`batchtools::makeClusterFunctionsSlurm()`](https://batchtools.mlr-org.com/reference/makeClusterFunctionsSlurm.html).
  Firstly, it patches the `listJobsQueued()` cluster function such that
  it falls back to querying Slurm’s account database (`sacct`), if the
  future was *not* found in the Slurm job queue (`squeue`), which might
  be the case when Slurm provisions a job that was just submitted to the
  scheduler. Secondly, it patches the `submitJob()` cluster function
  such that the system call to `sbatch` captures stderr separately from
  stdout, which prevents auxiliary INFO messages from `sbatch` to
  corrupt the output to be parsed.

### Documentation

- Add example on how to configure
  [`batchtools_slurm()`](https://future.batchtools.futureverse.org/reference/batchtools_slurm.md)
  to run R within a Linux container.

### Bug Fixes

- [`batchtools_slurm()`](https://future.batchtools.futureverse.org/reference/batchtools_slurm.md)
  would produce “Future of class BatchtoolsSlurmFuture expired, which
  indicates that it crashed or was killed” errors on some Slurm
  clusters. We believe this happened because a recently submitted future
  job would not immediately show up on the job queue, which caused
  **future.batchtools** to incorrectly conclude that the job had already
  finished, but without producing any results.
  [`batchtools_slurm()`](https://future.batchtools.futureverse.org/reference/batchtools_slurm.md)
  now uses the new
  [`makeClusterFunctionsSlurm2()`](https://future.batchtools.futureverse.org/reference/makeClusterFunctionsSlurm2.md),
  which does a better job inferring whether a job is queued or not.

## Version 0.20.0

CRAN release: 2025-08-25

### Significant Changes

- **future.batchtools** now implements the FutureBackend API introduced
  in **future** 1.40.0 (2025-04-10).

### New Features

- Most types of batchtools future can now be interrupted, including
  `batchtools_multicore` and all job-scheduler backends, e.g.
  `batchtools_sge` and `batchtools_slurm`.

- Canceling batchtools futures will now interrupt them by default, if
  the backend supports it.

- Calling [`plan()`](https://future.futureverse.org/reference/plan.html)
  on `batchtools_sge` and `batchtools_slurm` reports on the version of
  the scheduler.

- Printing a batchtools future will show logged output.

- Built-in job-script templates:

  - Tidy up built-in template job scripts for Bash, SGE, Slurm and
    Torque/PBS.

  - Add built-in template job scripts for LSF and OpenLava.

  - All built-in template job scripts support “as-is” resource
    specifications via character vector `resources[["asis"]]`.

  - All built-in template job scripts support “environment module”
    resource specifications via character vector
    `resources[["modules"]]`. When specified, corresponding
    `module load <name>` entries are injected to the generated job
    script.

  - All built-in template job scripts support “startup” and “shutdown”
    code resource specifications via character vectors
    `resources[["startup"]]` and `resources[["shutdown"]]`. When
    specified, corresponding lines are injected in the generated job
    script at the beginning and end, respectively.

  - All built-in template job scripts support a “details” resource
    specification via logical scalar `resources[["details"]]`. If TRUE,
    scheduler job details are outputted to the log files at the
    beginning and job summaries at the end.

  - All built-in template job scripts, which are written in Bash, error
    and exit early, by setting more strict Bash options. This should
    help with any troubleshooting, especially when getting started.

- Batchtools future backends gained argument `delete` for controlling if
  and when batchtools futures should be deleted from the file system.
  Supported values are `"on-success"`, `"never"` and `"always"`. The
  default value can be set via R option `future.batchtools.delete`.

### Documentation

- Add explicit **batchtools** arguments `scheduler.latency` and
  `fs.latency` to batchtools backends, where applicable.

- Add `timeout <runtime> ...` to the default `batchtools_bash` template
  script to illustrate how to control this runtime via the backend
  `resources` argument.

### Bug Fixes

- Calling
  [`value()`](https://future.futureverse.org/reference/value.html) on a
  terminated batchtools job could take a very long time before it
  returned with an error. This was because it read logged output to be
  part of the error message. When there was no output file,
  **batchtools** would wait for the file up to `fs.latency` seconds
  (default 65 seconds) to give job schedulers and any global file system
  time to write output to file. Now **future.batchtools** will no longer
  wait for such files and only read their content if they exist when
  checked.

### Deprecated and Defunct

- R option `future.delete` is deprecated. Please use new R option
  `future.batchtools.delete` instead. For backward compatibility
  reasons, R option `future.delete` sets option
  `future.batchtools.delete` when the package is loaded, if the latter
  is not already set. If `future.delete` is FALSE, then
  `future.batchtools.delete` is set to `"never"`. If `future.delete` is
  TRUE, then `future.batchtools.delete` is set to `"on-success"`.

## Version 0.12.2

CRAN release: 2025-06-06

### Bug Fixes

- Attempts to cancel batchtools futures via
  [`cancel()`](https://future.futureverse.org/reference/cancel.html)
  would result in “Interruption of futures requires a backend
  implementing the FutureBackend API”. Until this package implements the
  new FutureBackend API of future (\>= 1.40.0), any calls to
  [`cancel()`](https://future.futureverse.org/reference/cancel.html)
  will be silently ignored.

## Version 0.12.1

CRAN release: 2023-12-20

### Bug Fixes

- `plan(future.batchtools::batchtools_multicore)` did not support
  `workers` argument being a function.

## Version 0.12.0

CRAN release: 2023-02-24

### New Features

- Improved performance of batchtools futures by avoiding re-checking the
  **batchtools** status if the **batchtools** job has already been
  observed to be resolved. Checking the **batchtools** status is fairly
  expensive, especially since each status check queries a set of files
  on the file system.

- Improved performance of batchtools futures by making the removal of
  the **batchtools** registry about 10-15 times faster.

### Bug Fixes

- [`run()`](https://future.futureverse.org/reference/run.html) for
  `BatchtoolsFuture` would update the RNG state, if the future would
  attach packages.

## Version 0.11.0

CRAN release: 2022-12-14

### Significant Changes

- `R_FUTURE_BATCHTOOLS_*` environment variables are now only read when
  the **future.batchtools** package is loaded, where they set the
  corresponding `future.batchtools*` option. This is in line with how
  all packages in the Futureverse work.

- Add
  [`nbrOfFreeWorkers()`](https://future.futureverse.org/reference/nbrOfWorkers.html)
  for batchtools futures.

### New Features

- It is now possible to tweak arguments used by an underlying
  `batchtools::makeClusterFunctionsNnn()` function for some of the
  `batchtools_nnn` backends, e.g.
  `plan(future.batchtools::batchtools_slurm, scheduler.latency = 60)`.

- `plan(future.batchtools::batchtools_multicore, workers = I(1))`
  overrides the fallback to `batchtools_local` and forces a single
  `batchtools_multicore` worker.

- [`print()`](https://rdrr.io/r/base/print.html) for BatchtoolsFuture
  now reports on the batchtools configuration file (an R script) and the
  batchtools job template file (a shell script) with info on location,
  file size, and number of lines, if they exist.

- [`run()`](https://future.futureverse.org/reference/run.html) for
  BatchtoolsFuture now produces an informative BatchtoolsFutureError in
  case
  [`batchtools::submitJobs()`](https://batchtools.mlr-org.com/reference/submitJobs.html)
  fails, for instance, due to invalid job-scheduler resource
  specifications.

- Add BatchtoolsFuture subclasses; abstract BatchtoolsUniprocessFuture,
  abstract BatchtoolsMultiprocessFuture, BatchtoolsInteractiveFuture,
  BatchtoolsLocalFuture, BatchtoolsMulticoreFuture, BatchtoolsLsfFuture,
  BatchtoolsOpenLavaFuture, BatchtoolsSGEFuture, BatchtoolsSlurmFuture,
  BatchtoolsTorqueFuture, and BatchtoolsCustomFuture.

- Add `batchtools_bash` and BatchtoolsBashFuture to illustrate how to
  create a basic `batchtools_custom` future based on a **batchtools**
  template file `bash.tmpl` part of the package.

- Add `batchtools_ssh` and BatchtoolsSSHFuture for creating batchtools
  futures based on **batchtools** SSH workers created by
  [`batchtools::makeClusterFunctionsSSH()`](https://batchtools.mlr-org.com/reference/makeClusterFunctionsSSH.html).

- Add example template files for SGE and Slurm.

### Miscellaneous

- [`result()`](https://future.futureverse.org/reference/result.html) for
  HPC batchtools backends would use a timeout of `fs.latency` seconds
  (as set for the cluster functions) when trying to collect the logged
  output. However, since it has already collected the results, the log
  file should be available already and there would be no need to have to
  wait for the log file to appear. Because of this, we temporarily set
  `fs.latency = 1.0` (second) timeout for trying to find the log file.
  This makes a big difference in case the template used a
  `--output=<path>` location other than `--output=<%= log.file %>`. In
  such cases, the log file would not be found, requiring a full timeout
  to complete.

### Bug Fixes

- Using `plan(future.batchtools::batchtools_nnn, finalize = FALSE)`
  would give a warning on
  `Detected 1 unknown future arguments: 'finalize'`.

- Template files in
  `system.file(package = "future.batchtools", "templates")` were not
  found.

- [`run()`](https://future.futureverse.org/reference/run.html),
  [`resolved()`](https://future.futureverse.org/reference/resolved.html),
  and [`result()`](https://future.futureverse.org/reference/result.html)
  for `BatchtoolsFuture` would update the RNG state.

## Version 0.10.0

CRAN release: 2021-01-04

### Significant Changes

- Lazy batchtools futures only create the internal **batchtools**
  registry when the future is launched.

- Removed S3 generic functions `await()`, `finished()`, and `status()`,
  which were functions that were used for internal purposes.

### Documentation

- Document option `future.delete` and clarify option `future.cache.path`
  in
  [`help("future.batchtools.options")`](https://future.batchtools.futureverse.org/reference/zzz-future.batchtools.options.md).

### Bug Fixes

- If [`run()`](https://future.futureverse.org/reference/run.html) was
  called twice for a BatchtoolsFuture, it would not produce a
  FutureError but only a regular non-classed error.

### Deprecated and Defunct

- Removed S3 generic functions `await()`, `finished()`, and `status()`,
  which were functions that were used for internal purposes.

## Version 0.9.0

CRAN release: 2020-04-14

### Significant Changes

- The default number of workers on HPC environments is now 100. To
  revert to the previous default of +Inf, see below news entry.

### New Features

- It is now possible to configure the default number of workers on the
  job queue of an HPC scheduler via either R option
  `future.batchtools.workers` or environment variable
  `R_FUTURE_BATCHTOOLS_WORKERS`.

- It is now possible to configure the **batchtools** registries that are
  used by batchtools futures via new argument `registry` to
  [`plan()`](https://future.futureverse.org/reference/plan.html). This
  argument should be a named list of parameters recognized by the
  **batchtools** package,
  e.g. `plan(future.batchtools::batchtools_sge, registry = list(...))`.
  For notable example, see below news entries.

- The default working directory for batchtools futures is the current
  working directory of R *when* the batchtools future is created. This
  corresponds to specifying
  `plan(future.batchtools::batchtools_nnn, registry = list(work.dir = NULL)`.
  Sometimes it is useful to use a explicit working directory that is
  guaranteed to be available on all workers on a shared file system,
  e.g. `plan(future.batchtools::batchtools_nnn, registry = list(work.dir = "~"))`.

- It is possible to control if and how **batchtools** should use file
  compression for exported globals and results by specifying
  **batchtools** registry parameter `compress`. For example, to turn off
  file compression, use
  `plan(future.batchtools::batchtools_nnn, registry = list(compress = FALSE))`.

- The default location of the `.future` folder can be controlled by R
  option `future.cache.path` or environment variable
  `R_FUTURE_CACHE_PATH`.

- [`batchtools_custom()`](https://future.batchtools.futureverse.org/reference/BatchtoolsFutureBackend.md)
  and BatchtoolsFuture gained argument `conf.file`. Using
  `plan(future.batchtools::batchtools_custom)` will now use any
  **batchtools** configuration file (an R script) found on the
  [`batchtools::findConfFile()`](https://batchtools.mlr-org.com/reference/findConfFile.html)
  search path.

### Documentation

- Add
  [`help("future.batchtools.options")`](https://future.batchtools.futureverse.org/reference/zzz-future.batchtools.options.md)
  which descriptions R options and environment variables used
  specifically by the **future.batchtools** package.

## Version 0.8.1

CRAN release: 2019-10-01

### Bug Fixes

- [`print()`](https://rdrr.io/r/base/print.html) for BatchtoolsFuture
  would produce an error if the underlying **batchtools** Registry was
  incomplete.

## Version 0.8.0

CRAN release: 2019-05-05

### New Features

- Setting option `future.delete` to FALSE will now prevent removal of
  the **batchtools** registry folders.

- When a **batchtools** job expires, for instance when the scheduler
  terminates it because the job was running out of its allocated
  resources, then a BatchtoolsFutureError is produced which by default
  outputs the tail of the output logged by **batchtools**. The default
  number of lines displayed from the end is now increased from six to
  48 - a number which now can be set via option
  `future.batchtools.expiration.tail`.

- Now a more informative error message is produced if a **batchtools**
  `*.tmpl` template file was not found.

- Debug messages are now prepended with a timestamp.

### Bug Fixes

- Argument `workers` could not be a function.

- Argument `workers` of type character was silently accepted and
  effectively interpreted as `workers = length(workers)`.

## Version 0.7.2

CRAN release: 2019-01-04

### Documentation

- Add a simple `example(future_custom)`.

### Fixes

- Made internal code agile to upcoming changes in the **future** package
  on how a captured error is represented.

### Software Quality

- FYI: Every release is tested against one Torque/PBS and one SGE
  scheduler.

### Bug Fixes

- [`resolve()`](https://future.futureverse.org/reference/resolve.html)
  on a lazy batchtools future would stall and never return.

## Version 0.7.1

CRAN release: 2018-07-18

### New Features

- The `batchtools_*` backends support the handling of the standard
  output as implemented in **future** (\>= 1.9.0).

### Bug Fixes

- A bug was introduced in **future.batchtools** 0.7.0 that could result
  in
  `Error in readLog(id, reg = reg) : Log file for job with id 1 not available"`
  when using one of the batchtools backends. It occurred when the value
  was queried. It was observed using `batchtools_torque` but not when
  using `batchtools_local`. This bug was missed because the 0.7.0
  release was not tested on an TORQUE/PBS HPC scheduler as it should
  have.

## Version 0.7.0

CRAN release: 2018-05-04

### New Features

- Argument `workers` of future strategies may now also be a function,
  which is called without argument when the future strategy is set up
  and used as-is. For instance,
  `plan(future.callr::callr, workers = halfCores)` where
  `halfCores <- function() { max(1, round(availableCores() / 2)) }` will
  use half of the number of available cores. This is useful when using
  nested future strategies with remote machines.

### Code Refactoring

- Preparing for futures to gather a richer set of results from
  batchtools backends.

## Version 0.6.0

CRAN release: 2017-09-11

### New Features

- If the built-in attempts of **batchtools** for finding a default
  template file fails, then
  `system("templates", package = "future.batchtools")` is searched for
  template files as well. Currently, there exists a `torque.tmpl` file.

- A job’s name in the scheduler is now set as the future’s label
  (requires **batchtools** 0.9.4 or newer). If no label is specified,
  the default job name is controlled by **batchtools**.

- The period between each poll of the scheduler to check whether a
  future (job) is finished or not now increases geometrically as a
  function of number of polls. This lowers the load on the scheduler for
  long-running jobs.

- The error message for expired batchtools futures now includes the last
  few lines of the logged output, which sometimes includes clues on why
  the future expired. For instance, if a TORQUE/PBS job use more than
  the allocated amount of memory it might be terminated by the scheduler
  leaving the message
  `PBS: job killed: vmem 1234000 exceeded limit 1048576` in the output.

- [`print()`](https://rdrr.io/r/base/print.html) for BatchtoolsFuture
  returns the object invisibly.

### Bug Fixes

- Calling `future_lapply()` with functions containing globals part of
  non-default packages would when using batchtools futures give an error
  complaining that the global is missing. This was due to updates in
  **future** (\>= 1.4.0) that broke this package.

- [`loggedOutput()`](https://future.batchtools.futureverse.org/reference/loggedOutput.md)
  for BatchtoolsFuture would always return NULL unless an error had
  occurred.

## Version 0.5.0

CRAN release: 2017-06-03

## Version 0.4.0

### New Features

- Added
  [`batchtools_custom()`](https://future.batchtools.futureverse.org/reference/BatchtoolsFutureBackend.md)
  for specifying batchtools futures using any type of batchtools cluster
  functions.

- `batchtools_template(pathname = NULL, type = <type>)` now relies on
  the **batchtools** package for locating the `<type>` template file.

- [`nbrOfWorkers()`](https://future.futureverse.org/reference/nbrOfWorkers.html)
  for batchtools futures now defaults to +Inf unless the evaluator’s
  `workers` or `cluster.functions` specify something else.

- Renamed argument `pathname` to `template` for `batchtools_<tmpl>()`
  functions.

### Bug Fixes

- Under `plan(future.batchtools::batchtools_nnn)`, when being created
  futures would produce an error on
  `all(is.finite(workers)) is not TRUE` due to an outdated sanity check.

### Software Quality

- TESTS: Added test of `future_lapply()` for batchtools backends.

- TESTS: Added optional tests for `batchtools_*` HPC schedulers listed
  in environment variable `R_FUTURE_TESTS_STRATEGIES`.

### Code Refactoring

- CLEANUP: Package no longer depends on **R.utils**.

## Version 0.3.0

### New Features

- The number of jobs one can add to the queues of HPC schedulers is in
  principle unlimited, which is why the number of available workers for
  such `batchtools_*` backends is reported as +Inf. However, as the
  number of workers is used by `future_lapply()` to decide how many
  futures should be used to best partition the elements, this means that
  `future_lapply()` will always use one future per element. Because of
  this, it is now possible to specify
  `plan(future.batchtools::batchtools_nnn, workers = n)` where `n` is
  the target number of workers.

## Version 0.2.0

### Globals

- **batchtools** (\>= 0.9.2) now supports exporting objects with any
  type of names (previously only possible if they mapped to strictly
  valid filenames). This allowed me to avoid lots of internal workaround
  code encoding and decoding globals.

## Version 0.1.0
