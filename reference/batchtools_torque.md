# A batchtools TORQUE backend resolves futures in parallel via a TORQUE/PBS job scheduler

A batchtools TORQUE backend resolves futures in parallel via a
TORQUE/PBS job scheduler

## Usage

``` r
batchtools_torque(
  ...,
  template = "torque",
  scheduler.latency = 1,
  fs.latency = 65,
  resources = list(),
  delete = getOption("future.batchtools.delete", "on-success"),
  workers = getOption("future.batchtools.workers", default = 100L),
  registry = list(),
  finalize = getOption("future.finalize", TRUE)
)
```

## Arguments

- template:

  (optional) Name of job-script template to be searched for by
  [`batchtools::findTemplateFile()`](https://batchtools.mlr-org.com/reference/findTemplateFile.html).
  If not found, it defaults to the `templates/torque.tmpl` part of this
  package (see below).

- scheduler.latency:

  \[`numeric(1)`\]\
  Time to sleep after important interactions with the scheduler to
  ensure a sane state. Currently only triggered after calling
  [`submitJobs`](https://batchtools.mlr-org.com/reference/submitJobs.html).

- fs.latency:

  \[`numeric(1)`\]\
  Expected maximum latency of the file system, in seconds. Set to a
  positive number for network file systems like NFS which enables more
  robust (but also more expensive) mechanisms to access files and
  directories. Usually safe to set to `0` to disable the heuristic, e.g.
  if you are working on a local file system.

- resources:

  (optional) A named list passed to the batchtools job-script template
  as variable `resources`. This is based on how
  [`batchtools::submitJobs()`](https://batchtools.mlr-org.com/reference/submitJobs.html)
  works, with the exception for specially reserved names defined by the
  future.batchtools package;

  - `resources[["details"]]`, if TRUE, results in the job script
    outputting job details and job summaries at the beginning and at the
    end. It also reports on the number of packages installed in each R
    package library, which can be slow for large libraries on slow file
    systems.

  - `resources[["startup"]]` and `resources[["shutdown"]]` are character
    vectors of shell code to be injected to the job script as-is.

  - `resources[["modules"]]` is character vector of Linux environment
    modules to be loaded.

  - `resources[["envs"]]`, is an optional names character vector
    specifying environment variables to be set.

  - `resources[["rscript"]]` is an optional character vector specifying
    how the 'Rscript' is launched. The `resources[["rscript_args"]]`
    field is an optional character vector specifying the 'Rscript'
    command-line arguments.

  - `resources[["asis"]]` is a character vector that are passed as-is to
    the job script and are injected as job resource declarations.

  - All remaining `resources` named elements are injected as named
    resource specification for the scheduler.

- delete:

  Controls if and when the batchtools job registry folder is deleted. If
  `"on-success"` (default), it is deleted if the future was resolved
  successfully *and* the expression did not produce an error. If
  `"never"`, then it is never deleted. If `"always"`, then it is always
  deleted.

- workers:

  The maximum number of workers the batchtools backend may use at any
  time, which for HPC schedulers corresponds to the maximum number of
  queued jobs. The default is
  `getOption("`[`future.batchtools.workers`](https://future.batchtools.futureverse.org/reference/zzz-future.batchtools.options.md)`", 100)`.

- registry:

  (optional) A named list of settings applied to each future's
  batchtools
  [Registry](https://batchtools.mlr-org.com/reference/makeRegistry.html).
  This is a more convenient alternative to using argument `conf.file`.

- finalize:

  If TRUE, a future's batchtools
  [Registry](https://batchtools.mlr-org.com/reference/makeRegistry.html)
  is automatically deleted when the future is garbage collected,
  otherwise not.

- ...:

  Not used.

## Value

Nothing.

## Details

Batchtools TORQUE/PBS futures use batchtools cluster functions created
by
[`batchtools::makeClusterFunctionsTORQUE()`](https://batchtools.mlr-org.com/reference/makeClusterFunctionsTORQUE.html),
which are used to interact with the TORQUE/PBS job scheduler. This
requires that TORQUE/PBS commands `qsub`, `qselect`, and `qdel` are
available on the current machine.

The default template script `templates/torque.tmpl` can be found in:

    system.file("templates", "torque.tmpl", package = "future.batchtools")

and comprises:

    #!/bin/bash
    ######################################################################
    # A batchtools launch script template for TORQUE/PBS
    #
    # Author: Henrik Bengtsson
    ######################################################################

    ## Job name
    #PBS -N <%= job.name %>

    ## Direct streams to logfile
    #PBS -o <%= log.file %>

    ## Merge standard error and output
    #PBS -j oe

    ## Resources needed
    <%
      ## Work on a copy of 'resources', because this template is evaluated
      ## in the environment of the batchtools JobCollection, and modifying
      ## 'resources' would modify the resources of the job itself
      job_resources <- resources

      ## Should scheduler "details" be seen?
      details <- isTRUE(job_resources[["details"]])
      job_resources[["details"]] <- NULL

      ## Shell "startup" code to evaluate
      startup <- job_resources[["startup"]]
      job_resources[["startup"]] <- NULL

      ## Shell "shutdown" code to evaluate
      shutdown <- job_resources[["shutdown"]]
      job_resources[["shutdown"]] <- NULL

      ## Environment modules specifications
      modules <- job_resources[["modules"]]
      job_resources[["modules"]] <- NULL

      envs <- job_resources[["envs"]]
      if (length(envs) > 0) {
        stopifnot(is.character(envs), !is.null(names(envs)))
      }
      job_resources[["envs"]] <- NULL

      ## Custom "Rscript" command and Rscript arguments
      rscript <- job_resources[["rscript"]]
      if (is.null(rscript)) {
        rscript <- "Rscript"
      } else if (length(rscript) == 0 || !nzchar(rscript)[1]) {
        stop("Argument 'resources' specifies an empty 'rscript' field")
      }
      job_resources[["rscript"]] <- NULL
      rscript_args <- job_resources[["rscript_args"]]
      job_resources[["rscript_args"]] <- NULL
      rscript_call <- paste(c(rscript, rscript_args), collapse = " ")

      ## Environment variables to be set
      ## As-is resource specifications
      job_declarations <- job_resources[["asis"]]
      job_resources[["asis"]] <- NULL

      ## Remaining resources are assumed to be of type '<key>=<value>'
      opts <- unlist(job_resources, use.names = TRUE)
      opts <- sprintf("%s=%s", names(opts), opts)
      job_declarations <- sprintf("#PBS %s", c(job_declarations, sprintf("-l %s", opts)))
      writeLines(job_declarations)
    %>

    ## Bash settings
    set -e          # exit on error
    set -u          # error on unset variables
    set -o pipefail # fail a pipeline if any command fails
    trap 'echo "ERROR: future.batchtools job script failed on line $LINENO" >&2; exit 1' ERR

    <% if (length(job_declarations) > 0) {
      writeLines(c(
        "echo 'Job submission declarations:'",
        sprintf("echo %s", shQuote(job_declarations, type = "sh")),
        "echo"
      ))
    } %>

    <% if (details) { %>
    if command -v qstat > /dev/null; then
      echo "Job information:"
      qstat -f "${PBS_JOBID}"
      echo
    fi
    <% } %>

    <% if (length(startup) > 0) {
      writeLines(startup)
    } %>

    <% if (length(modules) > 0) {
      writeLines(c(
        "echo 'Load environment modules:'",
        sprintf("echo '- modules: %s'", paste(modules, collapse = ", ")),
        sprintf("module load %s", paste(modules, collapse = " ")),
        "module list"
      ))
    } %>

    <% if (length(envs) > 0) {
      writeLines(c(
        sprintf("echo 'Setting environment variables: [n=%d]'", length(envs)),
        sprintf("echo %s", shQuote(sprintf(" - %s=%s", names(envs), shQuote(envs, type = "sh")), type = "sh")),
        sprintf("export %s=%s", names(envs), shQuote(envs, type = "sh"))
      ))
    } %>

    echo "Session information:"
    echo "- timestamp: $(date +"%Y-%m-%d %H:%M:%S%z")"
    echo "- hostname: $(hostname)"
    echo "- Rscript call: <%= rscript_call %>"
    if ! command -v <%= rscript[1] %> &> /dev/null; then
        >&2 echo "ERROR: Argument 'resources' specifies a non-existing 'Rscript' launch command: <%= rscript[1] %>. Maybe you need to specify which environment modules to load in the 'resources' argument, e.g. 'plan(future.batchtools::batchtools_torque, resources = list(modules = c(\"r\")))'. The search PATH for '<%= rscript[1] %>' was ${PATH}"
        exit 1
    fi
    echo "- Rscript version: $(<%= paste(rscript, collapse = " ") %> --version)"
    echo "- R_LIBS_USER=${R_LIBS_USER:-<n/a>}"
    echo "- R_LIBS_SITE=${R_LIBS_SITE:-<n/a>}"
    echo "- R_LIBS=${R_LIBS:-<n/a>}"
    echo "- Rscript library paths:"
    <% if (details) { %>
    <%= rscript_call %> -e "for (p in .libPaths()) cat('  - ', shQuote(p), ' [n=', sum(file.exists(file.path(list.dirs(p, recursive = FALSE), 'DESCRIPTION'))), ']\n', sep = '')"
    <% } else { %>
    <%= rscript_call %> -e "cat(sprintf('  - %s\n', shQuote(.libPaths())), sep = '')"
    <% } %>
    echo

    ## Launch R and evaluate the batchtools R job
    echo "Calling 'batchtools::doJobCollection()' ..."
    echo "- job name: '<%= job.name %>'"
    echo "- job log file: '<%= log.file %>'"
    echo "- job uri: '<%= uri %>'"
    res=0
    <%= rscript_call %> -e 'batchtools::doJobCollection("<%= uri %>")' || res=$?
    echo " - exit code: ${res}"
    echo "Calling 'batchtools::doJobCollection()' ... done"
    echo

    <% if (details) { %>
    if command -v qstat > /dev/null; then
      echo "Job summary:"
      qstat -f "${PBS_JOBID}"
    fi
    <% } %>

    <% if (length(shutdown) > 0) {
      writeLines(shutdown)
    } %>

    echo "End time: $(date +"%Y-%m-%d %H:%M:%S%z")"

    ## Relay the exit code from Rscript
    exit "${res}"

This template and the built-in
[`batchtools::makeClusterFunctionsTORQUE()`](https://batchtools.mlr-org.com/reference/makeClusterFunctionsTORQUE.html)
have been verified to work on the following PBS/TORQUE HPC cluster;

1.  PBSPro 2024.1.2, Rocky 8 Linux, Lustre global filesystem (September
    2025)

## References

- <https://en.wikipedia.org/wiki/TORQUE>

## Examples

``` r
if (FALSE) { # interactive()
library(future)

# Limit runtime to 10 minutes and total memory to 400 MiB per future,
# request a parallel environment with four slots on a single host.
# Submit to the 'freecycle' queue. Load environment modules 'r' and
# 'jags'. Report on job details at startup and at the end of the job.
plan(future.batchtools::batchtools_torque, resources = list(
  walltime = "00:10:00", mem = "100mb",  ## memory is per process
  asis = c("-l nodes=1:ppn=4", "-q freecycle"),
  modules = c("r", "jags"),
  details = TRUE
))

f <- future({
  data.frame(
     hostname = Sys.info()[["nodename"]],
           os = Sys.info()[["sysname"]],
    osVersion = utils::osVersion,
        cores = unname(parallelly::availableCores()),
      modules = Sys.getenv("LOADEDMODULES")
  )
})
info <- value(f)
print(info)
}
```
