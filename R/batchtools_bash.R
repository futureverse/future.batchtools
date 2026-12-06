#' @inheritParams BatchtoolsTemplateFutureBackend
#' @inheritParams batchtools::makeClusterFunctions
#'
#' @keywords internal
#'
#' @export
BatchtoolsBashFutureBackend <- function(..., template = "bash", fs.latency = 0.0) {
  assert_no_positional_args_but_first()

  args <- list(...)
  if ("workers" %in% names(args)) {
    stop("Unknown argument 'workers'")
  }
  
  core <- BatchtoolsTemplateFutureBackend(
    ...,
    template = template,
    fs.latency = fs.latency,
    workers = 1L,
    type = "bash",
    makeClusterFunctions = makeClusterFunctionsBash
  )

  core[["futureClasses"]] <- c("BatchtoolsBashFuture", core[["futureClasses"]])
  core <- structure(core, class = c("BatchtoolsBashFutureBackend", class(core)))
  core
}


#' A batchtools Bash backend that resolves futures sequentially via a Bash template script
#'
#' The `batchtools_bash` backend was added to illustrate how to write a
#' custom \pkg{future.batchtools} backend that uses a templated job script.
#' Please see the source code, for details.
#'
#' @inheritParams BatchtoolsTemplateFutureBackend
#' @inheritParams BatchtoolsFutureBackend
#'
#' @param template (optional) Name of job-script template to be searched
#' for by [batchtools::findTemplateFile()]. If not found, it defaults to
#' the `templates/bash.tmpl` part of this package (see below).
#'
#' @param \ldots Not used.
#'
#' @return Nothing.
#'
#' @details
#' Batchtools Bash futures use \pkg{batchtools} cluster functions
#' created by [makeClusterFunctionsBash()] and requires that `bash` is
#' installed on the current machine and the `timeout` command is available.
#'
#' The default template script `templates/bash.tmpl` can be found in:
#'
#' ```r
#' system.file("templates", "bash.tmpl", package = "future.batchtools")
#' ```
#'
#' and comprises:
#'
#' `r paste(c("\x60\x60\x60bash", readLines("inst/templates/bash.tmpl"), "\x60\x60\x60"), collapse = "\n")`
#'
#' @examplesIf interactive()
#' library(future)
#'
#' # Limit runtime to 30 seconds per future
#' plan(future.batchtools::batchtools_bash, resources = list(runtime = 30))
#'
#' message("Main process ID: ", Sys.getpid())
#'
#' f <- future({
#'   data.frame(
#'     hostname = Sys.info()[["nodename"]],
#'           os = Sys.info()[["sysname"]],
#'        cores = unname(parallelly::availableCores()),
#'          pid = Sys.getpid(),
#'      modules = Sys.getenv("LOADEDMODULES")
#'   )
#' })
#' info <- value(f)
#' print(info)
#' 
#' @export
batchtools_bash <- function(..., template = "bash", fs.latency = 0.0, resources = list(), delete = getOption("future.batchtools.delete", "on-success"), registry = list(), finalize = getOption("future.finalize", TRUE)) {
 stop("INTERNAL ERROR: The future.batchtools::batchtools_bash() must never be called directly")
}
class(batchtools_bash) <- c(
  "batchtools_bash", "batchtools_custom",
  "batchtools_uniprocess", "batchtools",
  "uniprocess", "future", "function"
)
attr(batchtools_bash, "tweakable") <- c("finalize")
attr(batchtools_bash, "untweakable") <- c("workers")
attr(batchtools_bash, "init") <- TRUE
attr(batchtools_bash, "factory") <- BatchtoolsBashFutureBackend


#' @inheritParams batchtools::makeClusterFunctions
#'
#' @return
#' `makeClusterFunctionsBash()` returns a
#' \link[batchtools:makeClusterFunctions]{ClusterFunctions} object.
#'
#' @rdname batchtools_bash
#'
#' @importFrom batchtools cfReadBrewTemplate cfBrewTemplate makeClusterFunctions makeSubmitJobResult
#' @importFrom utils file_test tail
#' @export
makeClusterFunctionsBash <- function(template = "bash", fs.latency = 0.0, ...) {
  bin <- Sys.which("bash")
  stop_if_not(file_test("-f", bin), file_test("-x", bin))
  
  template <- find_template_file(template)
  template_text <- cfReadBrewTemplate(template)

  submitJob <- function(reg, jc) {
    stop_if_not(inherits(reg, "Registry"))
    stop_if_not(inherits(jc, "JobCollection"))

    debug <- isTRUE(getOption("future.debug"))
    if (debug) {
      mdebug_push("makeClusterFunctionsBash() -> submitJob() ...")
      on.exit(mdebug_pop())
    }

    script <- cfBrewTemplate(reg, text = template_text, jc = jc)
    if (debug) {
      mdebugf("job script: %s\n", script)
      bfr <- readLines(script, warn = FALSE)
      mdebugf("[job script]: %s\n", bfr)
    }
    
    ## A non-zero exit status is handled below
    output <- suppressWarnings({
      system2(bin, args = shQuote(script), stdout = TRUE, stderr = TRUE, wait = TRUE)
    })
    if (debug) {
      mdebug(paste(c(sprintf("[job output]: %s", output), ""), collapse = "\n"))
    }

    status <- attr(output, "status")
    if (debug) {
      mstr(list(status = status))
    }
    if (is.null(status)) {
      status <- 0L
      batch.id <- sprintf("bash#%d", Sys.getpid())
      msg <- NA_character_
    } else {
      ## The job script is evaluated synchronously, so a non-zero exit
      ## status means that the job itself failed, which is never a
      ## temporary error. Since batchtools::submitJobs() retries submit
      ## statuses 1-99 forever, and loops without sleeping on status 100
      ## and statuses above 200, map the exit status into the range of
      ## fatal submit statuses 101-200
      exit_code <- as.integer(status)
      if (exit_code <= 100L) {
        status <- 100L + exit_code
      } else {
        status <- min(exit_code, 200L)
      }
      batch.id <- NA_character_

      ## The built-in Bash template redirects all output to the job log
      ## file, so include the tail of that too
      log <- output
      log_file <- jc[["log.file"]]
      if (length(log_file) == 1L && file_test("-f", log_file)) {
        log <- c(log, readLines(log_file, warn = FALSE))
      }
      msg <- sprintf("Job script exited with status %d", exit_code)
      if (length(log) > 0L) {
        msg <- paste(c(msg, "Last lines of output:", tail(log, n = 20L)), collapse = "\n")
      }
    }

    makeSubmitJobResult(status = status, batch.id = batch.id, msg = msg)
  }

  cf <- makeClusterFunctions(
    name = "Bash",
    submitJob = submitJob,
    store.job.collection = TRUE,
    fs.latency = fs.latency
  )
  attr(cf, "template") <- template
  attr(cf, "template_text") <- template_text
  cf
}
