#' @tags detritus-files
#' @tags batchtools_bash
#' @tags future.tests
#' @tags skip_on_cran

## On MS Windows, 'bash' is often the WSL launcher, which cannot run the
## job scripts
if (.Platform[["OS.type"]] != "windows" && requireNamespace("future.tests")) {
  ## 'R CMD check' puts a dummy 'Rscript' on the PATH that refuses to run.
  ## Make sure that the job scripts find the real one
  path <- Sys.getenv("PATH")
  Sys.setenv(PATH = paste(R.home("bin"), path, sep = .Platform[["path.sep"]]))
  results <- future.tests::check("future.batchtools::batchtools_bash", timeout = 30.0, exit_value = FALSE)
  Sys.setenv(PATH = path)
  stopifnot(attr(results, "exit_code") == 0L)
  gc()
}
