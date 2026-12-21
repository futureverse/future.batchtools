#' @tags detritus-files
#' @tags batchtools_bash
#' @tags future.tests
#' @tags skip_on_cran

if (requireNamespace("future.tests")) {
  results <- future.tests::check("future.batchtools::batchtools_bash", timeout = 30.0, exit_value = FALSE)
  stopifnot(attr(results, "exit_code") == 0L)
  gc()
}
