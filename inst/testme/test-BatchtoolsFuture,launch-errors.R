library(future)

message("*** BatchtoolsFuture - launch errors ...")

plan(future.batchtools::batchtools_local)


message("- Packages are attached on the worker")
f <- future("package:tools" %in% search(), packages = "tools")
stopifnot(isTRUE(value(f)))


message("- A job records that it started evaluating the future")
f <- future(42L)
f[["delete"]] <- "never"
stopifnot(value(f) == 42L)
reg <- f[["config"]][["reg"]]
stopifnot(utils::file_test("-f", future.batchtools:::evaluation_marker(reg)))
unlink(reg$file.dir, recursive = TRUE)


message("- Missing packages")
f <- future(42L, packages = c("nopkgA", "nopkgB"))
res <- tryCatch(value(f), error = identity)
print(res)
stopifnot(
  inherits(res, "BatchtoolsFutureError"),
  inherits(res, "FutureLaunchError"),
  grepl("nopkgA", conditionMessage(res))
)
## Older versions of 'future' only report on the first missing package
if (packageVersion("future") >= "1.83.0-9065") {
  stopifnot(grepl("nopkgB", conditionMessage(res)))
}


message("- Job that fails before the future is evaluated")
cluster_functions <- batchtools::makeClusterFunctionsInteractive(external = FALSE)
submit_job <- cluster_functions[["submitJob"]]
cluster_functions[["submitJob"]] <- function(reg, jc) {
  jc$work.dir <- file.path(tempfile(), "no-such-directory")
  submit_job(reg, jc)
}
plan(future.batchtools::batchtools_custom, cluster.functions = cluster_functions)
f <- future(42L)
res <- tryCatch(value(f), error = identity)
print(res)
stopifnot(
  inherits(res, "BatchtoolsFutureError"),
  inherits(res, "FutureLaunchError"),
  grepl("Work dir does not exist", conditionMessage(res))
)

message("*** BatchtoolsFuture - launch errors ... DONE")
