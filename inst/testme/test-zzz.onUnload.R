# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
# Load and unload of package
# - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
loadNamespace("future.batchtools")

message("*** .onUnload() ...")

libpath <- dirname(system.file(package = "future.batchtools"))

## Use a temporary cache root so we don't touch the workspace's .future/
root <- tempfile("future_cache_")
oopts <- options(future.cache.path = root)
on.exit({
  options(oopts)
  unlink(root, recursive = TRUE)
}, add = TRUE)

## (1) Cache directory with only sessioninfo.txt should be removed
path <- future.batchtools:::future_cache_path(create = TRUE)
stopifnot(utils::file_test("-d", path))
future.batchtools:::.onUnload(libpath)
stopifnot(!utils::file_test("-d", path))

## (2) Cache directory with an extra (or hidden) file should be kept
path <- future.batchtools:::future_cache_path(create = TRUE)
extra <- file.path(path, ".keep")
writeLines("keep", con = extra)
future.batchtools:::.onUnload(libpath)
stopifnot(utils::file_test("-d", path), utils::file_test("-f", extra))

message("*** .onUnload() ... DONE")

