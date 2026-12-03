# A temporary directory removed when the calling test finishes
withr_tempdir <- function(env = parent.frame()) {
  dir <- tempfile("taxonomy-assign-")
  dir.create(dir)
  do.call(on.exit, list(substitute(unlink(dir, recursive = TRUE), list(dir = dir)), add = TRUE), envir = env)
  dir
}
