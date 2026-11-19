local({
  sourceFiles <- Filter(function(path) is.character(path) && length(path) == 1L,
                        lapply(sys.frames(), function(frame) frame$ofile))
  if (!length(sourceFiles)) stop("Run this file with source().")
  testDir <- normalizePath(dirname(tail(sourceFiles, 1L)[[1L]]), winslash = "/")
  old <- .libPaths()
  on.exit(.libPaths(old))
  project <- dirname(dirname(dirname(testDir)))
  .libPaths(c(file.path(project, "packages", "4.5"), old))
  testthat::test_dir(file.path(testDir, "testthat"), stop_on_failure = TRUE)
})
