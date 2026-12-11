testthat::test_that("local-only DEM preparation uses the explicit module cache", {
  code <- parse(testthat::test_path("..", "..", "WB_VegBasedDrainage.R"))
  calls <- list()
  walk <- function(x) {
    if (
      is.call(x) &&
        identical(x[[1L]], as.name("Cache")) &&
        identical(x[[2L]], quote(reproducible::postProcessTo))
    ) {
      calls[[length(calls) + 1L]] <<- x
    }
    if (is.call(x) || is.expression(x)) {
      for (i in seq_along(x)) {
        if (!identical(x[[i]], quote(expr = ))) walk(x[[i]])
      }
    }
  }
  walk(code)
  testthat::expect_length(calls, 1L)
  call <- calls[[1L]]
  testthat::expect_identical(call$from, quote(terra::rast(localDem)))
  testthat::expect_identical(call$cachePath, quote(getPaths()$cachePath))
  testthat::expect_identical(call$writeTo, quote(plotAndPixelGroupAreaDemPath))
  testthat::expect_null(call$projectTo)
  testthat::expect_identical(call$method, "bilinear")
})
