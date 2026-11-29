
context("dyAxis")

test_that("axis creation", {
  d <- dygraph(ldeaths) %>% dyAxis("x", label = "x-axis", drawGrid = FALSE)
  expect_identical(d$x$attrs$xlabel, "x-axis")
  expect_identical(d$x$attrs$axes$x$drawGrid, FALSE)
})

test_that("logscale is set per axis", {
  d <- dygraph(ldeaths) %>% dyAxis("y2", logscale = TRUE)
  expect_identical(d$x$attrs$axes$y2$logscale, TRUE)
  expect_null(d$x$attrs$axes[["y"]]$logscale)
  expect_null(d$x$attrs$logscale)

  d <- dygraph(ldeaths) %>% dyAxis("y", logscale = TRUE)
  expect_identical(d$x$attrs$axes$y$logscale, TRUE)
  expect_null(d$x$attrs$logscale)

  d <- dygraph(ldeaths) %>% dyAxis("x", logscale = TRUE)
  expect_identical(d$x$attrs$axes$x$logscale, TRUE)

  # not set unless specified
  d <- dygraph(ldeaths) %>% dyAxis("y")
  expect_null(d$x$attrs$axes[["y"]]$logscale)
})

test_that("drawAxis is set per axis", {
  d <- dygraph(ldeaths) %>% dyAxis("y2", drawAxis = FALSE)
  expect_identical(d$x$attrs$axes$y2$drawAxis, FALSE)
  expect_null(d$x$attrs$axes[["y"]]$drawAxis)

  # a later dyOptions() call doesn't override it...
  d <- dygraph(ldeaths) %>%
    dyAxis("y", drawAxis = FALSE) %>%
    dyOptions(drawPoints = TRUE)
  expect_identical(d$x$attrs$axes[["y"]]$drawAxis, FALSE)

  # ...unless drawYAxis is given explicitly
  d <- dygraph(ldeaths) %>%
    dyAxis("y", drawAxis = FALSE) %>%
    dyOptions(drawYAxis = TRUE)
  expect_identical(d$x$attrs$axes[["y"]]$drawAxis, TRUE)

  d <- dygraph(ldeaths) %>% dyOptions(drawXAxis = FALSE)
  expect_identical(d$x$attrs$axes$x$drawAxis, FALSE)
})
