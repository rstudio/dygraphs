context("dyOptions")

test_that("custom plotter", {
  d <- dygraph(ldeaths) %>% dyOptions(plotter = "function(){}")
  expect_false(is.null(d$x$attrs$plotter))
})

test_that("stacked axis range with missing values", {
  range_of <- function(...) {
    data <- xts::xts(cbind(...), as.Date("2020-01-01") + c(0, 1, 4))
    d <- dygraph(data) %>% dyStackedBarGroup(c("a", "b"))
    d$x$attrs$axes$y$valueRange
  }
  # the highest stack is 3 + 30, plus 5% headroom
  expect_equal(range_of(a = c(1, NA, 3), b = c(10, 20, 30)), c(0, 33 * 1.05))
  # the plotters draw 30 on top of 15, interpolated between 10 and 30
  expect_equal(range_of(a = c(1, 30, 3), b = c(10, NA, 30)), c(0, 45 * 1.05))
  # they extend the first and the last value
  expect_equal(range_of(a = c(30, 1, 3), b = c(NA, 10, 20)), c(0, 40 * 1.05))
  expect_equal(range_of(a = c(1, 30, 3), b = c(7, NA, NA)), c(0, 37 * 1.05))
  # a series outside of the group
  expect_equal(range_of(a = 1:3, b = 1:3, c = c(NA, 100, 50)), c(0, 105))
})
