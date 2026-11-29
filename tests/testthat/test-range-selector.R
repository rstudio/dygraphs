
context("dyRangeSelector")

test_that("range selector creation", {
  d <- dygraph(nhtemp, main = "New Haven Temperatures") %>%
    dyRangeSelector()
  expect_identical(d$x$attrs$showRangeSelector, TRUE)
})

test_that("range selector styling options", {
  d <- dygraph(nhtemp) %>%
    dyRangeSelector(
      gradientColor = "",
      veilColor = "rgba(0, 0, 0, 0.5)",
      lineWidth = 2,
      alpha = 0.3,
      backgroundLineWidth = 2,
      backgroundStrokeColor = "red",
      foregroundLineWidth = 3,
      foregroundStrokeColor = "blue"
    )
  a <- d$x$attrs
  expect_identical(a$rangeSelectorPlotFillGradientColor, "")
  expect_identical(a$rangeSelectorVeilColour, "rgba(0, 0, 0, 0.5)")
  expect_identical(a$rangeSelectorPlotLineWidth, 2)
  expect_identical(a$rangeSelectorAlpha, 0.3)
  expect_identical(a$rangeSelectorBackgroundLineWidth, 2)
  expect_identical(a$rangeSelectorBackgroundStrokeColor, "red")
  expect_identical(a$rangeSelectorForegroundLineWidth, 3)
  expect_identical(a$rangeSelectorForegroundStrokeColor, "blue")

  # veil colour unset by default
  d <- dygraph(nhtemp) %>% dyRangeSelector()
  expect_null(d$x$attrs$rangeSelectorVeilColour)
})
