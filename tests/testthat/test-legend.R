
context("dyLegend")

test_that("legend creation", {
  d <- dygraph(ldeaths) %>% dyLegend(show = "always", hideOnMouseOut = TRUE)
  expect_identical(d$x$attrs$legend, "always")
  expect_identical(d$x$attrs$hideOverlayOnMouseOut, TRUE)
})

test_that("legend formatter", {
  fmt <- "function(data) { return data.xHTML; }"
  d <- dygraph(ldeaths) %>% dyLegend(formatter = fmt)
  expect_s3_class(d$x$attrs$legendFormatter, "JS_EVAL")
  expect_equal(as.character(d$x$attrs$legendFormatter), fmt)

  # no formatter by default
  d <- dygraph(ldeaths) %>% dyLegend()
  expect_null(d$x$attrs$legendFormatter)

  # formatter dropped when the legend is hidden
  d <- dygraph(ldeaths) %>% dyLegend(show = "never", formatter = fmt)
  expect_null(d$x$attrs$legendFormatter)
})

test_that("legend follow offsets", {
  d <- dygraph(ldeaths) %>%
    dyLegend(show = "follow", legendFollowOffsetX = 10, legendFollowOffsetY = 20)
  expect_identical(d$x$attrs$legendFollowOffsetX, 10)
  expect_identical(d$x$attrs$legendFollowOffsetY, 20)
})
