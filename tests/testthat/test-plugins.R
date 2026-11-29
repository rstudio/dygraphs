context("plugins")

test_that("crosshair options", {
  d <- dygraph(ldeaths) %>% dyCrosshair(direction = "vertical", strokeStyle = "red")
  expect_identical(d$x$plugins$Crosshair$direction, "vertical")
  expect_identical(d$x$plugins$Crosshair$strokeStyle, "red")
})
