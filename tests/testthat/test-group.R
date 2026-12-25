context("dyGroup")

data <- data.frame(t = 1:3, a = 1:3, b = 3:1, c = c(2, 2, 2))

test_that("options apply to every series of the group", {
  d <- dygraph(data) %>%
    dyGroup(c("b", "c"), color = "red", pointShape = "plus",
            strokePattern = "dashed")
  expect_identical(d$x$attrs$colors[2:3], c("red", "red"))
  expect_identical(d$x$pointShape, list(b = "plus", c = "plus"))
  expect_identical(d$x$attrs$series$b$strokePattern, c(7, 3))
  expect_identical(d$x$attrs$series$c$strokePattern, c(7, 3))
})

test_that("point shapes are set per series and earlier ones are kept", {
  d <- dygraph(data) %>%
    dySeries("a", pointShape = "star") %>%
    dyGroup(c("b", "c"), pointShape = c("plus", "ex"))
  expect_identical(d$x$pointShape, list(a = "star", b = "plus", c = "ex"))
})
