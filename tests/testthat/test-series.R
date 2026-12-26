
context("dySeries")

# the widget draws series i with colors[i % colors.length]
drawn_colors <- function(dygraph) {
  labels <- dygraph$x$attrs$labels[-1]
  colors <- rep(unlist(dygraph$x$attrs$colors), length.out = length(labels))
  setNames(colors, labels)
}

test_that("color is applied after a lower/value/upper series", {
  data <- cbind(
    lwr = ldeaths - 100, fit = ldeaths, upr = ldeaths + 100, mdeaths, fdeaths
  )
  d <- dygraph(data[, 1:4]) %>% dySeries(c("lwr", "fit", "upr"))
  # the widget draws the second of two series in rgb(0,0,128)
  expect_identical(
    drawn_colors(d %>% dySeries("mdeaths", color = "red")),
    c(fit = "#000080", mdeaths = "red")
  )
  d <- dygraph(data) %>%
    dySeries(c("lwr", "fit", "upr")) %>%
    dyGroup(c("mdeaths", "fdeaths"), color = c("red", "blue"))
  expect_identical(drawn_colors(d)[-1], c(mdeaths = "red", fdeaths = "blue"))
})

test_that("series keep their colors if the palette has another length", {
  lung <- cbind(ldeaths, mdeaths, fdeaths)
  d <- dygraph(lung) %>% dyOptions(colors = c("red", "green", "blue", "black"))
  expect_identical(
    drawn_colors(d %>% dySeries("mdeaths", color = "orange")),
    c(ldeaths = "red", fdeaths = "blue", mdeaths = "orange")
  )
  d <- dygraph(lung) %>% dyOptions(colors = c("red", "green"))
  expect_identical(
    drawn_colors(d %>% dySeries("mdeaths", drawPoints = TRUE)),
    c(ldeaths = "red", fdeaths = "red", mdeaths = "green")
  )
  expect_identical(
    drawn_colors(d %>% dyGroup(c("mdeaths", "fdeaths"), drawPoints = TRUE)),
    c(ldeaths = "red", mdeaths = "green", fdeaths = "red")
  )
})

test_that("the color of a single series can be changed", {
  d <- dygraph(ldeaths) %>%
    dySeries("V1", color = "red") %>%
    dySeries("V1", color = "blue")
  expect_identical(drawn_colors(d), c(V1 = "blue"))
})

test_that("series creation", {
  d <- dygraph(ldeaths) %>% dySeries(label = "series", fillGraph = FALSE)
  expect_identical(d$x$attrs$labels[[2]], "series")
  expect_identical(d$x$attrs$series[[1]]$fillGraph, FALSE)
})
