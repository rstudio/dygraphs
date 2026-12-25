
context("dySeries")

test_that("series creation", {
  d <- dygraph(ldeaths) %>% dySeries(label = "series", fillGraph = FALSE)
  expect_identical(d$x$attrs$labels[[2]], "series")
  expect_identical(d$x$attrs$series[[1]]$fillGraph, FALSE)
})

test_that("dyGroup() uses the labels", {
  data <- cbind(mdeaths, fdeaths, ldeaths)
  d <- dygraph(data) %>%
    dyGroup(c("mdeaths", "fdeaths"), label = c("Male", "Female"), drawPoints = TRUE)
  expect_identical(d$x$attrs$labels[-1], c("ldeaths", "Male", "Female"))
  expect_identical(d$x$attrs$series$Female$drawPoints, TRUE)

  d <- dygraph(data) %>% dyGroup(c("mdeaths", "fdeaths"), label = "Male")
  expect_identical(d$x$attrs$labels[-1], c("ldeaths", "Male", "fdeaths"))
})
