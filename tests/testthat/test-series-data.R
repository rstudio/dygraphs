context("dySeriesData")

d <- dygraph(cbind(mdeaths, fdeaths)) %>%
  dySeriesData("total", as.numeric(mdeaths + fdeaths)) %>%
  dySeriesData("half", as.numeric(mdeaths / 2))

test_that("dySeries() adds a series from dySeriesData()", {
  out <- d %>% dySeries("total", label = "All")
  expect_identical(out$x$attrs$labels, c("month", "mdeaths", "fdeaths", "All"))
  expect_length(out$x$data, 4)
  expect_identical(out$x$data[1:3], d$x$data)
  expect_identical(out$x$data[[4]], as.numeric(mdeaths + fdeaths))
})

test_that("dyGroup() adds series from dySeriesData()", {
  out <- d %>% dyGroup(c("total", "half"))
  expect_identical(
    out$x$attrs$labels, c("month", "mdeaths", "fdeaths", "total", "half")
  )
  expect_length(out$x$data, 5)
  expect_identical(out$x$data[1:3], d$x$data)
})
