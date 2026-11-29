context("dyOptions")

test_that("animateBackgroundFade and resizable", {
  d <- dygraph(ldeaths) %>% dyOptions()
  expect_identical(d$x$attrs$animateBackgroundFade, TRUE)
  expect_identical(d$x$attrs$resizable, "no")

  d <- dygraph(ldeaths) %>%
    dyOptions(animateBackgroundFade = FALSE, resizable = "both")
  expect_identical(d$x$attrs$animateBackgroundFade, FALSE)
  expect_identical(d$x$attrs$resizable, "both")

  expect_error(dyOptions(dygraph(ldeaths), resizable = "sideways"))
})
