# Range Selector

## Range Selectors

You can use
[`dyRangeSelector()`](https://rstudio.github.io/dygraphs/reference/dyRangeSelector.md)
to add range selector to the bottom of a
[`dygraph()`](https://rstudio.github.io/dygraphs/reference/dygraph.md)
that provides a straightforward interface for panning and zooming. For
example:

``` r

dygraph(nhtemp, main = "New Haven Temperatures") |>
  dyRangeSelector()
```

You can also specify an initial date range for the range selector:

``` r

dygraph(nhtemp, main = "New Haven Temperatures") |>
  dyRangeSelector(dateWindow = c("1920-01-01", "1960-01-01"))
```

Note that the `dateWindow` parameter should be a two-element vector of
`POSIXct` (or objects that can unambiguously converted to POSIXct).

Several other options affect the appearance of the range selector:

``` r

dygraph(nhtemp, main = "New Haven Temperatures") |>
  dyRangeSelector(height = 20, strokeColor = "")
```

## Styling the Range Selector

Every part of the range selector can be styled:

- The mini plot is controlled by `fillColor`, `strokeColor` and
  `lineWidth`. The fill is a gradient from `gradientColor` at the top to
  `fillColor` at the bottom; set `gradientColor = ""` to use a solid
  fill.
- The veil drawn over the unselected part of the range is controlled by
  `alpha` (its opacity) or, for full control, `veilColor`, which takes
  any CSS colour and overrides `alpha`.
- The outlines are controlled by `backgroundStrokeColor` and
  `backgroundLineWidth` (the lines below and on either side of the mini
  plot) and `foregroundStrokeColor` and `foregroundLineWidth` (the
  outline of the selected range).

Here we style the range selector to match a series colour and use a
darker veil, which is easiest to see after zooming in:

``` r

dygraph(nhtemp, main = "New Haven Temperatures") |>
  dyOptions(colors = "darkorange") |>
  dyRangeSelector(
    dateWindow = c("1920-01-01", "1960-01-01"),
    fillColor = "darkorange",
    strokeColor = "darkorange",
    gradientColor = "",
    lineWidth = 1,
    veilColor = "rgba(0, 0, 0, 0.25)",
    foregroundStrokeColor = "darkorange",
    backgroundStrokeColor = "lightgray"
  )
```

## Shiny Date Input

Shiny applications can respond to changes in the `dateWindow` via a
special `date_window` input value. For example, if the output id of a
`dygraph` is `series` then the current date window can be read from
`input$series_date_window` as an array of two date values (from and to).

Note that when using the data window input variable you should always
check for `NULL` before accessing it, for example:

    output$from <- renderText({
      if (!is.null(input$dygraph_date_window))
        strftime(input$dygraph_date_window[[1]], "%d %b %Y")      
    })

See the documentation on [using dygraphs with
Shiny](https://rstudio.github.io/dygraphs/articles/dygraphs.Rmd) for a
more complete example.
