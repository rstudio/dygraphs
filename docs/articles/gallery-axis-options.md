# Axis Options

## Introduction

You can customize the display of axes using the
[`dyOptions()`](https://rstudio.github.io/dygraphs/reference/dyOptions.md)
function (for global options) and
[`dyAxis()`](https://rstudio.github.io/dygraphs/reference/dyAxis.md)
function (for per-axis options). Here’s an example that uses both:

``` r

dygraph(nhtemp, main = "New Haven Temperatures") |>
  dyAxis("y", label = "Temp (F)", valueRange = c(40, 60)) |>
  dyOptions(axisLineWidth = 1.5, fillGraph = TRUE, drawGrid = FALSE)
```

1.  The `valueRange` is used to set a specific range for the y axis.

2.  The `axisLineWidth` option specifies a slightly wider pixel width
    for axis lines.

3.  The `fillGraph` option specifies that y values should be filled
    vertically

4.  The `drawGrid` option turns off the grid for both axes (we’ll
    demonstrate doing this on a per-axis basis below).

Here’s another example that customizes some other axes properties:

``` r

dygraph(AirPassengers, main = "Airline Passengers / Month") |>
  dyAxis("x", drawGrid = FALSE) |>
  dyAxis("y", label = "Passengers (Thousands)") |>
  dyOptions(
    includeZero = TRUE,
    axisLineColor = "navy",
    gridLineColor = "lightblue"
  )
```

Here we use a number of options to customize axis display:

1.  The `drawGrid` option turns off the grid for the x axis

2.  The `includeZero` option ensures that the y axis is scaled from zero
    rather than the low-end of it’s range of values.

3.  The `axisLineColor` and `gridLineColor` options change the colors of
    axis and grid lines respectively.

There are many more options available that affect axis display. See the
documentation on `dyAxis` and `dyOptions` for more details.

## Second Y Axis

If you are plotting multiple series that have distinct value types you
can add a second Y-axis to show a distinct value scale. This is done by
setting the `independentTicks` option for the y2 axis and then assigning
one or more series to the y2 axis. For example:

``` r

# define mts with distinct y-axis scales
temperature <- ts(
  frequency = 12, start = c(1980, 1),
  data = c(
    7.0, 6.9, 9.5, 14.5, 18.2, 21.5,
    25.2, 26.5, 23.3, 18.3, 13.9, 9.6
  )
)
rainfall <- ts(
  frequency = 12, start = c(1980, 1),
  data = c(
    49.9, 71.5, 106.4, 129.2, 144.0, 176.0,
    135.6, 148.5, 216.4, 194.1, 95.6, 54.4
  )
)
weather <- cbind(rainfall, temperature)

# assign the "rainfall" series to the y2 axis
dygraph(weather) |>
  dySeries("rainfall", axis = "y2")
```

The `independentTicks` option can be used to determine which axis is
primary (and therefore which axis grid lines are aligned with). In order
to display the secondary axis scale at least one of the two axes must
specify `independentTicks = TRUE`. Possible combinations include:

1.  `y = TRUE`, `y2 = FALSE`: (default) y is the primary axis and the y2
    ticks are aligned to the the ones of y. (only 1 grid)

2.  `y = FALSE`, `y2 = TRUE`: y2 is the primary axis and the y ticks are
    aligned to the the ones of y2. (only 1 grid)

3.  `y = TRUE`, `y2 = TRUE`: Both axis are independent and have their
    own ticks. (2 grids)

In this example we specify that the y2 axis has independent ticks
(resulting in a more natural value scale for the axis labels). We also
add a label to each Y axis.

``` r

dygraph(weather) |>
  dyAxis("y", label = "Temperature (C)") |>
  dyAxis("y2", label = "Rainfall", independentTicks = TRUE) |>
  dySeries("rainfall", axis = "y2")
```

## Hiding Axes

Any axis can be hidden with `dyAxis(drawAxis = FALSE)`, which removes
its line, ticks and labels and gives the space to the chart. For
example, to plot two series on separate scales without showing the
second scale:

``` r

dygraph(weather) |>
  dyAxis("y", label = "Temperature (C)") |>
  dyAxis("y2", independentTicks = TRUE, drawAxis = FALSE) |>
  dySeries("rainfall", axis = "y2")
```

The `drawXAxis` and `drawYAxis` arguments to
[`dyOptions()`](https://rstudio.github.io/dygraphs/reference/dyOptions.md)
are shortcuts for hiding the x and (primary) y axes.

## Integer Ticks

By default dygraphs chooses “nice” tick values, which can include
fractions even when the data can only take whole numbers. For count
data, use the built-in `Dygraph.integerTicks` ticker to only place ticks
at whole numbers:

``` r

goals <- ts(
  c(0, 1, 2, 1, 0, 1, 2, 2, 1, 0, 2, 1),
  start = c(2020, 1),
  frequency = 12
)

dygraph(goals, main = "Goals per Match") |>
  dyAxis("y", ticker = "Dygraph.integerTicks")
```

Without the custom ticker, this chart would have ticks at 0, 0.2, 0.4
and so on up to 2.

## Log Scales

To show every y-axis in log scale use `dyOptions(logscale = TRUE)`. To
use a log scale for a single axis, pass `logscale` to
[`dyAxis()`](https://rstudio.github.io/dygraphs/reference/dyAxis.md)
instead. This makes it possible to combine a linear axis with a
log-scale axis, which is handy when one series spans several orders of
magnitude and the other doesn’t.

``` r

growth <- ts(
  frequency = 12, start = c(1980, 1),
  data = 10^seq(0, 4, length.out = 24)
)
level <- ts(
  frequency = 12, start = c(1980, 1),
  data = 50 + 10 * sin(seq(0, 4 * pi, length.out = 24))
)

dygraph(cbind(level, growth)) |>
  dyAxis("y", label = "Level") |>
  dyAxis("y2", label = "Growth (log scale)", logscale = TRUE, independentTicks = TRUE) |>
  dySeries("growth", axis = "y2")
```

Note that `dyOptions(logscale = TRUE)` applies to every y-axis and can’t
be switched off for an individual axis with `dyAxis(logscale = FALSE)`,
so leave the global option unset when mixing scales.
