# dygraph axis

Define options for an axis on a dygraph plot. Note that options will use
the default global setting (as determined by
[`dyOptions`](https://rstudio.github.io/dygraphs/reference/dyOptions.md))
when not specified explicitly.

## Usage

``` r
dyAxis(
  dygraph,
  name,
  label = NULL,
  valueRange = NULL,
  logscale = NULL,
  ticker = NULL,
  rangePad = NULL,
  labelWidth = NULL,
  labelHeight = NULL,
  axisHeight = NULL,
  axisLineColor = NULL,
  axisLineWidth = NULL,
  pixelsPerLabel = NULL,
  axisLabelColor = NULL,
  axisLabelFontSize = NULL,
  axisLabelWidth = NULL,
  axisLabelFormatter = NULL,
  valueFormatter = NULL,
  drawGrid = NULL,
  gridLineColor = NULL,
  gridLineWidth = NULL,
  independentTicks = NULL,
  drawAxis = NULL
)
```

## Arguments

- dygraph:

  Dygraph to add an axis definition to

- name:

  Axis name ('x', 'y', or 'y2')

- label:

  Label to display for axis (defaults to none).

- valueRange:

  Explicitly set the vertical range of the graph to `c(low, high)`. This
  may be set on a per-axis basis to define each y-axis separately. If
  either limit is unspecified, it will be calculated automatically (e.g.
  `c(NULL, 30)` to automatically calculate just the lower bound).

- logscale:

  When set, the graph shows this axis in log scale. This applies to the
  named axis only, so the y and y2 axes can use different scales. Any
  values less than or equal to zero are not displayed. Showing log scale
  with ranges that go below zero will result in an unviewable graph. Not
  compatible with showZero. connectSeparatedPoints is ignored. This is
  ignored for date-based x-axes. Note that `dyOptions(logscale = TRUE)`
  puts every y-axis in log scale, and this cannot be overridden for a
  single axis with `logscale = FALSE`.

- ticker:

  This lets you specify an arbitrary JavaScript function to generate
  tick marks on an axis. The tick marks are an array of (value, label)
  pairs. The built-in functions go to great lengths to choose good tick
  marks so, if you set this option, you'll most likely want to call one
  of them and modify the result. The built-in tickers can also be used
  directly, e.g. `ticker = "Dygraph.integerTicks"` to only place ticks
  at whole numbers. See dygraph-tickers.js and the [dygraphs
  documentation](https://dygraphs.com/options.html) for additional
  details).

- rangePad:

  Add the specified amount of extra space (in pixels) around the value
  range to ensure points at the edges remain visible.

- labelWidth:

  Width of the div which contains the y-axis label. Since the y-axis
  label appears rotated 90 degrees, this actually affects the height of
  its div.

- labelHeight:

  Height of the x-axis label, in pixels. This also controls the default
  font size of the x-axis label. If you style the label on your own,
  this controls how much space is set aside below the chart for the
  x-axis label's div.

- axisHeight:

  Height, in pixels, of the x-axis. If not set explicitly, this is
  computed based on `axisLabelFontSize` and `axisTickSize`.

- axisLineColor:

  Color of the x- and y-axis lines. Accepts any value which the HTML
  canvas strokeStyle attribute understands, e.g. 'black' or 'rgb(0, 100,
  255)'.

- axisLineWidth:

  Thickness (in pixels) of the x- and y-axis lines.

- pixelsPerLabel:

  Number of pixels to require between each x- and y-label. Larger values
  will yield a sparser axis with fewer ticks. Defaults to 50 (x-axis) or
  30 (y-axes).

- axisLabelColor:

  Color for x- and y-axis labels. This is a CSS color string. This may
  also be set globally using `dyOptions`.

- axisLabelFontSize:

  Size of the font (in pixels) to use in the axis labels, both x- and
  y-axis. This may also be set globally using `dyOptions`.

- axisLabelWidth:

  Width, in pixels, of the axis labels

- axisLabelFormatter:

  JavaScript function to call to format the tick values that appear
  along an axis (see the [dygraphs
  documentation](https://dygraphs.com/options.html) for additional
  details).

- valueFormatter:

  JavaScript function to call to provide a custom display format for the
  values displayed on mouseover (see the [dygraphs
  documentation](https://dygraphs.com/options.html) for additional
  details).

- drawGrid:

  Whether to display grid lines in the chart.

- gridLineColor:

  The color of the grid lines.

- gridLineWidth:

  Thickness (in pixels) of the grid lines drawn under the chart.

- independentTicks:

  Only valid for y and y2, has no effect on x: This option defines
  whether the y axes should align their ticks or if they should be
  independent. Possible combinations: 1.) y=true, y2=false (default): y
  is the primary axis and the y2 ticks are aligned to the the ones of y.
  (only 1 grid) 2.) y=false, y2=true: y2 is the primary axis and the y
  ticks are aligned to the the ones of y2. (only 1 grid) 3.) y=true,
  y2=true: Both axis are independent and have their own ticks. (2 grids)
  4.) y=false, y2=false: Invalid configuration causes an error.

- drawAxis:

  Whether to draw this axis. Setting this to `FALSE` also prevents the
  axis' ticks and labels from being drawn and reclaims the space for the
  chart. Defaults to `TRUE`.

## Value

Axis options

## Note

See the [online
documentation](https://rstudio.github.io/dygraphs/gallery-axis-options.html)
for additional details and examples.

## Examples

``` r
library(dygraphs)

dygraph(nhtemp, main = "New Haven Temperatures") %>%
  dyAxis("y", label = "Temp (F)", valueRange = c(40, 60)) %>%
  dyOptions(axisLineWidth = 1.5, fillGraph = TRUE, drawGrid = FALSE)

{"x":{"attrs":{"axes":{"x":{"pixelsPerLabel":60},"y":{"valueRange":[40,60]}},"title":"New Haven Temperatures","labels":["year","V1"],"legend":"auto","retainDateWindow":false,"ylabel":"Temp (F)","stackedGraph":false,"fillGraph":true,"fillAlpha":0.15,"stepPlot":false,"drawPoints":false,"pointSize":1,"drawGapEdgePoints":false,"connectSeparatedPoints":false,"strokeWidth":1,"strokeBorderColor":"white","colorValue":0.5,"colorSaturation":1,"includeZero":false,"drawAxesAtZero":false,"logscale":false,"axisTickSize":3,"axisLineColor":"black","axisLineWidth":1.5,"axisLabelColor":"black","axisLabelFontSize":14,"axisLabelWidth":60,"drawGrid":false,"gridLineWidth":0.3,"rightGap":5,"digitsAfterDecimal":2,"labelsKMB":false,"labelsKMG2":false,"labelsUTC":false,"maxNumberWidth":6,"animatedZooms":false,"mobileDisableYTouch":true,"disableZoom":false,"animateBackgroundFade":true,"resizable":"no"},"scale":"yearly","annotations":[],"shadings":[],"events":[],"format":"date","data":[["1912-01-01T00:00:00.000Z","1913-01-01T00:00:00.000Z","1914-01-01T00:00:00.000Z","1915-01-01T00:00:00.000Z","1916-01-01T00:00:00.000Z","1917-01-01T00:00:00.000Z","1918-01-01T00:00:00.000Z","1919-01-01T00:00:00.000Z","1920-01-01T00:00:00.000Z","1921-01-01T00:00:00.000Z","1922-01-01T00:00:00.000Z","1923-01-01T00:00:00.000Z","1924-01-01T00:00:00.000Z","1925-01-01T00:00:00.000Z","1926-01-01T00:00:00.000Z","1927-01-01T00:00:00.000Z","1928-01-01T00:00:00.000Z","1929-01-01T00:00:00.000Z","1930-01-01T00:00:00.000Z","1931-01-01T00:00:00.000Z","1932-01-01T00:00:00.000Z","1933-01-01T00:00:00.000Z","1934-01-01T00:00:00.000Z","1935-01-01T00:00:00.000Z","1936-01-01T00:00:00.000Z","1937-01-01T00:00:00.000Z","1938-01-01T00:00:00.000Z","1939-01-01T00:00:00.000Z","1940-01-01T00:00:00.000Z","1941-01-01T00:00:00.000Z","1942-01-01T00:00:00.000Z","1943-01-01T00:00:00.000Z","1944-01-01T00:00:00.000Z","1945-01-01T00:00:00.000Z","1946-01-01T00:00:00.000Z","1947-01-01T00:00:00.000Z","1948-01-01T00:00:00.000Z","1949-01-01T00:00:00.000Z","1950-01-01T00:00:00.000Z","1951-01-01T00:00:00.000Z","1952-01-01T00:00:00.000Z","1953-01-01T00:00:00.000Z","1954-01-01T00:00:00.000Z","1955-01-01T00:00:00.000Z","1956-01-01T00:00:00.000Z","1957-01-01T00:00:00.000Z","1958-01-01T00:00:00.000Z","1959-01-01T00:00:00.000Z","1960-01-01T00:00:00.000Z","1961-01-01T00:00:00.000Z","1962-01-01T00:00:00.000Z","1963-01-01T00:00:00.000Z","1964-01-01T00:00:00.000Z","1965-01-01T00:00:00.000Z","1966-01-01T00:00:00.000Z","1967-01-01T00:00:00.000Z","1968-01-01T00:00:00.000Z","1969-01-01T00:00:00.000Z","1970-01-01T00:00:00.000Z","1971-01-01T00:00:00.000Z"],[49.9,52.3,49.4,51.1,49.4,47.9,49.8,50.9,49.3,51.9,50.8,49.6,49.3,50.6,48.4,50.7,50.9,50.6,51.5,52.8,51.8,51.1,49.8,50.2,50.4,51.6,51.8,50.9,48.8,51.7,51,50.6,51.7,51.5,52.1,51.3,51,54,51.4,52.7,53.1,54.6,52,52,50.9,52.6,50.2,52.6,51.6,51.9,50.5,50.9,51.7,51.4,51.7,50.8,51.9,51.8,51.9,53]],"fixedtz":false,"tzone":"UTC"},"evals":[],"jsHooks":[]}
```
