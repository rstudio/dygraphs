# Changelog

## dygraphs (development version)

### dygraphs JavaScript library 2.2.2

- The bundled dygraphs JavaScript library has been updated from 1.1.1 to
  2.2.2, the first update in many years. Most charts look and behave
  exactly as before, but see “Breaking changes” below.

### Breaking changes

- dygraphs 2.x changes some interactive behaviour:

  - Double-clicking a chart now zooms all the way out, ignoring any
    `valueRange` set with
    [`dyAxis()`](https://rstudio.github.io/dygraphs/reference/dyAxis.md).

  - The legend in `dyLegend(show = "follow")` is positioned slightly
    differently. Use the new `legendFollowOffsetX` and
    `legendFollowOffsetY` arguments to adjust it.

  - Internet Explorer 10 and earlier are no longer supported.

- Custom JavaScript passed to dygraphs (e.g. callbacks, formatters or
  tickers supplied via `JS()`, or third-party plugins) that relies on
  dygraphs 1.x internals may need updating. A compatibility shim
  restores the 1.x globals used by this package’s own plotters and
  plugins (e.g. `Dygraph.Interaction`, `Dygraph.createIterator`,
  `Dygraph.TICK_PLACEMENT`, `DygraphLayout` and
  `DygraphCanvasRenderer`), which also covers the most common uses in
  user code.

- `dyAxis(logscale = )` now applies to the named axis only, so the y and
  y2 axes can use different scales. Previously, setting `logscale` on
  either y axis put both in log scale; use `dyOptions(logscale = TRUE)`
  for that.

### New features

- [`dyAxis()`](https://rstudio.github.io/dygraphs/reference/dyAxis.md):

  - Gains `drawAxis` to hide any individual axis, including the
    secondary y axis.

  - The `ticker` argument can now use dygraphs’ built-in
    `"Dygraph.integerTicks"` ticker to only place ticks at whole
    numbers.

- [`dyLegend()`](https://rstudio.github.io/dygraphs/reference/dyLegend.md):

  - Gains `formatter` for supplying a custom JavaScript legend formatter
    (dygraphs’ `legendFormatter` option), giving full control over the
    legend’s content.

  - Gains `legendFollowOffsetX` and `legendFollowOffsetY` to control
    where the legend is placed relative to the mouse when
    `show = "follow"`.

- [`dyRangeSelector()`](https://rstudio.github.io/dygraphs/reference/dyRangeSelector.md)
  gains arguments to style every part of the range selector:
  `gradientColor` and `lineWidth` for the mini plot, `alpha` and
  `veilColor` for the veil over the unselected range, and
  `backgroundStrokeColor`, `backgroundLineWidth`,
  `foregroundStrokeColor` and `foregroundLineWidth` for its outlines.

- [`dyHighlight()`](https://rstudio.github.io/dygraphs/reference/dyHighlight.md)
  gains `highlightSeriesBackgroundColor` to set the colour the
  background fades to when a series is highlighted, which is useful for
  charts with dark backgrounds.

- [`dyOptions()`](https://rstudio.github.io/dygraphs/reference/dyOptions.md):

  - Gains `animateBackgroundFade` to turn off the animated background
    fade when highlighting series.

  - Gains `resizable` to let users resize a chart by dragging its
    corner.

  - Gains `pixelRatio` to override the resolution charts are drawn at.
    Lowering it (e.g. to 1) can make large charts faster to draw on
    high-DPI and mobile screens, at the expense of sharpness.

- [`dyCrosshair()`](https://rstudio.github.io/dygraphs/reference/dyCrosshair.md)
  gains `strokeStyle` to set the colour of the crosshair.

### Minor improvements and bug fixes

- The bundled crosshair, rebase and unzoom plugins have been updated to
  their dygraphs 2.2.2 versions. This fixes the crosshair being drawn
  outside the plot area in some edge cases.

- `dyLegend(width = )` and the `axisLabelColor` argument of
  [`dyOptions()`](https://rstudio.github.io/dygraphs/reference/dyOptions.md)
  and
  [`dyAxis()`](https://rstudio.github.io/dygraphs/reference/dyAxis.md)
  continue to work, despite dygraphs 2.x dropping the underlying
  options; they are now applied via CSS.

- [`dyOptions()`](https://rstudio.github.io/dygraphs/reference/dyOptions.md)
  now only sets `drawXAxis` and `drawYAxis` when they’re supplied, so a
  later
  [`dyOptions()`](https://rstudio.github.io/dygraphs/reference/dyOptions.md)
  call no longer re-shows an axis hidden with
  `dyAxis(drawAxis = FALSE)`.

- Fix bug which incorrectly formatted dates in non-glibc systems (e.g.
  OpenBSD).

## dygraphs 1.1.1.7

- Added the ability for multiple series have different point shapes

## dygraphs 1.1.1.6

CRAN release: 2018-07-11

- Fix bug which prevented accessing dygraph object in HTMLWidget
  ([\#196](https://github.com/rstudio/dygraphs/issues/196))

## dygraphs 1.1.1.5

CRAN release: 2018-06-28

- Added pointShape parameter to
  [`dyOptions()`](https://rstudio.github.io/dygraphs/reference/dyOptions.md)
  and
  [`dySeries()`](https://rstudio.github.io/dygraphs/reference/dySeries.md)
  function to set point shapes other than dots

- Updated
  [`dyPlugin()`](https://rstudio.github.io/dygraphs/reference/dyPlugin.md)
  behavior to merge same plugin’s options for every repeated function
  call

## dygraphs 1.1.1.4

CRAN release: 2017-01-04

- Added
  [`dyRibbon()`](https://rstudio.github.io/dygraphs/reference/dyRibbon.md)
  for creating horizontal band of colors to visualize categorical
  variables

- Added
  [`dyRebase()`](https://rstudio.github.io/dygraphs/reference/dyRebase.md)
  for creating straw broom charts

- Updated
  [`dyCandlestick()`](https://rstudio.github.io/dygraphs/reference/Plotters.md)
  with parameter to compress data by time periods

- Handle display of quarterly scales via moment-quarter plugin

- Make
  [`dyUnzoom()`](https://rstudio.github.io/dygraphs/reference/dyUnzoom.md)
  and
  [`dyCrosshair()`](https://rstudio.github.io/dygraphs/reference/dyCrosshair.md)
  available as package functions

## dygraphs 1.1.1.3

CRAN release: 2016-11-09

- Added
  [`dyCandlestick()`](https://rstudio.github.io/dygraphs/reference/Plotters.md)
  for creating candlestick/OHLC style charts

- Added
  [`dyPlotter()`](https://rstudio.github.io/dygraphs/reference/dyPlotter.md)
  for defining custom plotters

- Added Shiny callbacks that react when the user clicks on the graph

- Support for non-date values in shiny input bindings
  ([\#132](https://github.com/rstudio/dygraphs/issues/132))

- Don’t call shiny input bindings if they aren’t yet available

## dygraphs 1.1.1.2

CRAN release: 2016-09-14

- Fix for shiny input binding regression introduced in move to instance
  bound widgets
  ([\#123](https://github.com/rstudio/dygraphs/issues/123))

## dygraphs 1.1.1-1

CRAN release: 2016-08-06

- Create shiny input binding after dygraph is created
  ([\#121](https://github.com/rstudio/dygraphs/issues/121))

- Reflect color in
  [`dyEvent()`](https://rstudio.github.io/dygraphs/reference/dyEvent.md)
  text label ([\#122](https://github.com/rstudio/dygraphs/issues/122))

## dygraphs 1.1.1.0

CRAN release: 2016-08-01

- New
  [`dyPlugin()`](https://rstudio.github.io/dygraphs/reference/dyPlugin.md)
  function for including dygraphs plugins

- Properly handle NULL
  [`dyEvent()`](https://rstudio.github.io/dygraphs/reference/dyEvent.md)
  label ([\#112](https://github.com/rstudio/dygraphs/issues/112))

- Handle milliseconds in time events
  ([\#85](https://github.com/rstudio/dygraphs/issues/85))

- Add elementId parameter to dygraph function to specify explicit
  elementId

- Implement factory method so dygraph is addressable from widget
  instance:
  e.g. HTMLWidgets.getInstance(document.getElementById(‘mywidget’)).dygraph

## dygraphs 0.9

CRAN release: 2016-04-24

- Handle vector data in
  [`dyEvent()`](https://rstudio.github.io/dygraphs/reference/dyEvent.md)

- Don’t do sizeChanged polling (no longer required)

- Option to disable y-axis touch events on mobile devices

## dygraphs 0.8

CRAN release: 2016-03-09

- Manage visibility of dygraphs in all types of boostrap tab panes

- Call widget.resize whenever parent size changes

## dygraphs 0.7

CRAN release: 2016-02-03

- Ensure that dygraphs are shown properly in R Markdown tabsets

- Ensure that dygraphs are shown properly in reveal.js presentations

- Fix bug which prevented custom plotters from working in
  [`dySeries()`](https://rstudio.github.io/dygraphs/reference/dySeries.md)

## dygraphs 0.6

CRAN release: 2015-12-21

- Add support for plotting data with a numeric x-axis (previously only
  time series data was accepted).

- Add new logscale option for numeric x-axis.

- Add stemPlot option to
  [`dyOptions()`](https://rstudio.github.io/dygraphs/reference/dyOptions.md)
  and
  [`dySeries()`](https://rstudio.github.io/dygraphs/reference/dySeries.md).

## dygraphs 0.5

CRAN release: 2015-10-20

- Update embedded dygraphs to version 1.1

- Add support for show=‘follow’ to
  [`dyLegend()`](https://rstudio.github.io/dygraphs/reference/dyLegend.md)

- Add labelsUTC option to
  [`dyOptions()`](https://rstudio.github.io/dygraphs/reference/dyOptions.md)

- Change default x axis label width to 60 (necessitated by changes to
  default dygraphs 1.1 x-axis year formatting)

- Allow explicit specification of series periodicity when creating a
  dygraph

## dygraphs 0.4.5

CRAN release: 2015-06-11

- Correct serialization of dates with year \< 1000

- Add axis argument to
  [`dyShading()`](https://rstudio.github.io/dygraphs/reference/dyShading.md)
  for horizontal shading

- Add dyLimit function for drawing horizontal limit lines

- Add retainDateWindow option for more flexibility as to whether the
  user data window (zoom level) is retained when updating data and/or
  options for an existing dygraph.

- Fix infinite redraw issue which occurred with shiny uiOutput and
  grouped dygraphs.

- Fix failure to update shiny date range input after graph is
  re-rendered based on new data or options.

## dygraphs 0.4.3

CRAN release: 2015-04-07

- Support dynamic updating (i.e. for Shiny reactive outputs) for all
  dygraphs properties (destroy and rebuild the entire dygraph on
  renderValue)

- Fix an axis value issue that occurred with seconds and useDataTimezone

- Fix issue where dygraph in ioslides didn’t display on slide entry

## dygraphs 0.4.2

CRAN release: 2015-03-04

- Fix bug with specification of multiple series colors

## dygraphs 0.4.1

CRAN release: 2015-01-26

- Add useDataTimezone option to enable time display using the underlying
  xts timezone rather than the timezone of the client workstation.

- Add Shiny input binding for the currently selected dateWindow

- Fix bug with incorrect formatting of ISO8601 dates on Windows

- Fix bug which caused specification of only a single custom color to
  fail

- Add explicit showRoller option to
  [`dyRoller()`](https://rstudio.github.io/dygraphs/reference/dyRoller.md)
  function

## dygraphs 0.3.3

CRAN release: 2014-12-23

Initial release to CRAN
