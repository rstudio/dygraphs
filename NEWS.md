# dygraphs (development version)

* Fix bug which incorrectly formatted dates in non-glibc systems (e.g. OpenBSD)

* Updated the bundled dygraphs JavaScript library from 1.1.1 to 2.2.2. A
  compatibility shim restores the 1.x globals (e.g. `Dygraph.Interaction`,
  `Dygraph.createIterator`, `Dygraph.TICK_PLACEMENT`) used by the package's
  plotters and plugins. The `labelsDivWidth` (`dyLegend(width)`) and
  `axisLabelColor` options, which dygraphs 2.x dropped, are now applied via
  CSS.

* `dyLegend()` gains a `formatter` argument for supplying a custom JavaScript
  legend formatter (dygraphs' `legendFormatter` option), giving full control
  over the legend's content.

* `dyAxis(logscale = )` now applies to the named axis only, so the y and y2
  axes can use different scales (e.g. a linear y axis alongside a log-scale y2
  axis). Previously, setting `logscale` on either y axis put both in log scale.

* `dyLegend()` gains `legendFollowOffsetX` and `legendFollowOffsetY` to
  control where the legend is placed relative to the mouse when
  `show = "follow"`.

* `dyRangeSelector()` gains arguments to style every part of the range
  selector: `gradientColor` and `lineWidth` for the mini plot, `alpha` and
  `veilColor` for the veil over the unselected range, and
  `backgroundStrokeColor`, `backgroundLineWidth`, `foregroundStrokeColor` and
  `foregroundLineWidth` for its outlines.

* `dyHighlight()` gains `highlightSeriesBackgroundColor` to set the colour the
  background fades to when a series is highlighted, which is useful for charts
  with dark backgrounds.

* `dyCrosshair()` gains a `strokeStyle` argument to set the colour of the
  crosshair.

* `dyOptions()` gains `animateBackgroundFade`, to turn off the animated
  background fade when highlighting series, and `resizable`, to let users
  resize a chart by dragging its corner.

* The bundled crosshair, rebase and unzoom plugins have been updated to their
  dygraphs 2.2.2 versions. This fixes the crosshair being drawn outside the
  plot area in some edge cases.

* `dyAxis()` gains a `drawAxis` argument to hide any individual axis, including
  the secondary y axis. Relatedly, `dyOptions()` now only sets `drawXAxis` and
  `drawYAxis` when they're supplied, so a later `dyOptions()` call no longer
  re-shows an axis hidden with `dyAxis()`.

* The `ticker` argument of `dyAxis()` can now use dygraphs' built-in
  `"Dygraph.integerTicks"` ticker to only place ticks at whole numbers.

* `dyOptions()` gains `pixelRatio` to override the resolution charts are drawn
  at. Lowering it (e.g. to 1) can make large charts faster to draw on high-DPI
  and mobile screens, at the expense of sharpness.

# dygraphs 1.1.1.7

* Added the ability for multiple series have different point shapes 

# dygraphs 1.1.1.6

* Fix bug which prevented accessing dygraph object in HTMLWidget (#196)

# dygraphs 1.1.1.5

* Added pointShape parameter to `dyOptions()` and `dySeries()` function to set point shapes
  other than dots

* Updated `dyPlugin()` behavior to merge same plugin's options for every repeated
  function call

# dygraphs 1.1.1.4

* Added `dyRibbon()` for creating horizontal band of colors to visualize categorical
  variables

* Added `dyRebase()` for creating straw broom charts

* Updated `dyCandlestick()` with parameter to compress data by time periods

* Handle display of quarterly scales via moment-quarter plugin

* Make `dyUnzoom()` and `dyCrosshair()` available as package functions

# dygraphs 1.1.1.3

* Added `dyCandlestick()` for creating candlestick/OHLC style charts 

* Added `dyPlotter()` for defining custom plotters

* Added Shiny callbacks that react when the user clicks on the graph

* Support for non-date values in shiny input bindings (#132)

* Don't call shiny input bindings if they aren't yet available 

# dygraphs 1.1.1.2 

* Fix for shiny input binding regression introduced in move to instance
  bound widgets (#123)

# dygraphs 1.1.1-1

* Create shiny input binding after dygraph is created (#121)

* Reflect color in `dyEvent()` text label (#122)

# dygraphs 1.1.1.0

* New `dyPlugin()` function for including dygraphs plugins

* Properly handle NULL `dyEvent()` label (#112)

* Handle milliseconds in time events (#85)

* Add elementId parameter to dygraph function to specify explicit elementId

* Implement factory method so dygraph is addressable from widget instance:
  e.g. HTMLWidgets.getInstance(document.getElementById('mywidget')).dygraph

# dygraphs 0.9

* Handle vector data in `dyEvent()`

* Don't do sizeChanged polling (no longer required)

* Option to disable y-axis touch events on mobile devices

# dygraphs 0.8

* Manage visibility of dygraphs in all types of boostrap tab panes

* Call widget.resize whenever parent size changes

# dygraphs 0.7

* Ensure that dygraphs are shown properly in R Markdown tabsets 

* Ensure that dygraphs are shown properly in reveal.js presentations

* Fix bug which prevented custom plotters from working in `dySeries()`

# dygraphs 0.6

* Add support for plotting data with a numeric x-axis (previously only time series
  data was accepted).

* Add new logscale option for numeric x-axis.

* Add stemPlot option to `dyOptions()` and `dySeries()`.

# dygraphs 0.5

* Update embedded dygraphs to version 1.1

* Add support for show='follow' to `dyLegend()`

* Add labelsUTC option to `dyOptions()`

* Change default x axis label width to 60 (necessitated by changes to default
  dygraphs 1.1 x-axis year formatting)

* Allow explicit specification of series periodicity when creating a dygraph 

# dygraphs 0.4.5

* Correct serialization of dates with year < 1000

* Add axis argument to `dyShading()` for horizontal shading

* Add dyLimit function for drawing horizontal limit lines

* Add retainDateWindow option for more flexibility as to whether
  the user data window (zoom level) is retained when updating
  data and/or options for an existing dygraph.
  
* Fix infinite redraw issue which occurred with shiny uiOutput
  and grouped dygraphs.
  
* Fix failure to update shiny date range input after graph is 
  re-rendered based on new data or options.

# dygraphs 0.4.3

* Support dynamic updating (i.e. for Shiny reactive outputs) for all dygraphs
  properties (destroy and rebuild the entire dygraph on renderValue)
  
* Fix an axis value issue that occurred with seconds and useDataTimezone

* Fix issue where dygraph in ioslides didn't display on slide entry

# dygraphs 0.4.2

* Fix bug with specification of multiple series colors

# dygraphs 0.4.1

* Add useDataTimezone option to enable time display using the underlying
  xts timezone rather than the timezone of the client workstation.
  
* Add Shiny input binding for the currently selected dateWindow

* Fix bug with incorrect formatting of ISO8601 dates on Windows

* Fix bug which caused specification of only a single custom color to fail

* Add explicit showRoller option to `dyRoller()` function

# dygraphs 0.3.3

Initial release to CRAN

