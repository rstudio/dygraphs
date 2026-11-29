# dygraph legend

Configure options for the dygraph series legend.

## Usage

``` r
dyLegend(
  dygraph,
  show = c("auto", "always", "onmouseover", "follow", "never"),
  width = 250,
  showZeroValues = TRUE,
  labelsDiv = NULL,
  labelsSeparateLines = FALSE,
  hideOnMouseOut = TRUE,
  legendFollowOffsetX = 50,
  legendFollowOffsetY = -50,
  formatter = NULL
)
```

## Arguments

- dygraph:

  Dygraph to configure legend options for.

- show:

  When to display the legend. Specify "always" to always show the
  legend. Specify "onmouseover" to only display it when a user mouses
  over the chart. Specify "follow" to have the legend show as overlay to
  the chart which follows the mouse. The default behavior is "auto",
  which results in "always" when more than one series is plotted and
  "onmouseover" when only a single series is plotted.

- width:

  Width (in pixels) of the div which shows the legend.

- showZeroValues:

  Show zero value labels in the legend.

- labelsDiv:

  Show data labels in an external div, rather than on the graph. This
  value should be a div element id.

- labelsSeparateLines:

  Put a \<br/\> between lines in the label string. Often used in
  conjunction with `labelsDiv`.

- hideOnMouseOut:

  Whether to hide the legend when the mouse leaves the chart area. This
  option applies when `show` is set to "onmouseover". Note that this
  also affects the hiding of the
  [`dyHighlight`](https://rstudio.github.io/dygraphs/reference/dyHighlight.md)
  on mouse out.

- legendFollowOffsetX:

  Number of pixels to use as horizontal offset from the point for a
  “floating” legend ("follow" mode). This should be positive (to the
  right) because the legend flips over to the left side if it’s too
  wide.

- legendFollowOffsetY:

  Number of pixels to use as vertical offset from the point for a
  “floating” legend ("follow" mode).

- formatter:

  JavaScript function (provided as a string) which returns the HTML to
  display in the legend, replacing the default legend content. The
  function is passed a single `data` argument, described in the "Custom
  legend formatters" section below. As it replaces the default content
  entirely, the function is responsible for honouring any styling
  preferences such as `labelsSeparateLines`. Ignored when
  `show = "never"`.

## Value

A dygraph with customized legend options

## Note

See the [online
documentation](https://rstudio.github.io/dygraphs/gallery-plot-labels.html)
for additional details and examples.

## Custom legend formatters

The `data` object passed to `formatter` has the following fields:

- `x`, `xHTML`:

  The x value of the selected point and its formatted HTML. Both are
  `undefined` when nothing is selected (e.g. when the mouse is outside
  the chart and `show = "always"`), so the function should handle that
  case, typically by listing the series names.

- `i`:

  The row index of the selected point, or `null` when nothing is
  selected.

- `series`:

  An array with one element per series, each with `label`, `labelHTML`
  (the HTML-escaped label), `color`, `dashHTML` (an HTML snippet showing
  the series' line style) and `isVisible`. When a point is selected,
  each element also has `y`, `yHTML` (the formatted value) and, for the
  series under the mouse, `isHighlighted`.

- `dygraph`:

  The dygraph object itself.

The function is also called with `this` set to the dygraph object.

## Examples

``` r
library(dygraphs)

dygraph(nhtemp, main = "New Haven Temperatures") %>%
  dySeries("V1", label = "Temperature (F)") %>%
  dyLegend(show = "always", hideOnMouseOut = FALSE)

{"x":{"attrs":{"title":"New Haven Temperatures","labels":["year","Temperature (F)"],"retainDateWindow":false,"axes":{"x":{"pixelsPerLabel":60}},"series":{"Temperature (F)":{"axis":"y"}},"legend":"always","labelsDivWidth":250,"labelsShowZeroValues":true,"labelsSeparateLines":false,"hideOverlayOnMouseOut":false,"legendFollowOffsetX":50,"legendFollowOffsetY":-50},"scale":"yearly","annotations":[],"shadings":[],"events":[],"format":"date","data":[["1912-01-01T00:00:00.000Z","1913-01-01T00:00:00.000Z","1914-01-01T00:00:00.000Z","1915-01-01T00:00:00.000Z","1916-01-01T00:00:00.000Z","1917-01-01T00:00:00.000Z","1918-01-01T00:00:00.000Z","1919-01-01T00:00:00.000Z","1920-01-01T00:00:00.000Z","1921-01-01T00:00:00.000Z","1922-01-01T00:00:00.000Z","1923-01-01T00:00:00.000Z","1924-01-01T00:00:00.000Z","1925-01-01T00:00:00.000Z","1926-01-01T00:00:00.000Z","1927-01-01T00:00:00.000Z","1928-01-01T00:00:00.000Z","1929-01-01T00:00:00.000Z","1930-01-01T00:00:00.000Z","1931-01-01T00:00:00.000Z","1932-01-01T00:00:00.000Z","1933-01-01T00:00:00.000Z","1934-01-01T00:00:00.000Z","1935-01-01T00:00:00.000Z","1936-01-01T00:00:00.000Z","1937-01-01T00:00:00.000Z","1938-01-01T00:00:00.000Z","1939-01-01T00:00:00.000Z","1940-01-01T00:00:00.000Z","1941-01-01T00:00:00.000Z","1942-01-01T00:00:00.000Z","1943-01-01T00:00:00.000Z","1944-01-01T00:00:00.000Z","1945-01-01T00:00:00.000Z","1946-01-01T00:00:00.000Z","1947-01-01T00:00:00.000Z","1948-01-01T00:00:00.000Z","1949-01-01T00:00:00.000Z","1950-01-01T00:00:00.000Z","1951-01-01T00:00:00.000Z","1952-01-01T00:00:00.000Z","1953-01-01T00:00:00.000Z","1954-01-01T00:00:00.000Z","1955-01-01T00:00:00.000Z","1956-01-01T00:00:00.000Z","1957-01-01T00:00:00.000Z","1958-01-01T00:00:00.000Z","1959-01-01T00:00:00.000Z","1960-01-01T00:00:00.000Z","1961-01-01T00:00:00.000Z","1962-01-01T00:00:00.000Z","1963-01-01T00:00:00.000Z","1964-01-01T00:00:00.000Z","1965-01-01T00:00:00.000Z","1966-01-01T00:00:00.000Z","1967-01-01T00:00:00.000Z","1968-01-01T00:00:00.000Z","1969-01-01T00:00:00.000Z","1970-01-01T00:00:00.000Z","1971-01-01T00:00:00.000Z"],[49.9,52.3,49.4,51.1,49.4,47.9,49.8,50.9,49.3,51.9,50.8,49.6,49.3,50.6,48.4,50.7,50.9,50.6,51.5,52.8,51.8,51.1,49.8,50.2,50.4,51.6,51.8,50.9,48.8,51.7,51,50.6,51.7,51.5,52.1,51.3,51,54,51.4,52.7,53.1,54.6,52,52,50.9,52.6,50.2,52.6,51.6,51.9,50.5,50.9,51.7,51.4,51.7,50.8,51.9,51.8,51.9,53]]},"evals":[],"jsHooks":[]}
# A custom legend with each series on its own line and the highlighted
# series in bold
lungDeaths <- cbind(mdeaths, fdeaths)
dygraph(lungDeaths, main = "Deaths from Lung Disease (UK)") %>%
  dyHighlight() %>%
  dyLegend(show = "always", formatter = "
    function(data) {
      if (data.x == null) {
        return data.series.map(function(s) {
          return s.dashHTML + ' ' + s.labelHTML;
        }).join('<br>');
      }
      var html = '<b>' + data.xHTML + '</b>';
      data.series.forEach(function(s) {
        if (!s.isVisible || s.yHTML == null) return;
        var line = s.dashHTML + ' ' + s.labelHTML + ': ' + s.yHTML;
        if (s.isHighlighted) line = '<b>' + line + '</b>';
        html += '<br>' + line;
      });
      return html;
    }")

{"x":{"attrs":{"title":"Deaths from Lung Disease (UK)","labels":["month","mdeaths","fdeaths"],"retainDateWindow":false,"axes":{"x":{"pixelsPerLabel":60}},"highlightCircleSize":3,"highlightSeriesBackgroundAlpha":0.5,"highlightSeriesBackgroundColor":"#FFFFFF","highlightSeriesOpts":[],"legend":"always","labelsDivWidth":250,"labelsShowZeroValues":true,"labelsSeparateLines":false,"hideOverlayOnMouseOut":true,"legendFormatter":"\n    function(data) {\n      if (data.x == null) {\n        return data.series.map(function(s) {\n          return s.dashHTML + ' ' + s.labelHTML;\n        }).join('<br>');\n      }\n      var html = '<b>' + data.xHTML + '<\/b>';\n      data.series.forEach(function(s) {\n        if (!s.isVisible || s.yHTML == null) return;\n        var line = s.dashHTML + ' ' + s.labelHTML + ': ' + s.yHTML;\n        if (s.isHighlighted) line = '<b>' + line + '<\/b>';\n        html += '<br>' + line;\n      });\n      return html;\n    }","legendFollowOffsetX":50,"legendFollowOffsetY":-50},"scale":"monthly","annotations":[],"shadings":[],"events":[],"format":"date","data":[["1974-01-01T00:00:00.000Z","1974-02-01T00:00:00.000Z","1974-03-01T00:00:00.000Z","1974-04-01T00:00:00.000Z","1974-05-01T00:00:00.000Z","1974-06-01T00:00:00.000Z","1974-07-01T00:00:00.000Z","1974-08-01T00:00:00.000Z","1974-09-01T00:00:00.000Z","1974-10-01T00:00:00.000Z","1974-11-01T00:00:00.000Z","1974-12-01T00:00:00.000Z","1975-01-01T00:00:00.000Z","1975-02-01T00:00:00.000Z","1975-03-01T00:00:00.000Z","1975-04-01T00:00:00.000Z","1975-05-01T00:00:00.000Z","1975-06-01T00:00:00.000Z","1975-07-01T00:00:00.000Z","1975-08-01T00:00:00.000Z","1975-09-01T00:00:00.000Z","1975-10-01T00:00:00.000Z","1975-11-01T00:00:00.000Z","1975-12-01T00:00:00.000Z","1976-01-01T00:00:00.000Z","1976-02-01T00:00:00.000Z","1976-03-01T00:00:00.000Z","1976-04-01T00:00:00.000Z","1976-05-01T00:00:00.000Z","1976-06-01T00:00:00.000Z","1976-07-01T00:00:00.000Z","1976-08-01T00:00:00.000Z","1976-09-01T00:00:00.000Z","1976-10-01T00:00:00.000Z","1976-11-01T00:00:00.000Z","1976-12-01T00:00:00.000Z","1977-01-01T00:00:00.000Z","1977-02-01T00:00:00.000Z","1977-03-01T00:00:00.000Z","1977-04-01T00:00:00.000Z","1977-05-01T00:00:00.000Z","1977-06-01T00:00:00.000Z","1977-07-01T00:00:00.000Z","1977-08-01T00:00:00.000Z","1977-09-01T00:00:00.000Z","1977-10-01T00:00:00.000Z","1977-11-01T00:00:00.000Z","1977-12-01T00:00:00.000Z","1978-01-01T00:00:00.000Z","1978-02-01T00:00:00.000Z","1978-03-01T00:00:00.000Z","1978-04-01T00:00:00.000Z","1978-05-01T00:00:00.000Z","1978-06-01T00:00:00.000Z","1978-07-01T00:00:00.000Z","1978-08-01T00:00:00.000Z","1978-09-01T00:00:00.000Z","1978-10-01T00:00:00.000Z","1978-11-01T00:00:00.000Z","1978-12-01T00:00:00.000Z","1979-01-01T00:00:00.000Z","1979-02-01T00:00:00.000Z","1979-03-01T00:00:00.000Z","1979-04-01T00:00:00.000Z","1979-05-01T00:00:00.000Z","1979-06-01T00:00:00.000Z","1979-07-01T00:00:00.000Z","1979-08-01T00:00:00.000Z","1979-09-01T00:00:00.000Z","1979-10-01T00:00:00.000Z","1979-11-01T00:00:00.000Z","1979-12-01T00:00:00.000Z"],[2134,1863,1877,1877,1492,1249,1280,1131,1209,1492,1621,1846,2103,2137,2153,1833,1403,1288,1186,1133,1053,1347,1545,2066,2020,2750,2283,1479,1189,1160,1113,970,999,1208,1467,2059,2240,1634,1722,1801,1246,1162,1087,1013,959,1179,1229,1655,2019,2284,1942,1423,1340,1187,1098,1004,970,1140,1110,1812,2263,1820,1846,1531,1215,1075,1056,975,940,1081,1294,1341],[901,689,827,677,522,406,441,393,387,582,578,666,830,752,785,664,467,438,421,412,343,440,531,771,767,1141,896,532,447,420,376,330,357,445,546,764,862,660,663,643,502,392,411,348,387,385,411,638,796,853,737,546,530,446,431,362,387,430,425,679,821,785,727,612,478,429,405,379,393,411,487,574]]},"evals":["attrs.legendFormatter"],"jsHooks":[]}
```
