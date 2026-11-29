# Labels & Legends

## Labels

You can add labels to a dygraph using the `main`, `ylab` and `xlab`
arguments. For example:

``` r

dygraph(discoveries,
  main = "Important Discoveries",
  ylab = "Discoveries / Year"
)
```

It’s also possible to specify labels as part of a
[`dyAxis()`](https://rstudio.github.io/dygraphs/reference/dyAxis.md)
definition. For example:

``` r

dygraph(discoveries, main = "Important Discoveries") |>
  dyAxis("y", label = "Discoveries / Year")
```

The appearance of labels can be customized extensively using CSS. See
the [CSS Label
Styling](https://rstudio.github.io/dygraphs/articles/gallery-css-styling.md)
article for additional details.

## Legends

There are several options available for customizing the appearance and
behavior of the plot legend. By default the legend always appears when
there are multiple series and only appears on mouseover when there is a
single series. By default the legend shows point values when the mouse
is over the graph but not when the mouse leaves.

Here we override both of these defaults ensuring that the legend is
always visible and that point values are still displayed even after the
mouse leaves the plot:

``` r

dygraph(nhtemp, main = "New Haven Temperatures") |>
  dySeries("V1", label = "Temperature (F)") |>
  dyLegend(show = "always", hideOnMouseOut = FALSE)
```

Here we enable “follow” mode which will show the legend overlaid on the
plot (near the mouse) only when the mouse is over a point:

``` r

dygraph(nhtemp, main = "New Haven Temperatures") |>
  dySeries("V1", label = "Temperature (F)") |>
  dyLegend(show = "follow")
```

The position of the “follow” legend relative to the mouse can be
adjusted with `legendFollowOffsetX` and `legendFollowOffsetY` (in
pixels). For example, to show the legend just below and to the right of
the point:

``` r

dygraph(nhtemp, main = "New Haven Temperatures") |>
  dySeries("V1", label = "Temperature (F)") |>
  dyLegend(show = "follow", legendFollowOffsetX = 10, legendFollowOffsetY = 10)
```

When you have several data series sometime the legend mouse-over wraps
to a second line. To avoid this you can set the legend width to
something wider than the default of 250 pixels. For example:

``` r

lungDeaths <- cbind(ldeaths, mdeaths, fdeaths)
dygraph(lungDeaths, main = "Deaths from Lung Disease (UK)") |>
  dyLegend(width = 400)
```

### Custom legend formatters

For complete control over the legend’s content you can supply your own
JavaScript function via the `formatter` argument. The function receives
a `data` object describing the current selection and returns the HTML to
display. The most useful fields are:

- `data.x` / `data.xHTML`: the selected x value and its formatted HTML.
  Both are `undefined` when nothing is selected (for example when the
  mouse is outside the chart and `show = "always"`), so your function
  should handle that case.
- `data.series`: one entry per series, each with `labelHTML`, `color`,
  `dashHTML` (a small sample of the series’ line style) and `isVisible`.
  When a point is selected each entry also has `yHTML` (the formatted
  value) and, for the series under the mouse, `isHighlighted`.
- `data.i`: the row index of the selected point.

Here the legend lists each series on its own line and shows the series
under the mouse in bold:

``` r

dygraph(lungDeaths, main = "Deaths from Lung Disease (UK)") |>
  dyHighlight() |>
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
```

Because the formatter replaces the default legend entirely, options that
only affect the default content (such as `labelsSeparateLines`) have no
effect unless your function implements them.
