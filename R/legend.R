#' dygraph legend
#'
#' Configure options for the dygraph series legend.
#'
#' @param dygraph Dygraph to configure legend options for.
#' @param show When to display the legend. Specify "always" to always show the
#'   legend. Specify "onmouseover" to only display it when a user mouses over
#'   the chart. Specify "follow" to have the legend show as overlay to the chart
#'   which follows the mouse. The default behavior is "auto", which results in
#'   "always" when more than one series is plotted and "onmouseover" when only a
#'   single series is plotted.
#' @param width Width (in pixels) of the div which shows the legend.
#' @param showZeroValues Show zero value labels in the legend.
#' @param labelsDiv Show data labels in an external div, rather than on the
#'   graph. This value should be a div element id.
#' @param labelsSeparateLines Put a <br/> between lines in the label string.
#'   Often used in conjunction with \code{labelsDiv}.
#' @param hideOnMouseOut Whether to hide the legend when the mouse leaves the
#'   chart area. This option applies when \code{show} is set to "onmouseover".
#'   Note that this also affects the hiding of the \code{\link{dyHighlight}} on
#'   mouse out.
#' @param formatter JavaScript function (provided as a string) which returns the
#'   HTML to display in the legend, replacing the default legend content. The
#'   function is passed a single \code{data} argument, described in the "Custom
#'   legend formatters" section below. As it replaces the default content
#'   entirely, the function is responsible for honouring any styling
#'   preferences such as \code{labelsSeparateLines}. Ignored when \code{show =
#'   "never"}.
#' @param legendFollowOffsetX Number of pixels to use as horizontal offset from
#'   the point for a “floating” legend ("follow" mode). This should be positive
#'   (to the right) because the legend flips over to the left side if it’s too
#'   wide.
#' @param legendFollowOffsetY Number of pixels to use as vertical offset from
#'   the point for a “floating” legend ("follow" mode).
#'
#' @section Custom legend formatters: The \code{data} object passed to
#'   \code{formatter} has the following fields:
#'   \describe{
#'     \item{\code{x}, \code{xHTML}}{The x value of the selected point and its
#'       formatted HTML. Both are \code{undefined} when nothing is selected
#'       (e.g. when the mouse is outside the chart and \code{show = "always"}),
#'       so the function should handle that case, typically by listing the
#'       series names.}
#'     \item{\code{i}}{The row index of the selected point, or \code{null} when
#'       nothing is selected.}
#'     \item{\code{series}}{An array with one element per series, each with
#'       \code{label}, \code{labelHTML} (the HTML-escaped label), \code{color},
#'       \code{dashHTML} (an HTML snippet showing the series' line style) and
#'       \code{isVisible}. When a point is selected, each element also has
#'       \code{y}, \code{yHTML} (the formatted value) and, for the series under
#'       the mouse, \code{isHighlighted}.}
#'     \item{\code{dygraph}}{The dygraph object itself.}
#'   }
#'   The function is also called with \code{this} set to the dygraph object.
#'
#' @return A dygraph with customized legend options
#'
#' @examples
#' library(dygraphs)
#'
#' dygraph(nhtemp, main = "New Haven Temperatures") %>%
#'   dySeries("V1", label = "Temperature (F)") %>%
#'   dyLegend(show = "always", hideOnMouseOut = FALSE)
#'
#' # A custom legend with each series on its own line and the highlighted
#' # series in bold
#' lungDeaths <- cbind(mdeaths, fdeaths)
#' dygraph(lungDeaths, main = "Deaths from Lung Disease (UK)") %>%
#'   dyHighlight() %>%
#'   dyLegend(show = "always", formatter = "
#'     function(data) {
#'       if (data.x == null) {
#'         return data.series.map(function(s) {
#'           return s.dashHTML + ' ' + s.labelHTML;
#'         }).join('<br>');
#'       }
#'       var html = '<b>' + data.xHTML + '</b>';
#'       data.series.forEach(function(s) {
#'         if (!s.isVisible || s.yHTML == null) return;
#'         var line = s.dashHTML + ' ' + s.labelHTML + ': ' + s.yHTML;
#'         if (s.isHighlighted) line = '<b>' + line + '</b>';
#'         html += '<br>' + line;
#'       });
#'       return html;
#'     }")
#' @note See the
#'   \href{https://rstudio.github.io/dygraphs/gallery-plot-labels.html}{online
#'   documentation} for additional details and examples.
#'
#' @export
dyLegend <- function(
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
) {
  legend <- list()
  legend$legend <- match.arg(show)
  if (legend$legend == "never") {
    legend$legend <- NULL
    legend$showLabelsOnHighlight <- FALSE
    # a custom formatter would bypass showLabelsOnHighlight
    formatter <- NULL
  }
  legend$labelsDivWidth <- width
  legend$labelsShowZeroValues <- showZeroValues
  legend$labelsDiv <- labelsDiv
  legend$labelsSeparateLines <- labelsSeparateLines
  legend$hideOverlayOnMouseOut <- hideOnMouseOut
  legend$legendFormatter <- JS(formatter)
  legend$legendFollowOffsetX <- legendFollowOffsetX
  legend$legendFollowOffsetY <- legendFollowOffsetY

  # merge legend
  dygraph$x$attrs <- mergeLists(dygraph$x$attrs, legend)

  # return modified dygraph
  dygraph
}
