#' dygraph interactive range selection and zooming
#'
#' Add a range selector to the bottom of the chart that allows users to pan and
#' zoom to various date ranges.
#'
#' @inheritParams dyOptions
#'
#' @param dygraph Dygraph to add range selector to
#'
#' @param dateWindow Initially zoom in on a section of the graph. Is a two
#'   element vector [earliest, latest], where earliest/latest objects
#'   convertible via \code{as.POSIXct}.
#'
#' @param alpha The transparency of the veil that is drawn over the unselected
#'   portions of the range selector mini plot. A value of 0 represents full
#'   transparency and the unselected portions of the mini plot will appear as
#'   normal. A value of 1 represents full opacity and the unselected portions of
#'   the mini plot will be hidden.
#'
#' @param height Height, in pixels, of the range selector widget.
#'
#' @param fillColor The range selector mini plot fill color. This can be of the
#'   form "#AABBCC" or "rgb(255,100,200)" or "yellow". You can also specify ""
#'   to turn off fill.
#'
#' @param strokeColor The range selector mini plot stroke color. This can be of
#'   the form "#AABBCC" or "rgb(255,100,200)" or "yellow". You can also specify
#'   "" to turn off stroke.
#'
#' @param gradientColor The top color for the range selector mini plot fill
#'   color gradient. This can be of the form "#AABBCC" or "rgb(255,100,200)" or
#'   "rgba(255,100,200,42)" or "yellow". You can also specify NULL or "" to
#'   disable the gradient and fill with one single color.
#'
#' @param lineWidth The width of the range selector mini plot line.
#'
#' @param veilColor The fillStyle for the veil of the range selector (e.g.
#'   "rgba(240, 240, 240, 0.6)"); if set, the `alpha` option is ignored.
#'
#' @param backgroundLineWidth The width of the lines below and on both sides of
#'   the range selector mini plot.
#'
#' @param backgroundStrokeColor The color of the lines below and on both sides
#'   of the range selector mini plot. This can be of the form "#AABBCC" or
#'   "rgb(255,100,200)" or "yellow".
#'
#' @param foregroundLineWidth The width the lines in the interactive layer of
#'   the range selector.
#'
#' @param foregroundStrokeColor The color of the lines in the interactive layer
#'   of the range selector. This can be of the form "#AABBCC" or
#'   "rgb(255,100,200)" or "yellow".
#'
#' @param keepMouseZoom Keep mouse zoom when adding a range selector
#'
#' @return A dygraph that displays a range selector
#'
#' @examples
#' library(dygraphs)
#'
#' dygraph(nhtemp, main = "New Haven Temperatures") %>%
#'   dyRangeSelector()
#'
#' dygraph(nhtemp, main = "New Haven Temperatures") %>%
#'   dyRangeSelector(dateWindow = c("1920-01-01", "1960-01-01"))
#'
#' dygraph(nhtemp, main = "New Haven Temperatures") %>%
#'   dyRangeSelector(height = 20, strokeColor = "")
#' @note See the
#' \href{https://rstudio.github.io/dygraphs/gallery-range-selector.html}{online
#' documentation} for additional details and examples.
#'
#'   Shiny applications can respond to changes in the \code{dateWindow} via a
#'   special date window shiny input value. For example, if the output id of a
#'   dygraph is `series` then the current date window can be read from
#'   \code{input$series_date_window} as an array of two date values (from and
#'   to).
#'
#' @export
dyRangeSelector <- function(
  dygraph,
  dateWindow = NULL,
  height = 40,
  fillColor = " #A7B1C4",
  strokeColor = "#808FAB",
  gradientColor = "white",
  veilColor = NULL,
  lineWidth = 1.5,
  alpha = 0.6,
  backgroundLineWidth = 1,
  backgroundStrokeColor = "gray",
  foregroundLineWidth = 1,
  foregroundStrokeColor = "gray",
  keepMouseZoom = TRUE,
  retainDateWindow = FALSE
) {
  selector <- list()
  selector$showRangeSelector <- TRUE
  if (!is.null(dateWindow)) {
    if (length(dateWindow) != 2) {
      stop(
        "dateWindow must be vector of length 2 that is convertible to POSIXct"
      )
    }
    if (dygraph$x$format == "date") {
      selector$dateWindow <- sapply(
        USE.NAMES = FALSE,
        dateWindow,
        asISO8601Time
      )
    } else {
      selector$dateWindow <- dateWindow
    }
  }
  selector$rangeSelectorHeight <- height
  selector$rangeSelectorPlotFillColor <- fillColor
  selector$rangeSelectorPlotStrokeColor <- strokeColor
  selector$rangeSelectorPlotFillGradientColor <- gradientColor
  selector$rangeSelectorPlotLineWidth <- lineWidth
  selector$rangeSelectorAlpha <- alpha
  selector$rangeSelectorVeilColour <- veilColor
  selector$rangeSelectorBackgroundLineWidth <- backgroundLineWidth
  selector$rangeSelectorBackgroundStrokeColor <- backgroundStrokeColor
  selector$rangeSelectorForegroundLineWidth <- foregroundLineWidth
  selector$rangeSelectorForegroundStrokeColor <- foregroundStrokeColor
  if (!missing(retainDateWindow)) {
    selector$retainDateWindow <- retainDateWindow
  }

  if (keepMouseZoom) {
    selector$interactionModel <- JS("Dygraph.Interaction.defaultModel")
  }

  # merge selector
  dygraph$x$attrs <- mergeLists(dygraph$x$attrs, selector)

  # return modified dygraph
  dygraph
}
