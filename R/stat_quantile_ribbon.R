# stat_quantile_ribbon.R
#

# A `ggplot2` stat for calculating two quantiles, min and max, as a
# function of either `x` or `y`
#
# See https://bookdown.org/rdpeng/RProgDA/building-new-graphical-elements.html
#
StatQuantileRibbon <- ggplot2::ggproto(
  "StatQuantileRibbon"
  , ggplot2::Stat
  , compute_group = function(data, scales, quantiles = NULL, ranks = NULL, orientation = "horizontal", na.last=NA) {

      if (is.null(quantiles) && is.null(ranks)) {
        error("stat_quantile_ribbon", "missing required argument 'quantiles' or 'ranks'")
      }

      if (is.null(quantiles)) { quantiles <- c(NULL, NULL) }
      if (is.null(ranks)) { ranks <- c(NULL, NULL) }

      if (orientation == "horizontal") {
        df <- data |>
          dplyr::group_by(PANEL, group, x) |>
    	  dplyr::summarize(ymin=mcmc_quantile(y, p = quantiles[1], rank = ranks[1], na.last=na.last),
    	            ymax=mcmc_quantile(y, p = quantiles[2], rank = ranks[2], na.last=na.last))
        return (df)
      } else if (orientation == "vertical") {
        df <- data |>
          dplyr::group_by(PANEL, group, y) |>
    	  dplyr::summarize(ymin=mcmc_quantile(y, p = quantiles[1], rank = ranks[1], na.last=na.last),
    	            ymax=mcmc_quantile(y, p = quantiles[2], rank = ranks[2], na.last=na.last))
        return (df)
      } else {
        error("stat_quantile_ribbon", "orientation must be 'horizontal' or 'vertical'")
      }
    }
  , required_aes = c("x", "y")
  , dropped_aes = c("x", "y")
  )

#' A [ggplot2] stat function for two quantiles, min and max, defining
#' the bounds of a ribbon
#'
#' [stat_quantile_ribbon()] is a [ggplot2] stat function to calculate
#' two quantiles as a function of either `x` or `y`, depending on the
#' `orientation` argument.  The two quantiles define the lower and
#' upper bounds of a ribbon.  One of `quantiles` or `ranks` shall be
#' defined.
#'
#' @param mapping Set of aesthetic mappings created by
#'    [ggplot2::aes()]. If specified and `inherit.aes = TRUE` (the
#'    default), it is combined with the default mapping at the top
#'    level of the plot. You must supply mapping if there is no plot
#'    mapping.
#'
#' @param data The data to be displayed in this layer. There are three
#'    options:
#'
#' * If `NULL`, the default, the data is inherited from the plot data
#'   as specified in the call to [ggplot2::ggplot()].
#'
#' * A data.frame, or other object, will override the plot data. All
#'   objects will be fortified to produce a data frame. See `fortify()`
#'   for which variables will be created.
#'
#' * A function will be called with a single argument, the plot
#'   data. The return value must be a data.frame, and will be used as
#'   the layer data. A function can be created from a formula (e.g. `~
#'   head(.x, 10)`).
#'
#' @param geom The geometric object to use to display the data for this
#'    layer; defaults to "ribbon".  When using a stat_*() function to
#'    construct a layer, the geom argument can be used to override the
#'    default coupling between stats and geoms.  The geom argument
#'    accepts the following:
#'
#' * A Geom ggproto subclass, for example GeomPoint.
#'
#' * A string naming the geom. To give the geom as a string, strip the
#'    function name of the `geom_` prefix. For example, to use
#'    [ggplot2::geom_point()], give the geom as `"point"`.
#'
#' For more information and other ways to specify the geom, see the
#' layer geom documentation.
#'
#' @param position A position adjustment to use on the data for this
#'    layer. This can be used in various ways, including to prevent
#'    overplotting and improving the display. The position argument
#'    accepts the following:
#'
#' * The result of calling a position function, such as
#'   [ggplot2::position_jitter()]. This method allows for passing extra
#'   arguments to the position.
#'
#' * A string naming the position adjustment. To give the position as a
#'   string, strip the function name of the `position_` prefix. For
#'   example, to use [ggplot2::position_jitter()], give the position as
#'   `"jitter"`.
#'
#' For more information and other ways to specify the position, see the
#' layer position documentation.
#'
#' @param na.rm Additional parameter passed as `params` to the geom and
#'    stat.
#'
#' @param show.legend Should this layer be included in the legends?
#'    `NA`, the default, includes if any aesthetics are mapped. `FALSE`
#'    never includes, and `TRUE` always includes. It can also be a
#'    named logical vector to finely select the aesthetics to
#'    display. To include legend keys for all levels, even when no data
#'    exists, use `TRUE`. If `NA`, all levels are shown in legend, but
#'    unobserved levels are omitted. (logical)
#'
#' @param inherit.aes If `FALSE`, overrides the default aesthetics,
#'    rather than combining with them. This is most useful for helper
#'    functions that define both data and aesthetics and shouldn't
#'    inherit behaviour from the default plot specification,
#'    e.g. [ggplot2::annotation_borders()].
#'
#' @param quantiles The values of the two quantiles to construct.
#'     Defaults to `NULL`.  (numeric vector)
#'
#' @param ranks The ranks of the two quantiles to construct.  Defaults
#'    to `NULL`.  (numeric vector)
#'
#' @param orientation The orientation of the transformation, which
#'    defines which variable, `x` or `y`, is taken as the independent
#'    variable.  A value of `horizontal` (default) calculates quantiles
#'    of `y` as a function of `x`; a value of `vertical` calculates the
#'    opposite. (character)
#'
#' @param na.last Controls the treatment of `NA`s when calculating
#'    quantiles.  If `TRUE`, missing values in the data are put last;
#'    if `FALSE`, they are put first; if `NA` (default), they are
#'    removed.
#'
#' @param ... Additional arguments passed to [ggplot2::layer()].
#'
#' @returns The result of calling [ggplot2::layer()].
#'
#' @section Aesthetics:
#'
#' The following aesthetics are required:
#'
#' * x and y -- The quantities to summarize.  Depending on the value of
#'    `orientation`, one is taken to be the independent variable, and
#'    quantiles of the other are calculated.
#'
#' @section Calculated quantities:
#'
#' The following quantities are calculated by [stat_quantile_ribbon()]:
#'
#' * xmin, xmax or ymin, ymax -- The calculated quantiles, with `*min`
#'    corresponding to the first quantile and `*max` corresponding to
#'    the second.  Which is calculated is determined by the value of
#'    `orientation`.
#'
#' @details
#'
#' For the details of stat functions, see
#'
#' [https://bookdown.org/rdpeng/RProgDA/building-new-graphical-elements.html](https://bookdown.org/rdpeng/RProgDA/building-new-graphical-elements.html).
#'
#' @examples
#'
#' df <- data.frame(x=rep(0:10,100)) |>
#'    dplyr::mutate(y=rnorm((10+1)*100))
#'
#' ggplot2::ggplot(df, ggplot2::aes(x,y)) +
#'   stat_quantile_ribbon(quantiles=c(0.025,0.975),fill="gray90") +
#'   stat_quantile_ribbon(quantiles=c(0.1,0.9),fill="gray70") +
#'   stat_quantile_ribbon(quantiles=c(0.25,0.75),fill="gray50")
#'
#' @export
#'
#' @importFrom rlang .data
#'
stat_quantile_ribbon <- function(mapping = NULL, data = NULL, geom = "ribbon",
    position = "identity", na.rm = FALSE, show.legend = NA, inherit.aes = TRUE,
    quantiles = NULL, ranks = NULL, orientation = "horizontal", na.last=NA, ...) {
  ggplot2::layer(
    stat = StatQuantileRibbon,
    data = data, 
    mapping = mapping, 
    geom = geom, 
    position = position, 
    show.legend = show.legend, 
    inherit.aes = inherit.aes,
    params = list(quantiles = quantiles, ranks = ranks, orientation = orientation, na.last=na.last, na.rm = na.rm, ...)
  )
}
