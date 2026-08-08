# stat_sample_quantile.R
#

# A `ggplot2` stat for calculating a quantile for `x` or `y`
#
# See https://bookdown.org/rdpeng/RProgDA/building-new-graphical-elements.html
#
StatSampleQuantile <- ggplot2::ggproto(
  "StatSampleQuantile"
  , ggplot2::Stat
  , compute_group = function(data, scales, p = NULL, rank = NULL, na.last=NA) {
      has_xintercept <- "xintercept" %in% names(data) && is.numeric(data$xintercept)
      has_yintercept <- "yintercept" %in% names(data) && is.numeric(data$yintercept)
      has_x <- "x" %in% names(data) && is.numeric(data$x)
      has_y <- "y" %in% names(data) && is.numeric(data$y)
      has_xy <- has_x && has_y

      if (has_xy) {
        df <- data |>
          dplyr::group_by(PANEL, group) |>
	    dplyr::summarize(x=mcmc_quantile(x, p = p, rank = rank, na.last = na.last),
	                     y=mcmc_quantile(y, p = p, rank = rank, na.last = na.last))
        return (df)
      } else if (has_x) {
        df <- data |>
          dplyr::group_by(PANEL, group) |>
	    dplyr::summarize(x=mcmc_quantile(x, p = p, rank = rank, na.last = na.last))
        return (df)
      } else if (has_y) {
        df <- data |>
          dplyr::group_by(PANEL, group) |>
	    dplyr::summarize(y=mcmc_quantile(y, p = p, rank = rank, na.last = na.last))
        return (df)
      } else if (has_xintercept) {
        df <- data |>
          dplyr::group_by(PANEL, group) |>
	    dplyr::summarize(xintercept=mcmc_quantile(xintercept, p = p, rank = rank, na.last = na.last))
        return (df)
      } else if (has_yintercept) {
        df <- data |>
          dplyr::group_by(PANEL, group) |>
	    dplyr::summarize(yintercept=mcmc_quantile(yintercept, p = p, rank = rank, na.last = na.last))
        return (df)
      } else {
        error("stat_sample_quantile", "at least one of 'x', 'y', 'xintercept', or 'yintercept' is a required aesthetic")
      }
    }
  , optional_aes = c("x", "y", "xintercept", "yintercept")
  )

#' A [ggplot2] stat function for a single quantile
#'
#' [stat_sample_quantile()] is a [ggplot2] stat function to calculate a
#' single quantile as a function of either `x` or `y`, depending on
#' which of the two aesthetics is defined.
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
#'    layer; defaults to `"line"`.  When using a `stat_*()` function to
#'    construct a layer, the geom argument can be used to override the
#'    default coupling between stats and geoms.  The geom argument
#'    accepts the following:
#'
#' * A Geom ggproto subclass, for example GeomPoint.
#'
#' * A string naming the geom. To give the geom as a string, strip the
#'    function name of the `geom_` prefix. For example, to use
#'    `geom_point()`, give the geom as `"point"`.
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
#'   example, to use `position_jitter()`, give the position as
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
#'    e.g. `annotation_borders()`.
#'
#' @param p The value of the quantile to construct.  Defaults to
#'    `NULL`.  (numeric)
#'
#' @param rank The rank of the quantile to construct.  Defaults to
#'    `NULL`.  (numeric)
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
#' * x or y -- The quantities to summarize.  Both may be specified, in
#'    which case the same quantile is calculated for both dimensions.
#'
#' @section Calculated quantities:
#'
#' The following quantities are calculated by [stat_sample_quantile()]:
#'
#' * x or y -- The calculated quantile.  Which is calculated is
#'    determined by the aesthetic.
#'
#' * xintercept or yintercept -- The calculated quantile.  Which is
#'    calculated is determined by the aesthetic.
#'
#' @details
#'
#' For the details of stat functions, see
#'
#' [https://bookdown.org/rdpeng/RProgDA/building-new-graphical-elements.html](https://bookdown.org/rdpeng/RProgDA/building-new-graphical-elements.html).
#'
#' @examples
#'
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |>
#'   ggplot2::ggplot(ggplot2::aes(x=mu, y=sigma)) +
#'   ggplot2::geom_point() +
#'   stat_sample_quantile(p=0.5, color="red", size=3)
#'
#' @export
#'
#' @importFrom rlang .data
#'
stat_sample_quantile <- function(mapping = NULL, data = NULL, geom = "point",
    position = "identity", na.rm = FALSE, show.legend = NA, inherit.aes = TRUE,
    p = NULL, rank = NULL, na.last=NA, ...) {
  ggplot2::layer(
    stat = StatSampleQuantile,
    data = data,
    mapping = mapping,
    geom = geom,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(p = p, rank = rank, na.last = na.last, na.rm = na.rm, ...)
  )
}
