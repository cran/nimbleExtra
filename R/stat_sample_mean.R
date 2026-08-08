# stat_sample_mean.R
#
# See https://bookdown.org/rdpeng/RProgDA/building-new-graphical-elements.html
#

# stat layer for ggplot2::geom_hline
#
StatMeanHline <- ggplot2::ggproto(
  "StatSampleMeanHline"
  , ggplot2::Stat
  , compute_group = function(data, scales, na.rm=FALSE) {
      has_yintercept <- "yintercept" %in% names(data) && is.numeric(data$yintercept)
      if (has_yintercept) {
      df <- data |>
        dplyr::group_by(PANEL,group) |>
  	dplyr::summarize(.groups="keep", yintercept=mean(yintercept,na.rm=na.rm))
      } else {
        error("StatMeanHline","missing numeric aesthetic yintercept")
      }
      return (df)
    }
    , required_aes = c("yintercept")
  )

# stat layer for ggplot2::geom_vline
#
StatMeanVline <- ggplot2::ggproto(
  "StatMeanVline"
  , ggplot2::Stat
  , compute_group = function(data, scales, na.rm=FALSE) {
      has_xintercept <- "xintercept" %in% names(data) && is.numeric(data$xintercept)
      if (has_xintercept) {
      df <- data |>
        dplyr::group_by(PANEL,group) |>
  	dplyr::summarize(.groups="keep", xintercept=mean(xintercept,na.rm=na.rm))
      } else {
        error("StatMeanVline","missing numeric aesthetic xintercept")
      }
      return (df)
    }
    , required_aes = c("xintercept")
  )

# stat layer for ggplot2::geom_abline
#
StatMeanABline <- ggplot2::ggproto(
  "StatMeanABline"
  , ggplot2::Stat
  , compute_group = function(data, scales, na.rm=FALSE) {
      has_intercept <- "intercept" %in% names(data) && is.numeric(data$intercept)
      has_slope <- "slope" %in% names(data) && is.numeric(data$slope)
      if (has_intercept && has_slope) {
      df <- data |>
        dplyr::group_by(PANEL,group) |>
  	dplyr::summarize(.groups="keep", intercept=mean(intercept,na.rm=na.rm), slope=mean(slope,na.rm=na.rm))
      } else {
        error("StatMeanABline","missing numeric aesthetic intercept or slope")
      }
      return (df)
  }
  , required_aes = c("intercept", "slope")
)

# stat layer for ggplot2::geom_point, ggplot2::geom_rug, etc.
#
StatSampleMean <- ggplot2::ggproto(
  "StatSampleMean"
  , ggplot2::Stat
  , compute_group = function(data, scales, na.rm=FALSE) {

      has_x <- "x" %in% names(data) && is.numeric(data$x)
      has_y <- "y" %in% names(data) && is.numeric(data$y)
      has_xy <- has_x && has_y
      if (has_xy) {
        df <- data |>
      	  dplyr::group_by(PANEL,group) |>
      	  dplyr::summarize(.groups="keep", x=mean(x,na.rm=TRUE), y=mean(y,na.rm=na.rm))
      } else if (has_x) {
        df <- data |>
      	  dplyr::group_by(PANEL,group) |>
      	  dplyr::summarize(.groups="keep", x=mean(x,na.rm=na.rm))
      } else if (has_y) {
        df <- data |>
      	  dplyr::group_by(PANEL,group) |>
      	  dplyr::summarize(.groups="keep", y=mean(y,na.rm=na.rm))
      } else {
        error("StatSampleMean","missing numeric aesthetic x or y")
      }
      return (df)
  }
  , default_aes = c(x = NULL, y = NULL)
)

#' A [ggplot2] stat function for the mean vline, i.e., x intercept
#'
#' The function [stat_mean_vline()] may be called, possibly with a geom
#' argument, to replace the aesthetic mappings `xintercept` with the
#' means of a set of MCMC samples prior to plotting with the geom.
#' Alternatively, some geoms may be called with `stat="mean_vline"` to
#' accomplish the same.  Generally, [stat_mean_vline()] greatly
#' simplifies the process of adding summary statistics to a figure.
#'
#' @param mapping Set of aesthetic mappings created by
#'    [ggplot2::aes()]. If specified and `inherit.aes = TRUE` (the
#'    default), it is combined with the default mapping at the top
#'    level of the plot.  You must supply mapping if there is no plot
#'    mapping.
#'
#' @param data The data to be displayed in this layer.  There are three
#'    options:
#'
#' * If `NULL`, the default, the data is inherited from the plot data
#'   as specified in the call to [ggplot2::ggplot()].
#'
#' * A data.frame, or other object, will override the plot data. All
#'   objects will be fortified to produce a data frame.  See `fortify()`
#'   for which variables will be created.
#'
#' * A function will be called with a single argument, the plot
#'   data. The return value must be a data.frame, and will be used as
#'   the layer data.  A function can be created from a formula (e.g. `~
#'   head(.x, 10)`).
#'
#' @param geom The geometric object to use to display the data for this
#'    layer; defaults to `"vline"`.  When using a `stat_*()` function to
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
#'    e.g. [ggplot2::annotation_borders()].
#'
#' @param ... Additional arguments passed to [ggplot2::layer()].
#'
#' @returns The result of calling [ggplot2::layer()].
#'
#' @section Aesthetics:
#'
#' The following aesthetics are required:
#'
#' * xintercept -- The quantity to summarize
#'
#' @section Calculated quantities:
#'
#' The following quantities are calculated by [stat_sample_mean()]:
#'
#' * xintercept -- The mean of the required `xintercept` aesthetic
#'
#' @details
#'
#' [stat_mean_vline()] calculates the mean x intercept of MCMC samples
#' to use for locating graphical elements defined by a geom.
#'
#' For the details of stat functions, see
#'
#' [https://bookdown.org/rdpeng/RProgDA/building-new-graphical-elements.html](https://bookdown.org/rdpeng/RProgDA/building-new-graphical-elements.html).
#'
#' @examples
#'
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |>
#'   ggplot2::ggplot() +
#'   ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
#'   ggplot2::geom_vline(ggplot2::aes(xintercept=mu), stat="mean_vline")
#'
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |>
#'   ggplot2::ggplot() +
#'   ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
#'   stat_mean_vline(ggplot2::aes(xintercept=mu))
#'
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |>
#'   ggplot2::ggplot() +
#'   ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
#'   stat_sample_mean(ggplot2::aes(xintercept=mu), geom="vline")
#'
#' @export
#'
#' @importFrom rlang .data
#'
stat_mean_vline <- function(mapping = NULL, data = NULL, geom = "vline",
                             position = "identity", na.rm = FALSE, 
                             show.legend = NA, inherit.aes = TRUE, ...) {
  ggplot2::layer(
    stat = StatMeanVline,
    data = data, 
    mapping = mapping, 
    geom = geom, 
    position = position, 
    show.legend = show.legend, 
    inherit.aes = inherit.aes,
    params = list(na.rm = na.rm, ...)
  )
}

#' A [ggplot2] stat function for the sample mean
#'
#' The function [stat_mean_hline()] may be called, possibly with a geom
#' argument, to replace the aesthetic mappings `yintercept` with the
#' means of a set of MCMC samples prior to plotting with the geom.
#' Alternatively, some geoms may be called with `stat="mean_hline"` to
#' accomplish the same.  Generally, [stat_mean_hline()] greatly
#' simplifies the process of adding summary statistics to a figure.
#'
#' @param mapping Set of aesthetic mappings created by
#'    [ggplot2::aes()]. If specified and `inherit.aes = TRUE` (the
#'    default), it is combined with the default mapping at the top
#'    level of the plot.  You must supply mapping if there is no plot
#'    mapping.
#'
#' @param data The data to be displayed in this layer.  There are three
#'    options:
#'
#' * If `NULL`, the default, the data is inherited from the plot data
#'   as specified in the call to [ggplot2::ggplot()].
#'
#' * A data.frame, or other object, will override the plot data. All
#'   objects will be fortified to produce a data frame.  See `fortify()`
#'   for which variables will be created.
#'
#' * A function will be called with a single argument, the plot
#'   data. The return value must be a data.frame, and will be used as
#'   the layer data.  A function can be created from a formula (e.g. `~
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
#' @param na.rm Additional parameter passed as `params()` to the geom
#'    and stat.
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
#' @param ... Additional arguments passed to [ggplot2::layer()].
#'
#' @returns The result of calling [ggplot2::layer()].
#'
#' @section Aesthetics:
#'
#' The following aesthetics are required:
#'
#' * yintercept -- The quantity to summarize
#'
#' @section Calculated quantities:
#'
#' The following quantities are calculated by [stat_mean_hline()]:
#'
#' * yintercept -- The mean of the required `yintercept`
#'
#' @details
#'
#' [stat_mean_hline()] calculates the mean y intercept of MCMC samples
#' to use for locating graphical elements defined by a geom.
#'
#' For the details of stat functions, see
#'
#' [https://bookdown.org/rdpeng/RProgDA/building-new-graphical-elements.html](https://bookdown.org/rdpeng/RProgDA/building-new-graphical-elements.html).
#'
#' @examples
#'
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |>
#'   ggplot2::ggplot() +
#'   ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
#'   ggplot2::geom_hline(ggplot2::aes(yintercept=sigma), stat="mean_hline")
#'
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |>
#'   ggplot2::ggplot() +
#'   ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
#'   stat_mean_hline(ggplot2::aes(yintercept=sigma))
#'
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |>
#'   ggplot2::ggplot() +
#'   ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
#'   stat_sample_mean(ggplot2::aes(yintercept=sigma), geom="hline")
#'
#' @export
#'
#' @importFrom rlang .data
#'
stat_mean_hline <- function(mapping = NULL, data = NULL, geom = "hline",
                             position = "identity", na.rm = FALSE, 
                             show.legend = NA, inherit.aes = TRUE, ...) {
  ggplot2::layer(
    stat = StatMeanHline,
    data = data, 
    mapping = mapping, 
    geom = geom, 
    position = position, 
    show.legend = show.legend, 
    inherit.aes = inherit.aes,
    params = list(na.rm = na.rm, ...)
  )
}

#' A [ggplot2] stat function for the mean linear relation
#'
#' The function [stat_mean_abline()] may be called, possibly with a
#' geom argument, to replace the aesthetic mappings `intercept` and
#' `slope` with the corresponding means of a set of MCMC samples prior
#' to plotting with the geom.  Alternatively, some geoms may be called
#' with `stat="mean_abline"` to accomplish the same.  Generally,
#' [stat_mean_abline()] greatly simplifies the process of adding
#' summary statistics to a figure.
#'
#' @param mapping Set of aesthetic mappings created by
#'    [ggplot2::aes()]. If specified and `inherit.aes = TRUE` (the
#'    default), it is combined with the default mapping at the top
#'    level of the plot.  You must supply mapping if there is no plot
#'    mapping.
#'
#' @param data The data to be displayed in this layer.  There are three
#'    options:
#'
#' * If `NULL`, the default, the data is inherited from the plot data
#'   as specified in the call to [ggplot2::ggplot()].
#'
#' * A data.frame, or other object, will override the plot data. All
#'   objects will be fortified to produce a data frame.  See `fortify()`
#'   for which variables will be created.
#'
#' * A function will be called with a single argument, the plot
#'   data. The return value must be a data.frame, and will be used as
#'   the layer data.  A function can be created from a formula (e.g. `~
#'   head(.x, 10)`).
#'
#' @param geom The geometric object to use to display the data for this
#'    layer; defaults to `"abline"`.  When using a `stat_*()` function
#'    to construct a layer, the geom argument can be used to override
#'    the default coupling between stats and geoms.  The geom argument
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
#' @param ... Additional arguments passed to [ggplot2::layer()].
#'
#' @returns The result of calling [ggplot2::layer()].
#'
#' @section Aesthetics:
#'
#' The following aesthetics are required:
#'
#' * intercept and slope -- The quantities to summarize
#'
#' @section Calculated quantities:
#'
#' The following quantities are calculated by [stat_mean_abline()]:
#'
#' * intercept -- The mean of the required `intercept` aesthetic
#'
#' * slope -- The mean of the required `slope` aesthetic
#'
#' @details
#'
#' [stat_mean_abline()] calculates the mean intercept and slope of MCMC
#' samples to use for locating graphical elements defined by a geom.
#'
#' For the details of stat functions, see
#'
#' [https://bookdown.org/rdpeng/RProgDA/building-new-graphical-elements.html](https://bookdown.org/rdpeng/RProgDA/building-new-graphical-elements.html).
#'
#' @examples
#'
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |>
#'   ggplot2::ggplot() +
#'   ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
#'   ggplot2::geom_abline(ggplot2::aes(intercept=mu, slope=sigma), stat="mean_abline")
#'
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |>
#'   ggplot2::ggplot() +
#'   ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
#'   stat_mean_abline(ggplot2::aes(intercept=mu, slope=sigma))
#'
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |>
#'   ggplot2::ggplot() +
#'   ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
#'   stat_sample_mean(ggplot2::aes(intercept=mu, slope=sigma), geom="abline")
#'
#' @export
#'
#' @importFrom rlang .data
#'
stat_mean_abline <- function(mapping = NULL, data = NULL, geom = "abline",
                             position = "identity", na.rm = FALSE, 
                             show.legend = NA, inherit.aes = TRUE, ...) {
  ggplot2::layer(
    stat = StatMeanABline,
    data = data, 
    mapping = mapping, 
    geom = geom, 
    position = position, 
    show.legend = show.legend, 
    inherit.aes = inherit.aes,
    params = list(na.rm = na.rm, ...)
  )
}

#' A [ggplot2] stat function for the sample mean
#'
#' The function [stat_sample_mean()] may be called, possibly with a
#' geom argument, to replace aesthetic mappings with the corresponding
#' means of a set of MCMC samples prior to plotting with the geom.
#' Alternatively, some geoms may be called with `stat="sample_mean"` to
#' accomplish the same; notably, this is not possible for
#' [ggplot2::geom_hline()], [ggplot2::geom_vline()], or
#' [ggplot2::geom_abline()], because of their special use of the
#' aesthetic mappings.  Instead, use the corresponding `stat_mean_*()`
#' functions; see details for additional information.  Generally,
#' [stat_sample_mean()] greatly simplifies the process of adding
#' summary statistics to a figure.
#'
#' @param mapping Set of aesthetic mappings created by
#'    [ggplot2::aes()]. If specified and `inherit.aes = TRUE` (the
#'    default), it is combined with the default mapping at the top
#'    level of the plot.  You must supply mapping if there is no plot
#'    mapping.
#'
#' @param data The data to be displayed in this layer.  There are three
#'    options:
#'
#' * If `NULL`, the default, the data is inherited from the plot data
#'   as specified in the call to [ggplot2::ggplot()].
#'
#' * A data.frame, or other object, will override the plot data. All
#'   objects will be fortified to produce a data frame.  See `fortify()`
#'   for which variables will be created.
#'
#' * A function will be called with a single argument, the plot
#'   data. The return value must be a data.frame, and will be used as
#'   the layer data.  A function can be created from a formula (e.g. `~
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
#'   example, to use [ggplot2::position_jitter()[, give the position as
#'   `"jitter"`.
#'
#' For more information and other ways to specify the position, see the
#' layer position documentation.
#'
#' @param na.rm Additional parameter passed as `params` to the geom
#'    and stat.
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
#' @param ... Additional arguments passed to [ggplot2::layer()].
#'
#' @returns The result of calling [ggplot2::layer()].  See details.
#'
#' @section Aesthetics:
#'
#' The following aesthetics are required:
#'
#' * x or y -- The quantity to summarize
#'
#' @section Calculated quantities:
#'
#' The following quantities are calculated by [stat_sample_mean()]:
#'
#' * x -- The mean of the `x` aesthetic to summarize
#'
#' * y -- The mean of the `y` aesthetic to summarize
#'
#' @details
#'
#' [stat_sample_mean()] calculates the mean summary statistic of MCMC
#' samples to use for locating graphical elements defined by a geom.
#' To simplify use, the type of layer returned depends on the geom
#' argument; thus, [stat_sample_mean()] may be called with any
#' appropriate geom argument.  If `geom` is `"hline"`, `"vline"`, or
#' `"abline"`, [stat_sample_mean()] is equivalent to the corresponding
#' `stat_mean_*()` function; otherwise, it returns a stat layer that
#' calculates the mean of the `x` or `y` aesthetics.  However,
#' `"sample_mean"` cannot be used as a stat argument for those geoms;
#' instead, use the corresponding `"mean_*"` stats.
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
#'   ggplot2::geom_point(stat="sample_mean",color="red", size=3)
#'
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |>
#'   ggplot2::ggplot(ggplot2::aes(x=mu, y=sigma)) +
#'   ggplot2::geom_point() +
#'   stat_sample_mean(color="red", size=3)
#'
#' @export
#'
#' @importFrom rlang .data
#'
stat_sample_mean <- function(mapping = NULL, data = NULL, geom = "point",
                             position = "identity", na.rm = FALSE, 
                             show.legend = NA, inherit.aes = TRUE, ...) {
  if (geom == "hline") {
    stat_mean_hline(
          mapping = mapping,
          data = data, 
          geom = geom, 
          position = position,
	  na.rm = na.rm,
          show.legend = show.legend, 
          inherit.aes = inherit.aes,
	  ...
	)
  } else if (geom == "vline") {
    stat_mean_vline(
          mapping = mapping,
          data = data, 
          geom = geom, 
          position = position,
	  na.rm = na.rm,
          show.legend = show.legend, 
          inherit.aes = inherit.aes,
	  ...
	)
  } else if (geom == "abline") {
    stat_mean_abline(
          mapping = mapping,
          data = data, 
          geom = geom, 
          position = position,
	  na.rm = na.rm,
          show.legend = show.legend, 
          inherit.aes = inherit.aes,
	  ...
	)
  } else {
    ggplot2::layer(
          stat = StatSampleMean,
          data = data, 
          mapping = mapping, 
          geom = geom, 
          position = position, 
          show.legend = show.legend, 
          inherit.aes = inherit.aes,
          params = list(na.rm = na.rm, ...)
        )
  }
}
