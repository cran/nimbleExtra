# print_figures.R
#

open_device <- function(device, filename, width, height, ...) {
  if (is.na(width) && is.na(height)) device(file=filename, ...)
  else if (is.na(width)) device(file=filename, height=height, ...)
  else if (is.na(height)) device(file=filename, width=width, ...)
  else device(file=filename, width=width, height=height, ...)
}

open_graphics_device <- function(filename, format, width, height, ...) {
  if (format == "pdf") open_device(grDevices::pdf, filename, width, height, ...)
  else if (format == "ps") open_device(grDevices::postscript, filename, width, height, ...)
  else if (format == "svg") open_device(grDevices::svg, filename, width, height, ...)
  else if (format == "jpeg") open_device(grDevices::jpeg, filename, width, height, ...)
  else if (format == "png") open_device(grDevices::png, filename, width, height, ...)
  else stop("unknown graphics format: ",format)
}

is_ggExtraPlot <- function(x) { inherits(x, "ggExtraPlot") }

#' Add scale information to a figure
#'
#' @description
#'
#' Combine scale information with a figure so that the figure can be
#' rendered differently by [print_figures()] from others in the same
#' list.  Note that figures can be scaled independently only if they
#' are rendered as individual files; otherwise, the default scaling is
#' applied to all figures.
#'
#' @param figure A figure created by [ggplot2::ggplot()] or the result
#'    of calling [scaled()] on one.
#'
#' @param width,height The width and height of the scaled figure.
#'    Defaults to `NA` and `NA`, which select the default dimension for
#'    each graphic device.  (numeric)
#'
#' @returns An object of class [nimbleExtra::scaled] containing the
#'     following named elements:
#'
#' * `figure` The figure created by [ggplot2::ggplot()].
#'
#' * `width`,`height` The scaled width and height of the figure.
#'
#' @examples
#'
#' x <- runif(10)
#' y <- runif(10)
#' figure <- ggplot2::ggplot(data.frame(x=x,y=y),ggplot2::aes(x,y)) +
#'           ggplot2::geom_point()
#' scaled(figure, width=7)
#' scaled(figure, height=4)
#' scaled(figure, width=7, height=4)
#'
#' @export
#'
scaled <- function(figure, width=NA, height=NA) {
  class_name <- "nimbleExtra::scaled"

  if (is.list(figure) && inherits(figure, class_name)) {
    return (figure)
  }

  l <- list(figure=figure, width=width, height=height)
  class(l) <- class_name
  return (l)
}

#' Render a list of figures
#'
#' @description
#'
#' [print_figures()] renders a figure for each combination of (i)
#' element in `figures`, (ii) element in `format`, and (iii) element in
#' `output`.  These figures may be pages within a single file,
#' individual files, or displayed on the default (or current) graphics
#' device.  The `output` argument selects which of the possibilities
#' are rendered (see details).
#'
#' * A single file containing all the figures of each format.
#'
#' * A set of individual files, one per figure for each format.
#'
#' * A set of figures on the default (or current) graphic device.
#'
#' The format of files created is determined by the elements in the
#' `format` argument, so it is possible to create multiple files of
#' each figure but of different formats.
#'
#' @param figures The figures to render.  Elements of the list may be
#'    (i) figures created by [ggplot2::ggplot()] or (ii) scaled figures
#'    created with the function [scaled()]; anything else in the list
#'    is ignored.  (list, with named elements if `output` contains
#'    "files")
#' @param basename The, possibly optional (see below), basename used
#'    with a format-specific extension to construct filenames.
#'    (character)
#'
#' @param format The graphical format(s), i.e., filename extension(s),
#'    for the rendered file(s).  If a vector of formats, each figure
#'    will be rendered in each format.  Possible vector formats are
#'    `"pdf"`, `"ps"`, and `"svg"`; possible raster formats are
#'    `"jpeg"` and `"png"`.  Note that the meaning of `width`,
#'    `height`, and perhaps other arguments may vary among these
#'    graphic devices, so using multiple formats simultaneously in a
#'    meaningful way requires care.  Defaults to `"pdf"` for single
#'    Portable Document Format files.  (character; comma-delimited
#'    list)
#'
#' @param output Select the type of files or figures to create; see
#'    details.  (character; comma-delimited list)
#'
#' @param width,height The default width and height of the figures.
#'    Either dimension may be overruled for any specific figure by
#'    inserting a scaled version (e.g., created by the function
#'    [scaled()]) into the list `figures`.  Defaults to `NA` and `NA`,
#'    which select the default dimensions for each graphic device.
#'    (numeric)
#'
#' @param ... Additional arguments passed to the graphical device(s)
#'    for `"bundled"` output and to [ggplot2::ggsave()] for "files"
#'    output.
#'
#' @returns The list of figures invisibly.
#'
#' @details
#'
#' `print_figures` renders a list of figures, each created by calls to
#' [ggplot2::ggplot()], as a set of files or figures on the default (or
#' current) graphic device.  The formats of the files are determined by
#' elements in `format`, which is also used as the filename extension.
#' The set of files or figures is determined by `output`, which is a
#' comma-delimited list of any of the following values:
#'
#' * `"all"` Render all of the types of figures listed below.
#'
#' * `"bundled"` Render each figure with `print()` on a graphic device
#'   determined by each element of `format`.  All figures are printed
#'   sequentially to each format-specific graphic device.  For graphic
#'   devices that support it (e.g., PDF), the result is figures on
#'   distinct pages within a single file.  The name of the file is
#'   taken from `basename`, which must be given, and the
#'   format-specific extension.  For example, the following will create
#'   the files `basename.pdf` and `basename.png`, each of which will
#'   contain all the figures as rendered by `print()`.
#'
#' ```
#'     figures |>
#'       print_figures("basename",format="pdf,png",output="bundled")
#' ```
#'
#' * `"device"` Render each figure on the default (or current) graphic
#'    device with the `print()` function.  This is the default and
#'    replicates the handling of `ggplot2` figures when created
#'    directly in an interactive environment.
#'
#' * `"files"` Render each figure in its own file using
#'   [ggplot2::ggsave()].  In this case, `figures` shall be a named
#'   list, and the name of each file is taken from the name of the
#'   corresponding list element, optionally prefixed by `"<basename>-"`
#'   if given.  The filename extension is taken from elements in
#'   `format`.
#'
#' @examples
#'
#' x <- runif(10)
#' y1 <- runif(10)
#' y2 <- runif(10)
#'
#' figure_1 <- ggplot2::ggplot(data.frame(x=x,y=y1),ggplot2::aes(x,y)) +
#'             ggplot2::geom_point()
#' figure_2 <- ggplot2::ggplot(data.frame(x=x,y=y2),ggplot2::aes(x,y)) +
#'             ggplot2::geom_point()
#'
#' l1 <- list(figure=figure_1)
#' l2 <- list(figure_1=figure_1, figure_2=figure_2)
#'
#' # same figure, two different heights
#' l3 <- list(figure_1=figure_1, figure_1_short=scaled(figure_1, height=4))
#'
#' l1 |> print_figures(output="files")                       # 1 pdf file
#' l2 |> print_figures(output="files")                       # 2 pdf files
#' l3 |> print_figures(output="files", format="pdf")         # 2 pdf files
#' l3 |> print_figures(output="bundled", format="pdf,png")   # no files; basename missing
#'
#' file.remove(c("figure.pdf",                               # l1
#'   "figure_1.pdf", "figure_2.pdf",                         # l2
#'   "figure_1.pdf", "figure_1_short.pdf"                    # l3
#'   ))
#'
#' @export
#'
print_figures <- function(figures, basename=NULL, format="pdf", output="device", width=NA, height=NA, ...) {

  # convert all figures to scaled figures
  scaled_figures <- figures
  for (i in 1:length(figures)) {
    scaled_figures[[i]] <- scaled(figures[[i]], width=width, height=height)
  }

  formats <- format |> strsplit(",",fixed=TRUE) |> unlist() |> trimws()
  outputs <- output |> strsplit(",",fixed=TRUE) |> unlist() |> trimws()

  # generate single format-specific files with all figures
  if (("all" %in% outputs || "bundled" %in% outputs) && !is.null(basename)) {
    for (f in formats) {
      filename <- paste0(basename,".",f)
      open_graphics_device(filename,f,width,height,...)
      for (i in 1:length(scaled_figures)) {
        figure <- scaled_figures[[i]]$figure
        if (ggplot2::is_ggplot(figure)) {
	  print(figure)
	} else if (is_ggExtraPlot(figure)) {
	  print(figure, newpage=TRUE)
	}
      }
      invisible(grDevices::dev.off())
    }
  }

  # generate individual format-specific files, one per figure
  if ("all" %in% outputs || "files" %in% outputs) {
    if (is.null(names(scaled_figures))) stop("figures shall be a named list")
    if (!is.null(basename)) basename <- paste0(basename,"-")
    for (i in 1:length(scaled_figures)) {
      name <- names(scaled_figures)[i]
      figure <- scaled_figures[[i]]$figure
      w <- scaled_figures[[i]]$width
      h <- scaled_figures[[i]]$height
      if (ggplot2::is_ggplot(figure)) {
        for (f in formats) {
          filename <- paste0(basename,name, ".", f)
          ggplot2::ggsave(filename=filename, plot=figure, width=w, height=h, ...)
        }
      } else if (is_ggExtraPlot(figure)) {
        for (f in formats) {
          filename <- paste0(basename,name, ".", f)
          open_graphics_device(filename,f,width,height,...)
          print(figure, newpage=TRUE)
	  invisible(grDevices::dev.off())
        }
      }
    }
  }

  # display all figures on default graphic device
  if ("all" %in% outputs || "device" %in% outputs) {
    for (i in 1:length(scaled_figures)) {
      figure <- scaled_figures[[i]]$figure
      if (ggplot2::is_ggplot(figure)) {
        print(figure)
      } else if (is_ggExtraPlot(figure)) {
        print(figure, newpage=TRUE)
      }
    }
  }

  return (invisible(figures))
}
