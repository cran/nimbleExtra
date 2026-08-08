# print_dataframe.R
#

#' Print information about a dataframe
#'
#' @description
#'
#' Print some or all of the following information about a dataframe:
#'
#' * A title
#'
#' * The result of calling [utils::str()]
#'
#' * The result of calling [summary()]
#'
#' * The entire dataframe (if small enough) or `n` rows from the head
#'   and tail
#'
#' @param data Dataframe to print (data.frame)
#'
#' @param ... Optional information for composing the title.  Each
#'    element is passed as the ellipsis argument to `cat()`.  If empty,
#'    no title is generated.
#'
#' @param n Number of head/tail rows to print.  If `df` has no more
#'    than `2n` rows, the entire dataframe will be printed. Defaults to
#'    `6`.  (integer)
#'
#' @param output Which components of the dataframe to include in the
#'    printed output (see details).  Defaults to `"str, summary, df"`.
#'    (character, comma-delimited list)
#'
#' @param as_dataframe Convert the dataframe argument `df` to a
#'    `data.frame` prior to output. (logical)
#'
#' @param sep Strings to append after each element in the title (i.e.,
#'    in the ellipsis argument).  Passed to `cat()`.  Defaults to
#'    `""`. (character)
#'
#' @returns The dataframe argument `df` invisibly.
#'
#' @details
#'
#' [print_dataframe()] prints various summaries of a dataframe
#' following an optional title.  Which summaries are printed is
#' determined by the value of the argument `output`, which must be a
#' character string containing a comma-delimited list of any
#' combination (including none) of the following:
#'
#' * `"str"` The result of calling `str()` is output.
#'
#' * `"summary"` The result of calling `summary()` is output.
#'
#' * `"head"` The result of calling `head(n=n)` is output.
#'
#' * `"tail"` The result of calling `tail(n=n)` is output.
#'
#' * `"df"` Equivalent to `"head,tail"`.
#'
#' If `data` is not actually a dataframe, at most the output will include
#' a title and the result of calling `str(df)`.
#'
#' @examples
#'
#' nimble_data_m1_s1_w0_a0_c2 |> samples() |> print_dataframe("===> 2 chains:")
#'
#' @export
#'
print_dataframe <- function(data, ..., n=6, output="str,summary,df", as_dataframe=FALSE, sep="") {

  result <- data
  if (as_dataframe) data <- data |> as.data.frame()

  outputs <- output |> strsplit(",",fixed=TRUE) |> unlist() |> trimws()

  if (length(list(...)) && !all(sapply(list(...),is.null))) cat(..., "\n", sep=sep)

  for (output in outputs) {
    if (output == "all") { error("print_dataframe", "illegal argument: all") }
    if (output == "str") { utils::str(data); cat("\n") }

    if (is.data.frame(data)) {
      if (output == "summary") { print(summary(data)); cat("\n") }
      else if (output == "df") {
        if (nrow(data) <= 2 * n) {
          print(utils::head(data, n = 2 * n))
	  cat("\n")
	} else {
	  print(utils::head(data, n = n))
	  cat("...\n")
	  print(utils::tail(data, n = n))
	  cat("\n")
	}
      } else if (output == "head") {
        print(utils::head(data, n = n))
  	cat("\n")
      } else if (output == "tail") {
        print(utils::tail(data, n = n))
  	cat("\n")
      }
    }
  }

  return (invisible(result))
}
