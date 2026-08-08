# select_samples.R
#

# selection function for dplyr::group_modify()
#
select_samples_impl <- function (.x, .y, n) {
  m <- nrow(.x)
  if (is.null(n) || is.na(n)) stop ("logic error: n must be an integer in [", -m, ",", m, "]")

  if (n == 0 || n == -m) return (.x[FALSE,])

  retain <- n > 0
  n <- abs(n)
  n <- min(n,m)
  if (!retain) {
    n <- m - n
  }
  i <- round((1:n) * m / n)
  return (.x[i,])
}

#' Select an evenly arrayed subset of MCMC samples from a dataframe
#'
#' [select_samples()] selects a subset of rows, from a, possibly
#' grouped, dataframe.  The selected rows are evenly arrayed throughout
#' the dataframe.
#'
#' @param data A dataframe from which rows are to be selected.
#'    (dataframe)
#'
#' @param n The number of rows to select from `data`.  If `data` is a
#'    grouped dataframe, the number of rows to select per group.  If
#'    less than zero, the number of rows to remove.  Default `NULL`.
#'    (integer)
#'
#' @param prop The fraction (proportion) of rows to select from `data`.
#'    If `data` is a grouped dataframe, the fraction of rows to select
#'    per group.  If less than zero, the fraction of rows to remove.
#'    The number of rows will be rounded to generate an integer number
#'    of rows to select or remove.  Default `NULL`.  (numeric)
#'
#' @returns An object of the same type as `data` containing a subset of
#'    rows.
#'
#' @details
#'
#' Select a subset of rows from a dataframe.  If `n` is given and
#' positive, the resulting dataframe will contain at most `n` rows (or
#' `n` rows per group for a grouped dataframe); if `n` is given and
#' negative, the resulting dataframe will be reduced by at most `n` rows
#' (or `n` rows per group for a grouped dataframe).  Otherwise (i.e.,
#' `n` is `NULL`) if `prop` is given, the resulting dataframe (or group)
#' will be reduced by or retain the given fraction of rows.  If neither
#' `n` nor `prop` are given, the resulting dataframe will be empty.  In
#' all cases, the selected subset of rows will be evenly arrayed across
#' the rows in the original dataframe.
#'
#' @examples
#'
#' nimble_data_m1_s1_w0_a0_c1 |> samples() |> select_samples()
#' nimble_data_m1_s1_w0_a0_c1 |> samples() |> select_samples(10)
#' nimble_data_m1_s1_w0_a0_c1 |> samples() |> select_samples(-400)
#' nimble_data_m1_s1_w0_a0_c1 |> samples() |> select_samples(prop=0.1)
#' nimble_data_m1_s1_w0_a0_c1 |> samples() |> select_samples(prop=-0.9)
#'
#' nimble_data_m1_s0_w0_a0_c2 |> samples() |>
#'   dplyr::group_by(.chain) |>
#'   select_samples(n=3)
#'
#' @export
#'
select_samples <- function(data, n=NULL, prop=NULL) {

  if (!is.data.frame(data)) {
    error("select_samples", "data is not a dataframe; class(data) is '", class(data), "'")
  }

  m <- nrow(data)

  if (is.null(n)) n <- NA
  if (is.null(prop)) prop <- NA

  if (is.na(n) && is.na(prop)) {
    n <- 0
  } else if (is.na(n) && !is.na(prop)) {
    n <- floor(prop * m)
  }
  df <- data |>
    dplyr::group_modify(.f=select_samples_impl, n=n)
  return (df)
}
