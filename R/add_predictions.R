# add_predictions.R
#

#' Add predictions to a dataframe of parameters
#'
#' [select_samples()] selects a subset of rows from a dataframe.
#' Depending on the `method` argument, the subset may be deterministic
#' or not.
#'
#' @param data A dataframe containing all the parameters needed for the
#'    prediction function.  (dataframe)
#'
#' @param .f The predictor function.  The predictor function shall
#'    accept as arguments all the fields in the dataframe `data`;
#'    however, some or all may be absorbed by `...`.  The names of the
#'    arguments to the predictor function shall match the names of the
#'    fields in the dataframe `data`.  (vectorized function)
#'
#' @param .name The name of the new variable to contruct.  Defaults to
#'    `".prediction"`.  (character)
#'
#' @param ... Additional arguments forwarded to [purrr::pmap()].
#'
#' @returns A vector of predictions calculated from the fields in the
#'    dataframe.
#'
#' @examples
#'
#' f <- function(x, mu, sigma, ...) dnorm(x=x, mean=mu, sd=sigma)
#'
#' nimble_data_m1_s1_w0_a0_c1 |> samples() |>
#'   tidyr::expand_grid(x=seq(-5,5,length.out=100)) |>
#'   add_predictions(f) |> str()
#'
#' @export
#'
#' @importFrom rlang :=
#'
add_predictions <- function(data, .f, .name = ".prediction", ...) {
  df <- dplyr::mutate(data, {{.name}} := purrr::pmap(data, .f, ...) |> unlist())
  return (df)
}
