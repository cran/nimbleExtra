# pivot_longer.R
#
# helper functions for tidyr::pivot_longer()
#

#' Construct a primary key for MCMC samples in [posterior::draws_df]
#' format
#'
#' @returns A tidyselect object representing the primary key in the
#'    [posterior::draws_df] format
#'
#' @examples
#'
#' nimble_data_m1_s1_w0_a0_c1 |> samples() |>
#'   tidyr::pivot_longer(!posterior_key())
#'
#' @export
#'
posterior_key <- function() {
  key <- c(".chain",".iteration",".draw")
  tidyselect::all_of(key)
}

#' Construct a primary key for MCMC samples in
#' [posterior::draws_summary] format
#'
#' @returns A tidyselect object representing the primary key in the
#'    [posterior::draws_summary] format
#'
#' @examples
#'
#' nimble_data_m1_s1_w0_a0_c1 |> samples() |> summary() |>
#'   tidyr::pivot_longer(!posterior_summary_key())
#'
#' @export
#'
posterior_summary_key <- function() {
  key <- c("variable")
  tidyselect::all_of(key)
}
