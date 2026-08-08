# stats.R
#

#' Extract MCMC summary statistics from MCMC samples
#'
#' [stats()] extracts a selected summary statistic for all variables
#' from a set of MCMC samples.
#'
#' @param mcmc_data A set of MCMC samples, e.g., created by
#'    [samples()].  (dataframe)
#'
#' @param stat The name of the summary statistic to extract.  This name
#'    shall be either one of the columns of the summary data frame or
#'    any of the values "min", "max", or "cv", i.e., the coefficient of
#'    variation.  Defaults to "mean".  (character)
#'
#' @param type Indicate the result type from one of "numeric" (a
#'    numeric vector; default) or "df" (a single-row dataframe).  In
#'    either case, the elements/columns are named as the variables in
#'    `mcmc_data`.  (character)
#'
#' @returns A named vector or dataframe of the selected summary
#'    statistic.
#'
#' @examples
#'
#' nimble_data_m1_s1_w1_a0_c1 |> samples() |> stats()
#' nimble_data_m1_s1_w1_a0_c1 |> samples() |> stats("mean")
#' nimble_data_m1_s1_w1_a0_c1 |> samples() |> stats("sd")
#' nimble_data_m1_s1_w1_a0_c1 |> samples() |> stats("cv")
#' nimble_data_m1_s1_w1_a0_c1 |> samples() |> stats("rhat")
#' nimble_data_m1_s1_w1_a0_c1 |> samples() |> stats(type="df")
#'
#' @export
#'
stats <- function(mcmc_data, stat="mean", type="vector") {
  s <- mcmc_data |> summary() |> as.data.frame()
  n <- s[, "variable"]
  if (stat == "min") {
    r <- mcmc_data |>
      dplyr::group_by() |>
      dplyr::summarize(dplyr::across(dplyr::everything(),min)) |>
      unlist()
  } else if (stat == "max") {
    r <- mcmc_data |>
      dplyr::group_by() |>
      dplyr::summarize(dplyr::across(dplyr::everything(),max)) |>
      unlist()
  } else if (stat == "cv") {
    m <- s[, "mean"] |> as.numeric()
    s <- s[, "sd"] |> as.numeric()
    r <- s / m
    names(r) <- n
  } else {
    r <- s[, stat] |> as.numeric()
    names(r) <- n
  }

  if (type == "df") r <- data.frame(t(r))

  return (r)
}
