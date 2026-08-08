# probability.R
#
# for details on data masking, see:
#   - https://rlang.r-lib.org/reference/topic-data-mask.html
#   - https://adv-r.hadley.nz/evaluation.html: chapter 20, Advanced R
#

#' Probability of satisfying a predicate across a joint distribution
#'
#' [probability()] calculates the probability of a predicate expression
#' across a set of MCMC samples representing the joint distribution of
#' a set of quantities.
#'
#' @param df A dataframe of MCMC samples, e.g., as constructed by
#'    [samples()].
#'
#' @param predicate A predicate expression, i.e., returning a vector of
#'    logicals, applying a condition to each row of `df`.  The
#'    expression may reference variables within `df` directly without
#'    quoting.
#'
#' @returns The probability of satisfying the predicate condition
#'    across rows of `df`.
#'
#' @details
#'
#' [probability()] evaluates the predicate expression in the data
#' masked environment of `df`, which should be a set of MCMC samples
#' representing an empirical (joint) distribution.  The expression
#' should return a vector of logical values indicating whether each row
#' of `df` satisfies the condition.  [probability()] returns the
#' probability of satisfying the condition of the predicate function as
#' the fraction of rows in `df` for which the condition is satisfied.
#'
#' @examples
#'
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |> probability(mu < 0.5)
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |> probability(mu < 0.5 & sigma < 1)
#'
#' @export
#'
probability <- function(df, predicate) {
  expr <- rlang::enquo(predicate)
  x <- rlang::eval_tidy(expr,df)
  n_true <- sum(x == TRUE)	# XXX - explicitly convert to logical
  n <- nrow(df)
  p <- n_true / n
  return (p)
}
