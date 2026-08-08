# mcmc_quantile.R
#
# for details on data masking, see:
#   - https://rlang.r-lib.org/reference/topic-data-mask.html
#   - https://adv-r.hadley.nz/evaluation.html: chapter 20, Advanced R
#

#' Quantile(s) of a quantity across a joint distribution
#'
#' [mcmc_quantile()] selects elements from a (sorted) probability
#' distribution based upon either their quantiles or rank.
#'
#' @param df A dataframe of MCMC samples, e.g., as constructed by
#'    [samples()], or a vector of MCMC samples.
#'
#' @param f An expression returning a vector of values, one for each
#'    row of `df`.  The expression may reference variables within `df`
#'    directly without quoting.  Only required if `df` is a dataframe.
#'
#' @param p The cumulative probability of the elements(s) selected from
#'    the sorted expression values.  Values must be in the range
#'    `[0,1]`.  (numeric or numeric vector)
#'
#' @param rank The index of the element(s) selected from the sorted
#'    expression values.  Values must be in the range `[1,n]`, where n
#'    is the number of rows in `df`; any value of `+Inf` is replaced
#'    with `n` so that the largest value can be selected independently
#'    of the size of the dataframe.  (integer or integer vector)
#'
#' @param na.last Controls the treatment of `NA`s when sorting
#'    elements.  If `TRUE`, missing values in the data are put last; if
#'    `FALSE`, they are put first; if `NA` (default), they are removed.
#'
#' @returns One or more elements (one per element in `p` or `rank`)
#'    from the empirical distribution given by the sorted expression
#'    values.  See below for details.
#'
#' @details
#'
#' [mcmc_quantile()] evaluates the expression in the data masked
#' environment of `df`, which should be a set of MCMC samples
#' representing an empirical (joint) distribution.  The expression should
#' return a vector of values representing an empirical distribution of
#' interest.  Alternatively, the vector of values may be given directly
#' as the first argument, e.g., as `df`.  After sorting the expression
#' values, [mcmc_quantile()] returns either (i) the element(s) from the
#' distribution such that Pr(X < x) <= p and Pr(X <= x) >= p (if p is not
#' NULL) or (ii) the specific element(s) from the distribution selected
#' by `rank` (otherwise).  At least one of `p` and `rank` shall be
#' specified as an argument.
#'
#' @examples
#'
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |> mcmc_quantile(mu, p=c(0,0.25,0.5,0.75,1))
#' nimble_data_m1_s0_w0_a0_c1 |> samples() |> mcmc_quantile(mu, rank=1)
#' 1:10 |> mcmc_quantile(rank=+Inf)
#'
#' @export
#'
mcmc_quantile <- function(df, f=NULL, p=NULL, rank=NULL, na.last=NA) {

  if (is.null(p) && is.null(rank)) {
    error("mcmc_quantile", "missing required argument 'p' or 'rank'")
  }

  if (is.data.frame(df)) {
    expr <- rlang::enquo(f)
    x <- rlang::eval_tidy(expr,df) |> sort(na.last=na.last)
  } else if (is.vector(df)) {
    x <- df |> sort(na.last=na.last)
  } else {
    error("mcmc_quantile", "df must be a dataframe or vector")
  }

  n <- length(x)

  if (is.null(p)) {

    rank <- ifelse(rank == +Inf, n, rank)
    if (any(is.null(rank))) error("mcmc_quantile", "neither p nor rank is defined")
    if (any(rank != ceiling(rank))) error("mcmc_quantile", "rank is not an integer")
    if (any(rank < 1 | rank > n)) error("mcmc_quantile", "rank < 1 or rank > n")
    q <- x[rank]

  } else {

    if (any(p < 0 | p > 1)) stop("nimbleExtra::mcmc_quantile(): p < 0 or p > 1")

    mean_x <- c((x[1:(n-1)] + x[2:n]) / 2, NA)

    i <- n * p
    ci <- ceiling(i)

    zero_p <- p == 0
    one_p <- p == 1
    integer_i <- i == ceiling(i) & !zero_p & !one_p
    non_integer_i <- i != ceiling(i) & !zero_p & !one_p

    q <- rep(NA,length(p))
    q[integer_i] <- mean_x[ci[integer_i]]
    q[non_integer_i] <- x[ci[non_integer_i]]
    q[zero_p] <- x[1]
    q[one_p] <- x[n]

  }

  return (q)
}
