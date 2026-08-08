# n_chains.R
#

#' Number of MCMC chains
#'
#' `n_chains(x)` returns the number of MCMC chains in a NIMBLE data structure.
#'
#' @param nimble_data A data structure constructed by
#'    [nimble::nimbleMCMC()] or other similar
#'    [NIMBLE](https://r-nimble.org) function.
#'
#' @returns The number of MCMC chains.
#'
#' @examples
#'
#' nimble_data_m1_s1_w0_a0_c2 |> n_chains()
#'
#' @export
#'
n_chains <- function(nimble_data) {
  if (is.list(nimble_data)) {
    if (list_has_samples(nimble_data)) {
      if (list_samples_is_list(nimble_data)) {
        return (length(nimble_data$samples))
      } else if (list_samples_is_mcmc_list(nimble_data)) {
        return (length(nimble_data$samples))
      } else {
        return (1)
      }
    } else if (list_has_chain1(nimble_data)) {
      if (list_chain1_is_summary_matrix(nimble_data)) {
        return (0)
      } else {
        return (length(nimble_data))
      }
    } else {
      return (0)
    }
  } else if (is_mcmc_list(nimble_data)) {
    return (length(nimble_data))
  } else if (is.matrix(nimble_data)) {
    if (is_summary_matrix(nimble_data)) {
      return (0)
    } else {
      return (1)
    }
  } else if (is_mcmc_matrix(nimble_data)) {
    return (1)
  } else {
    return (0)
  }
}
