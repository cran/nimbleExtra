# MCMC_iterations.R
#

#' Construct the total number of MCMC iterations
#'
#' A natural parameter for describing an MCMC chain is the number of
#' samples retained for later analysis.  However, the function
#' `nimbleMCMC()` parameterizes the length of each chain in terms of
#' the total number of samples together with the initial number of
#' burnin iterations and the thinning interval between samples.  Thus,
#' the total number of iterations depends on three different
#' quantities; modification of any one requires adjustment of the total
#' number of iterations.  The function `MCMC_iterations()` constructs
#' the total number of iterations from the three core components so
#' that their relationship is maintained.
#'
#' @param samples Number of MCMC samples to retain.  Defaults to 10000,
#'    same as `nimbleMCMC()`. (integer)
#'
#' @param burnin Number of initial MCMC samples to discard.  Defaults
#'    to 0, same as `nimbleMCMC()`. (integer)
#'
#' @param thin Thinning interval between MCMC samples. Defaults to 1,
#'    same as `nimbleMCMC()`. (integer)
#'
#' @returns The total number of MCMC iterations required to generate a
#'     set of `samples` retained samples, after discarding `burnin`
#'     samples and thinning at a rate of `thin`. (integer)
#'
#' @examples
#'
#' MCMC_iterations()
#' MCMC_iterations(samples=1000)
#' MCMC_iterations(burnin=1000)
#' MCMC_iterations(thin=10)
#' MCMC_iterations(burnin=1000,thin=10)
#' MCMC_iterations(samples=1000,burnin=1000,thin=10)
#'
#' @export
#'
MCMC_iterations <- function(samples=10000, burnin=0, thin=1) {
  iterations <- burnin + samples * thin
  return (iterations)
}
