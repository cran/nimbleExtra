# MCMC_initial_values.R
#

#' Construct MCMC initial values
#'
#' @description
#'
#' MCMC chains must be started with initial values for each '
#' parameter.  Ideally, different, often random, values are used to
#' initialize each MCMC chain.  For this purpose, the function
#' [nimble::nimbleMCMC()] accepts a list of lists; the outer list
#' contains one list per chain and each inner list contains one named
#' initial value per parameter.  While flexible, constructing such a
#' data structure is tedious especially if the number of chains is not
#' fixed.
#'
#' This function constructs the required list of lists data structure
#' from the number of chains and a template list.  Each inner list is a
#' copy of the template list with functions replaced by the result of
#' calling them without arguments.  See details.
#'
#' @param template The template list.  See details.  (list of lists)
#'
#' @param chains The number of chains.  Defaults to 1.  (integer)
#'
#' @returns A data structure suitable for initializing MCMC chains.
#'    See details. (list of lists)
#'
#' @details
#'
#' This function constructs a list of lists data structure suitable for
#' initializing the MCMC chains for the function `nimbleMCMC()`.  The
#' outer list contains one inner list per MCMC chain (`chains`).  Each
#' inner list is a copy of the template list (`template`); however, if
#' a template element is a function, the corresponding value in each
#' inner list is replaced by the result of calling the function with no
#' arguments.  The template list shall be a list of elements, each
#' named for a parameter in the model; each element shall be either a
#' constant initial value for all the MCMC chains or a generator
#' function that will construct an initial value for each MCMC chain.
#' Note that in the latter case, the generator function is called once
#' per chain and may construct distinct initial values each time, e.g.,
#' with a random number generator.  Chains can thereby be initialized
#' with different initial values.
#'
#' @examples
#'
#' chains <- 2
#' template <- list(
#'   sigma = 1,
#'   a0 = function(){ runif(1,-1,+1) },
#'   a1 = function(){ runif(1,-1,+1) })
#' template |> MCMC_initial_values(chains=chains)
#'
#' @export
#'
MCMC_initial_values <- function(template, chains=1) {
  n <- length(template)
  if (n < 1) error("MCMC_inital_values","length(template) must be >= 1")
  if (chains < 1) error("MCMC_initial_values","chains must be >= 1")

  initial_values <- vector(mode="list", length=chains)
  for (i in 1:chains) {
    initial_values[[i]] <- template
    for (j in 1:n) {
      is_function <- class(initial_values[[i]][[j]]) == "function"
      if (is_function) {
        initial_values[[i]][[j]] <- initial_values[[i]][[j]]()
      }
    }
  }
  return (initial_values)
}
