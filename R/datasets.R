# datasets.R
#

#' Sample NIMBLE datasets
#'
#' @name example_datasets
#'
#' @description
#'
#' [NIMBLE](https://r-nimble.org) functions can construct a variety of
#' different native data structures depending on the arguments given.
#' For example, for [nimble::nimbleMCMC()] the data generated is
#' controlled by five different arguments for which there are 32
#' meaningful combinations (chains > 2 yield data structures identical
#' to `chains = 2`, but with longer lists).  Each of these datasets
#' represents one of the 32 possibilities.
#' 
#' @format ## `nimble_data_m*_s*_w*_a*_c*`
#' 
#' The format created by [nimble::nimbleMCMC()] depends on the arguments
#' given, which are encoded in the name of each dataset following the
#' patterns below:
#' 
#' * `m0, m1`: `samples=FALSE` or `samples=TRUE` to indicate whether MCMC
#'   samples are included.
#' 
#' * `s0, s1`: `summary=FALSE` or `summary=TRUE` to indicate whether
#'   summaries of MCMC samples are included.
#' 
#' * `w0, w1`: `WAIC=FALSE` or `WAIC=TRUE` to indicate whether WAIC
#'   summaries of MCMC samples are included.
#' 
#' * `a0, a1`: `samplesAsCodaMCMC=FALSE` or `samplesAsCodaMCMC=TRUE` to
#'   indicate whether MCMC samples are represented as [coda::mcmc]
#'   objects.
#' 
#' * `cN` indicates the number (`N`) of MCMC chains included.
#'
#' The following is a list of top-level formats for each of the datasets
#' (in the order given above).  The variation in data structures is
#' evident from this alone; however, additional variation exists even
#' among data structures with the same top-level structure.  This is the
#' complexity that [nimbleExtra] seeks to insulate downstream users from.
#' 
NULL
