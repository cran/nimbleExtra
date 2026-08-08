#' 
#' @details
#' 
#' The purpose of the [nimbleExtra] package is to address several
#' challenges encountered with developing and analyzing [Markov Chain
#' Monte Carlo
#' (MCMC)](https://en.wikipedia.org/wiki/Markov_chain_Monte_Carlo) models
#' in R.  Although developed in part to ease the burden of using
#' [NIMBLE](https://r-nimble.org), a widely used, general purpose
#' modeling framework that facilitates the analysis of
#' [MCMC](https://en.wikipedia.org/wiki/Markov_chain_Monte_Carlo) models,
#' [nimbleExtra] includes functions that are applicable to a broad array
#' of situations.
#' 
#' [NIMBLE](https://r-nimble.org) is broadly useful, but has three
#' features that make interoperation with it difficult.  First, the most
#' natural parameters used to specify a set of
#' [MCMC](https://en.wikipedia.org/wiki/Markov_chain_Monte_Carlo) are not
#' the ones taken as arguments by [NIMBLE](https://r-nimble.org)
#' functions.  As a result, varying those natural parameters entails
#' follow-on calculations in order to construct the required arguments.
#' Second, and vastly more important, the output from
#' [NIMBLE](https://r-nimble.org) models does not adhere to a uniform
#' format; rather, the resulting data structure depends greatly on the
#' arguments given.  As a result, downstream analysis of the
#' [MCMC](https://en.wikipedia.org/wiki/Markov_chain_Monte_Carlo) samples
#' requires bespoke decoding of the data, which makes generic programming
#' extremely difficult.  Finally, [NIMBLE](https://r-nimble.org) requires
#' a functional C++ toolchain to compile its models, yet the process of
#' installing one often leads to errors and correct operation may not be
#' easily validated by many users.  [nimbleExtra] addresses all of these
#' issues.
#' 
#' Additionally, [nimbleExtra] provides features of interest to users
#' of other packages for analysis of
#' [MCMC](https://en.wikipedia.org/wiki/Markov_chain_Monte_Carlo) data.
#' For example, because visualization of data is so crucial, it
#' provides a set of [ggplot2](https://ggplot2.tidyverse.org) stats
#' intended to simplify common visualizations of
#' [MCMC](https://en.wikipedia.org/wiki/Markov_chain_Monte_Carlo)
#' samples, while retaining the full flexibility offered by the
#' [Grammar of Graphics](https://ggplot2-book.org).  Because reshaping
#' [MCMC](https://en.wikipedia.org/wiki/Markov_chain_Monte_Carlo) data
#' is so often needed, it provides functions to simplify the use of
#' [tidyr::pivot_longer()].  Because summarizing
#' [MCMC](https://en.wikipedia.org/wiki/Markov_chain_Monte_Carlo) data
#' is essential, it provides functions for inspecting dataframes,
#' calculating probabilities and quantiles from empirical
#' distributions, extracting summary statistics, and selecting a subset
#' of samples.  All of these facilitate the analysis of
#' [MCMC](https://en.wikipedia.org/wiki/Markov_chain_Monte_Carlo)
#' samples and encourage generic programming approaches.
#' 
"_PACKAGE"

## usethis namespace: start
## usethis namespace: end
NULL

# XXX - avoid R CMD check warnings
#
# * checking R code for possible problems ... NOTE
# summarize_stat_quantile: no visible binding for global variable 'PANEL'
# summarize_stat_quantile: no visible binding for global variable 'group'
# summarize_stat_quantile: no visible binding for global variable 'x'
# summarize_stat_quantile: no visible binding for global variable 'y'
# Undefined global functions or variables:
#   PANEL group x y
#
utils::globalVariables(c("PANEL","group","x","y"))
