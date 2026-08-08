# nimble_test.R
#

#' Test NIMBLE
#'
#' @description
#'
#' [NIMBLE](https://r-nimble.org) is more complicated than most R
#' packages to install.  In particular, it requires a functional C++
#' compiler toolchain in order to compile and run models.  As a result,
#' it is often challenging to install.  The [nimble_test()] function
#' tests whether or not the [NIMBLE](https://r-nimble.org) installation
#' is functional by compiling a simple model.
#'
#' @param ... Additional arguments passed to [nimble::compileNimble()].
#'    The most likely to be of use is `showCompilerOutput=TRUE`, which
#'    instructs [NIMBLE](https://r-nimble.org) to output the C++
#'    compiler messages.  This may be helpful for debugging
#'    non-functional installations.
#'
#' @returns invisible `TRUE`
#'
#' @details
#'
#' [nimble_test()] loads the [NIMBLE](https://r-nimble.org) package and
#' compiles a simple test model to verify that the C++ compiler
#' toolchain is functional and accessible to
#' [NIMBLE](https://r-nimble.org).  This is the only function in the
#' [nimbleExtra] package that requires any
#' [NIMBLE](https://r-nimble.org) functions.  As a result, the rest of
#' the package can be used without loading
#' [NIMBLE](https://r-nimble.org), even to facilitate the use of data
#' structures produced by [NIMBLE](https://r-nimble.org) functions.
#'
#' @examplesIf (identical(Sys.getenv("NOT_CRAN"), "true") || identical(Sys.getenv("IN_PKGDOWN"), "true"))
#'
#' nimble_test()
#'
#' @export
#'
nimble_test <- function(...) {
  cat(R.version[["version.string"]], "\n\n")

  # XXX - without loading NIMBLE, the call to nimble::nimbleModel()
  #       gives the following error during package testing with
  #       devtools::test():
  #
  #       Error ('test-nimble_test.R:6:3'): nimble_test works
  #       Error in `getNimbleOption("determinePredictiveNodesInModel")`: could not find function "getNimbleOption"
  #       Backtrace:
  #            ▆
  #         1. ├─testthat::expect_true(nimble_test()) at test-nimble_test.R:6:3
  #         2. │ └─testthat::quasi_label(enquo(object), label)
  #         3. │   └─rlang::eval_bare(expr, quo_get_env(quo))
  #         4. └─nimbleExtra::nimble_test()
  #         5.   └─nimble::nimbleModel(...) at nimbleExtra/R/nimble_test.R:60:3
  #         6.     └─md$newModel(...)
  #         7.       └─nimble (local) modelClass(name = modelName)
  #         8.         └─global newClass(inputList = inputList, name = name)
  #         9.           └─methods::new(`<chr>`, ...)
  #        10.             ├─methods::initialize(value, ...)
  #        11.             └─methods::initialize(value, ...)
  #        12.               └─.Object$initialize(...)
  #        13.                 └─init_isDataEnv()
  #
  #       Therefore, explicitly load NIMBLE to perform the test.
  #
  #       [ Chris Paciorek email: 2025-12-08 ] Yes, that should
  #       work. It looks like we need to tweak how `getNimbleOption`
  #       is called when the model is built.  I'll plan to fix this in
  #       our release of version 1.4.0 which should occur this week or
  #       next.
  #
  #       [ 2026-04-03 ] Same error in nimble v1.4.2
  #
  nimble_installed <- requireNamespace("nimble")

  # XXX - the following should never happen if nimble is installed properly
  #
  if (!nimble_installed) {
    cat("\n")
    cat("NIMBLE is not installed and therefore not tested.  Be sure it is installed:\n")
    cat()
    cat("     install.packages(\"nimble\")\n")
    cat()
    return (FALSE)
  }

  # XXX - avoid R CMD check warnings
  #
  # * checking dependencies in R code ... WARNING
  # 'library' or 'require' call not declared from: 'nimble'
  # 'library' or 'require' call to 'nimble' in package code.
  #   Please use :: or requireNamespace() instead.
  #   See section 'Suggested packages' in the 'Writing R Extensions' manual.
  #
  # nimble_loaded <- require("nimble")
  nimble_loaded <- do.call(require,list("nimble", character.only=TRUE))

  # XXX - the following should never happen if nimble is installed properly
  #
  if (!nimble_loaded) {
    cat("\n")
    cat("NIMBLE is not loaded and therefore not tested.  Be sure it is installed:\n")
    cat()
    cat("     install.packages(\"nimble\")\n")
    cat()
    return (FALSE)
  }

  cat("NIMBLE version",as.character(utils::packageVersion("nimble")),"\n\n")

  MCMC_code <- nimble::nimbleCode({
     one ~ dbern(p)
     p ~ dunif(0,1)
  })

  MCMC_model <- nimble::nimbleModel(
    code=MCMC_code,
    constants=list(),
    data=list(one=1),
    inits=list(p=0.5)
  )

  nimble::compileNimble(MCMC_model,...)
  return (invisible(TRUE))
}
