# test-MCMC_iterations.R
#

test_that("MCMC_iterations() works", {
  expected <- 0 + 10000 * 1		     # default
  expect_equal(MCMC_iterations(), expected)
})

test_that("MCMC_iterations(42) works", {
  expected <- 0 + 42 * 1
  expect_equal(MCMC_iterations(42), expected)
})

test_that("MCMC_iterations(42,13) works", {
  expected <- 13 + 42 * 1
  expect_equal(MCMC_iterations(42,13), expected)
})

test_that("MCMC_iterations(42,13,7) works", {
  expected <- 13 + 42 * 7
  expect_equal(MCMC_iterations(42,13,7), expected)
})
