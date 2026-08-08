# test-add_predictions.R
#

test_that("add_predictions() works", {
  mcmc_samples <- nimble_data_m1_s1_w0_a0_c1 |> samples()
  n <- 10
  x <- seq(-5,+5,length.out=n)
  df <- mcmc_samples |>
    tidyr::expand_grid(x) |>
    add_predictions(function(x,mu,sigma,...) dnorm(x,mu,sigma))
  expect_equal(nrow(df),n * nrow(mcmc_samples))
  expect_equal(ncol(df),ncol(mcmc_samples)+2)
  expect_equal(names(df),c(names(mcmc_samples),"x",".prediction"))
})

test_that("add_predictions(.name) works", {
  mcmc_samples <- nimble_data_m1_s1_w0_a0_c1 |> samples()
  n <- 10
  x <- seq(-5,+5,length.out=n)
  df <- mcmc_samples |>
    tidyr::expand_grid(x) |>
    add_predictions(.name="prediction", function(x,mu,sigma,...) dnorm(x,mu,sigma))
  expect_equal(nrow(df),n * nrow(mcmc_samples))
  expect_equal(ncol(df),ncol(mcmc_samples)+2)
  expect_equal(names(df),c(names(mcmc_samples),"x","prediction"))
})
