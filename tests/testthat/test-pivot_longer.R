# test-pivot_longer.R
#

test_that("pivot_longer(!posterior_key()) works", {
  mcmc_samples <- nimble_data_m1_s1_w0_a0_c1 |> samples()
  expect_warning(df <- mcmc_samples |> tidyr::pivot_longer(!posterior_key()))
  expect_equal(nrow(df),2 * nrow(mcmc_samples))
  expect_equal(ncol(df),5)
  expect_equal(names(df),c(".chain",".iteration",".draw","name","value"))
})

test_that("pivot_longer(!posterior_summary_key()) works", {
  mcmc_samples <- nimble_data_m1_s1_w0_a0_c1 |> samples()
  mcmc_summary <- mcmc_samples |> summary()
  df <- mcmc_summary |> tidyr::pivot_longer(!posterior_summary_key())
  expect_equal(nrow(df),nrow(mcmc_summary) * (ncol(mcmc_summary) - 1))
  expect_equal(ncol(df),3)
  expect_equal(names(df),c("variable","name","value"))
})
