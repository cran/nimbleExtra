# test-coda_samples.R
#

test_that("coda_samples(no samples, 1) works", {
  df <- nimble_data_m0_s0_w0_a0_c1
  expect_true(is.null(df |> coda_samples()))
})

test_that("coda_samples(no samples, 1) works", {
  df <- nimble_data_m0_s1_w0_a0_c1
  expect_true(is.null(df |> coda_samples()))
})

test_that("coda_samples(no summary, 1) works", {
  df <- nimble_data_m1_s0_w0_a0_c1
  n <- 500

  expect_true(df |> coda_samples() |> is_mcmc_list())
  expect_true(df |> coda_samples(NA) |> is_mcmc_list())
  expect_true(df |> coda_samples(1) |> is_mcmc_list())
  expect_true(df |> coda_samples(c(1)) |> is_mcmc_list())

  expect_equal(df |> coda_samples() |> length(),1)
  expect_equal(df |> coda_samples(NA) |> length(),1)
  expect_equal(df |> coda_samples(1) |> length(),1)
  expect_equal(df |> coda_samples(c(1)) |> length(),1)

  expect_equal((df |> coda_samples())[[1]] |> colnames(),c("mu","sigma"))
  expect_equal((df |> coda_samples())[[1]] |> nrow(),n)
  expect_equal((df |> coda_samples(NA))[[1]] |> nrow(),n)
  expect_equal((df |> coda_samples(1))[[1]] |> nrow(),n)
  expect_equal((df |> coda_samples(c(1)))[[1]] |> nrow(),n)
})

test_that("coda_samples(no summary, 2) works", {
  df <- nimble_data_m1_s0_w0_a0_c2
  n <- 500

  expect_true(df |> coda_samples() |> is_mcmc_list())
  expect_true(df |> coda_samples(NA) |> is_mcmc_list())
  expect_true(df |> coda_samples(1) |> is_mcmc_list())
  expect_true(df |> coda_samples(c(1)) |> is_mcmc_list())
  expect_true(df |> coda_samples(c(1,2)) |> is_mcmc_list())

  expect_equal(df |> coda_samples() |> length(),2)
  expect_equal(df |> coda_samples(NA) |> length(),2)
  expect_equal(df |> coda_samples(1) |> length(),1)
  expect_equal(df |> coda_samples(c(1)) |> length(),1)
  expect_equal(df |> coda_samples(c(1,2)) |> length(),2)

  expect_equal((df |> coda_samples())[[1]] |> colnames(),c("mu","sigma"))
  expect_equal((df |> coda_samples())[[2]] |> colnames(),c("mu","sigma"))
  expect_equal((df |> coda_samples())[[1]] |> nrow(),n)
  expect_equal((df |> coda_samples(NA))[[1]] |> nrow(),n)
  expect_equal((df |> coda_samples(1))[[1]] |> nrow(),n)
  expect_equal((df |> coda_samples(c(1)))[[1]] |> nrow(),n)
  expect_equal((df |> coda_samples(c(1,2)))[[1]] |> nrow(),n)
})

test_that("coda_samples(summary, 1) works", {
  df <- nimble_data_m1_s1_w0_a0_c1
  n <- 500

  expect_true(df |> coda_samples() |> is_mcmc_list())
  expect_true(df |> coda_samples(NA) |> is_mcmc_list())
  expect_true(df |> coda_samples(1) |> is_mcmc_list())
  expect_true(df |> coda_samples(c(1)) |> is_mcmc_list())

  expect_equal(df |> coda_samples() |> length(),1)
  expect_equal(df |> coda_samples(NA) |> length(),1)
  expect_equal(df |> coda_samples(1) |> length(),1)
  expect_equal(df |> coda_samples(c(1)) |> length(),1)

  expect_equal((df |> coda_samples())[[1]] |> colnames(),c("mu","sigma"))
  expect_equal((df |> coda_samples())[[1]] |> nrow(),n)
  expect_equal((df |> coda_samples(NA))[[1]] |> nrow(),n)
  expect_equal((df |> coda_samples(1))[[1]] |> nrow(),n)
  expect_equal((df |> coda_samples(c(1)))[[1]] |> nrow(),n)
})

test_that("coda_samples(summary, 2) works", {
  df <- nimble_data_m1_s1_w0_a0_c2
  n <- 500

  expect_true(df |> coda_samples() |> is_mcmc_list())
  expect_true(df |> coda_samples(NA) |> is_mcmc_list())
  expect_true(df |> coda_samples(1) |> is_mcmc_list())
  expect_true(df |> coda_samples(c(1)) |> is_mcmc_list())

  expect_equal(df |> coda_samples() |> length(),2)
  expect_equal(df |> coda_samples(NA) |> length(),2)
  expect_equal(df |> coda_samples(1) |> length(),1)
  expect_equal(df |> coda_samples(c(1)) |> length(),1)
  expect_equal(df |> coda_samples(c(1,2)) |> length(),2)

  expect_equal((df |> coda_samples())[[1]] |> colnames(),c("mu","sigma"))
  expect_equal((df |> coda_samples())[[1]] |> nrow(),n)
  expect_equal((df |> coda_samples(NA))[[1]] |> nrow(),n)
  expect_equal((df |> coda_samples(1))[[1]] |> nrow(),n)
  expect_equal((df |> coda_samples(c(1)))[[1]] |> nrow(),n)
})

test_that("coda_samples summary works", {
  l <- nimble_data_m1_s0_w0_a0_c1 |> coda_samples() |> summary()
  expect_true(is_summary_mcmc(l))
  expect_equal(l |> names(),c("statistics","quantiles","start","end","thin","nchain"))
  expect_equal(l |> length(),6)
})

test_that("extract means from coda_samples works", {
  l <- nimble_data_m1_s0_w0_a0_c1 |> coda_samples() |> summary()
  s <- l$statistics

  expect_equal(nrow(s),2)
  expect_equal(ncol(s),4)
  expect_equal(rownames(s),c("mu","sigma"))
  expect_equal(colnames(s),c("Mean","SD","Naive SE","Time-series SE"))
})
