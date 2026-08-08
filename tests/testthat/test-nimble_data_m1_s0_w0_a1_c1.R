# test-nimble_data_m1_s0_w0_a1_c1.R
#

test_that("str() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_true(TRUE)
})

test_that("is.list() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(is.list(df))
})

test_that("is_mcmc_list() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(is_mcmc_list(df))
})

test_that("is.matrix() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_true(is.matrix(df))
})

test_that("is_mcmc_matrix() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_true(is_mcmc_matrix(df))
})

test_that("is_samples_matrix() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(is_samples_matrix(df))
})

test_that("is_summary_matrix() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(is_summary_matrix(df))
})

test_that("list_has_chain1() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(list_has_chain1(df))
})

test_that("list_has_samples() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(list_has_samples(df))
})

test_that("list_has_summary() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(list_has_summary(df))
})

test_that("list_samples_is_list() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(list_samples_is_list(df))
})

test_that("list_samples_is_mcmc_list() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(list_samples_is_mcmc_list(df))
})

test_that("list_samples_is_matrix() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(list_samples_is_matrix(df))
})

test_that("list_samples_is_mcmc_matrix() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(list_samples_is_mcmc_matrix(df))
})

test_that("list_samples_is_samples_matrix() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(list_samples_is_samples_matrix(df))
})

test_that("list_chain1_is_mcmc_matrix() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(list_chain1_is_mcmc_matrix(df))
})

test_that("list_chain1_is_samples_matrix() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(list_chain1_is_samples_matrix(df))
})

test_that("list_chain1_is_summary_matrix() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_false(list_chain1_is_summary_matrix(df))
})

test_that("n_chains() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  expect_equal(n_chains(df),1)
})

test_that("samples() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  m <- 500
  n <- 5
  expect_equal(df |> samples() |> nrow(),m)
  expect_equal(df |> samples() |> ncol(),n)
})

test_that("coda_samples() works", {
  df <- nimble_data_m1_s0_w0_a1_c1
  n <- 1
  expect_true(df |> coda_samples() |> coda::is.mcmc.list())
  expect_equal(df |> coda_samples() |> length(),n)
})
