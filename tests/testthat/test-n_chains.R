# test-n_chains.R
#

test_that("extract chain(m0, s0, c1) works", {
  df <- nimble_data_m0_s0_w0_a0_c1
  expect_equal(n_chains(df),0)
})

test_that("extract chain(s0, c1) works", {
  df <- nimble_data_m1_s0_w0_a0_c1
  expect_equal(n_chains(df),1)
})

test_that("extract chain(s0, c2) works", {
  df <- nimble_data_m1_s0_w0_a0_c2
  expect_equal(n_chains(df),2)
})

test_that("extract chain(s1, c1) works", {
  df <- nimble_data_m1_s1_w0_a0_c1
  expect_equal(n_chains(df),1)
})

test_that("extract chain(s1, c2) works", {
  df <- nimble_data_m1_s1_w0_a0_c2
  expect_equal(n_chains(df),2)
})
