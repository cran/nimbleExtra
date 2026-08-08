# test-predicates.R
#

test_that("is_draws_df works", {
  zero <- 0
  df <- nimble_data_m1_s0_w0_a0_c1 |> samples()
  expect_true(is_draws_df(df))
  expect_false(is_draws_df(zero))
  expect_false(is_draws_summary(df))
  expect_true(is.list(df))
})

test_that("is_draws_summary works", {
  zero <- 0
  df <- nimble_data_m1_s0_w0_a0_c1 |> samples() |> summary()
  expect_true(is_draws_summary(df))
  expect_false(is_draws_df(zero))
  expect_false(is_draws_df(df))
  expect_true(is.list(df))
})
