# test-nimble_summary.R
#

test_that("nimble_summary(0) returns NULL", {
  df <- nimble_data_m1_s0_w0_a1_c2
  summary <- df |> nimble_summary()
  expect_true(summary |> is.null())
})


test_that("nimble_summary(1) works", {
  df <- nimble_data_m1_s1_w1_a1_c1
  summary <- df |> nimble_summary()
  expect_true(summary |> is_summary_matrix())
})

test_that("nimble_summary(2) works", {
  df <- nimble_data_m1_s1_w1_a1_c2
  summary <- df |> nimble_summary()
  expect_true(summary |> is.list())
  expect_equal(summary |> length(),3)
})

