# test-nimble_waic.R
#

test_that("nimble_waic() works", {
  df <- nimble_data_m1_s1_w1_a1_c2
  waic <- df |> nimble_waic()
  expect_true(waic |> is_waic())
})

test_that("nimble_waic() returns NULL", {
  df <- nimble_data_m1_s1_w0_a1_c2
  waic <- df |> nimble_waic()
  expect_true(waic |> is.null())
})

