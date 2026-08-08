# test-summary.R
#

test_that("summary (s0, c1) works",{
  df <- nimble_data_m1_s0_w0_a0_c1 |> samples()
  s <- df |> summary()
  m <- 2
  n <- 10
  expect_equal(s |> nrow(),m)
  expect_equal(s |> ncol(),n)
  expect_equal(names(s),c("variable","mean","median","sd","mad","q5","q95","rhat","ess_bulk","ess_tail"))
})

test_that("summary (s0, c2) works",{
  df <- nimble_data_m1_s0_w0_a0_c2 |> samples()
  s <- df |> summary()
  m <- 2
  n <- 10
  expect_equal(s |> nrow(),m)
  expect_equal(s |> ncol(),n)
  expect_equal(names(s),c("variable","mean","median","sd","mad","q5","q95","rhat","ess_bulk","ess_tail"))
})

test_that("summary (s1, c1) works",{
  df <- nimble_data_m1_s1_w0_a0_c1 |> samples()
  s <- df |> summary()
  m <- 2
  n <- 10
  expect_equal(s |> nrow(),m)
  expect_equal(s |> ncol(),n)
  expect_equal(names(s),c("variable","mean","median","sd","mad","q5","q95","rhat","ess_bulk","ess_tail"))
})

test_that("summary (s1, c2) works",{
  df <- nimble_data_m1_s1_w0_a0_c2 |> samples()
  s <- df |> summary()
  m <- 2
  n <- 10
  expect_equal(s |> nrow(),m)
  expect_equal(s |> ncol(),n)
  expect_equal(names(s),c("variable","mean","median","sd","mad","q5","q95","rhat","ess_bulk","ess_tail"))
})
