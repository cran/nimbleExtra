# test-probability.R
#

test_that("probability() works (p FALSE/TRUE)", {
  m <- 10
  n <- 80
  df <- data.frame(p=c(rep(FALSE,m),rep(TRUE,n)))
  p <- df |> probability(p)
  expected <- n / (m + n)
  expect_equal(p,expected)
})

test_that("probability() works (p 0/1)", {
  m <- 10
  n <- 80
  df <- data.frame(p=c(rep(0,m),rep(1,n)))
  p <- df |> probability(p)
  expected <- n / (m + n)
  expect_equal(p,expected)
})

test_that("probability() works (marginal mu)", {
  m <- 0.5
  df <- nimble_data_m1_s0_w0_a0_c1 |> samples()
  p <- df |> probability(mu < m)
  expected <- sum(df$mu < m) / nrow(df)
  expect_equal(p,expected)
})

test_that("probability() works (marginal sigma)", {
  s <- 1
  df <- nimble_data_m1_s0_w0_a0_c1 |> samples()
  p <- df |> probability(sigma < s)
  expected <- sum(df$sigma < s) / nrow(df)
  expect_equal(p,expected)
})

test_that("probability() works (joint mu + sigma)", {
  m <- 0.5
  s <- 1
  df <- nimble_data_m1_s0_w0_a0_c1 |> samples()
  p <- df |> probability(mu < m & sigma < s)
  expected <- sum(df$mu < m & df$sigma < s) / nrow(df)
  expect_equal(p,expected)
})
