# test-stats.R
#

test_that("stats() works", {
  df <- nimble_data_m1_s0_w0_a0_c1 %>% samples()
  s <- df %>% stats()
  expected <- df %>% summary() %>% as.data.frame()
  expect_equal(class(s),"numeric")
  expect_true(s["mu"] == expected[1,"mean"])
  expect_true(s["sigma"] == expected[2,"mean"])
})

test_that("stats(mean) works", {
  df <- nimble_data_m1_s0_w0_a0_c1 %>% samples()
  s <- df %>% stats("mean")
  expected <- df %>% summary() %>% as.data.frame()
  expect_true(s["mu"] == expected[1,"mean"])
  expect_true(s["sigma"] == expected[2,"mean"])
})

test_that("stats(sd) works", {
  df <- nimble_data_m1_s0_w0_a0_c1 %>% samples()
  s <- df %>% stats("sd")
  expected <- df %>% summary() %>% as.data.frame()
  expect_true(s["mu"] == expected[1,"sd"])
  expect_true(s["sigma"] == expected[2,"sd"])
})

test_that("stats(rhat) works", {
  df <- nimble_data_m1_s0_w0_a0_c1 %>% samples()
  s <- df %>% stats("rhat")
  expected <- df %>% summary() %>% as.data.frame()
  expect_true(s["mu"] == expected[1,"rhat"])
  expect_true(s["sigma"] == expected[2,"rhat"])
})

test_that("stats(cv) works", {
  df <- nimble_data_m1_s0_w0_a0_c1 %>% samples()
  s <- df %>% stats("cv")
  expected <- df %>% summary() %>% as.data.frame()
  expect_true(s["mu"] == expected[1,"sd"] / expected[1,"mean"])
  expect_true(s["sigma"] == expected[2,"sd"] / expected[2,"mean"])
})

test_that("stats(min) works", {
  df <- nimble_data_m1_s0_w0_a0_c1 %>% samples()
  s <- df %>% stats("min")
  expect_true(s[".chain"] == 1)
  expect_true(s[".iteration"] == 1)
  expect_true(s[".draw"] == 1)
  expect_true(s["mu"] == min(df$mu))
  expect_true(s["sigma"] == min(df$sigma))
})

test_that("stats(max) works", {
  df <- nimble_data_m1_s0_w0_a0_c1 %>% samples()
  s <- df %>% stats("max")
  expect_true(s[".chain"] == 1)
  expect_true(s[".iteration"] == s[".draw"])
  expect_true(s["mu"] == max(df$mu))
  expect_true(s["sigma"] == max(df$sigma))
})

test_that("stats(df) works", {
  df <- nimble_data_m1_s0_w0_a0_c1 %>% samples()
  s <- df %>% stats(type="df")
  expected <- df %>% summary() %>% as.data.frame()
  expect_equal(class(s),"data.frame")
  expect_equal(s[1,"mu"], expected[1,"mean"])
  expect_equal(s[1,"sigma"], expected[2,"mean"])
})

