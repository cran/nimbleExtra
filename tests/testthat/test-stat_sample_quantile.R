# test-stat_sample_quantile.R
#

test_that("stat_sample_quantile(neither x or y)",{
  m <- 10
  n <- 100
  df <- data.frame(x=rep(0:m,n), y=rep(0:m,n))

  f <- ggplot2::ggplot(df) +
    stat_sample_quantile(p=0.25)
  expect_error(print(f))
})

test_that("stat_sample_quantile(vline)",{
  m <- 10
  n <- 100
  df <- data.frame(x=rep(0:m,n), y=rep(0:m,n))

  f <- ggplot2::ggplot(df) +
    stat_sample_quantile(ggplot2::aes(xintercept=x), geom="vline", p=0.25)
  expect_no_error(print(f))
})

test_that("stat_sample_quantile(rug, x)",{
  m <- 10
  n <- 100
  df <- data.frame(x=rep(0:m,n), y=rep(0:m,n))

  f <- ggplot2::ggplot(df) +
    stat_sample_quantile(ggplot2::aes(x), geom="rug", p=0.25)
  expect_no_error(print(f))
})

test_that("stat_sample_quantile(rug, y)",{
  m <- 10
  n <- 100
  df <- data.frame(x=rep(0:m,n), y=rep(0:m,n))

  f <- ggplot2::ggplot(df) +
    stat_sample_quantile(ggplot2::aes(y), geom="rug", p=0.25)
  expect_no_error(print(f))
})

test_that("stat_sample_quantile(rug, x, y)",{
  m <- 10
  n <- 100
  df <- data.frame(x=rep(0:m,n), y=rep(0:m,n))

  f <- ggplot2::ggplot(df) +
    stat_sample_quantile(ggplot2::aes(x,y), geom="rug", p=0.25)
  expect_no_error(print(f))
})

test_that("stat_sample_quantile(hline)",{
  m <- 10
  n <- 100
  df <- data.frame(y=rep(0:m,n), y=rep(0:m,n))

  f <- ggplot2::ggplot(df) +
    stat_sample_quantile(ggplot2::aes(yintercept=y), geom="hline", p=0.25)
  expect_no_error(print(f))
})

test_that("stat_sample_quantile(default geom,x,y)",{
  m <- 10
  n <- 100
  df <- data.frame(x=rep(0:m,n), y=rep(0:m,n))

  f <- ggplot2::ggplot(df) +
    stat_sample_quantile(ggplot2::aes(x,y), p=0.25)
  expect_no_error(print(f))
})

test_that("stat_sample_quantile(point,x,y)",{
  m <- 10
  n <- 100
  df <- data.frame(x=rep(0:m,n), y=rep(0:m,n))

  f <- ggplot2::ggplot(df) +
    stat_sample_quantile(ggplot2::aes(x,y), p=0.25)
  expect_no_error(print(f))
})
