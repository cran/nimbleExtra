# test-stat_quantile_line.R
#

test_that("stat_quantile_line: median (default)",{
  m <- 10
  n <- 100
  df <- data.frame(x=rep(0:m,n)) |> dplyr::mutate(y=rnorm((m+1)*n))

  f <- ggplot2::ggplot(df, ggplot2::aes(x,y)) +
    stat_quantile_line(p=0.25) +
    stat_quantile_line(p=0.50) +
    stat_quantile_line(p=0.75)
  expect_no_error(print(f))
})

test_that("stat_quantile_line: median (default), geom=step",{
  m <- 10
  n <- 100
  df <- data.frame(x=rep(0:m,n)) |> dplyr::mutate(y=rnorm((m+1)*n))

  f <- ggplot2::ggplot(df, ggplot2::aes(x,y)) +
    stat_quantile_line(geom="step", p=0.25) +
    stat_quantile_line(geom="step", p=0.50) +
    stat_quantile_line(geom="step", p=0.75)
  expect_no_error(print(f))
})
