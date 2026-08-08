# test-stat_quantile_ribbon.R
#

test_that("stat_quantile_line: median (default)",{
  m <- 10
  n <- 100
  df <- data.frame(x=rep(0:m,n)) |> dplyr::mutate(y=rnorm((m+1)*n))

  f <- ggplot2::ggplot(df, ggplot2::aes(x,y)) +
    stat_quantile_ribbon(quantiles=c(0.025,0.975),fill="gray90") +
    stat_quantile_ribbon(quantiles=c(0.1,0.9),fill="gray70") +
    stat_quantile_ribbon(quantiles=c(0.25,0.75),fill="gray50")
  expect_no_error(print(f))
})
