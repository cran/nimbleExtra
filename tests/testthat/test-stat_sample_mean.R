# test-stat_sample_mean.R
#

test_that("geom_vline + stat_mean_vline",{
  message()
  f <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
  ggplot2::ggplot() +
  ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
  ggplot2::geom_vline(ggplot2::aes(xintercept=mu), stat="mean_vline")
  expect_no_error(print(f))
})

test_that("stat_mean_vline",{
  message()
  f <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
  ggplot2::ggplot() +
  ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
  stat_mean_vline(ggplot2::aes(xintercept=mu))
  expect_no_error(print(f))
})

test_that("stat_sample_mean + geom_vline",{
  message()
  f <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
  ggplot2::ggplot() +
  ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
  stat_sample_mean(ggplot2::aes(xintercept=mu), geom="vline")
  expect_no_error(print(f))
})

test_that("geom_hline + stat_mean_hline",{
  message()
  f <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
  ggplot2::ggplot() +
  ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
  ggplot2::geom_hline(ggplot2::aes(yintercept=mu), stat="mean_hline")
  expect_no_error(print(f))
})

test_that("stat_mean_hline",{
  message()
  f <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
  ggplot2::ggplot() +
  ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
  stat_mean_hline(ggplot2::aes(yintercept=mu))
  expect_no_error(print(f))
})

test_that("stat_sample_mean + geom_hline",{
  message()
  f <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
  ggplot2::ggplot() +
  ggplot2::geom_point(ggplot2::aes(x=mu, y=sigma)) +
  stat_sample_mean(ggplot2::aes(yintercept=mu), geom="hline")
  expect_no_error(print(f))
})

test_that("geom_abline + stat_mean_abline",{
  message()
  f <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
  ggplot2::ggplot() +
  ggplot2::geom_abline(ggplot2::aes(intercept=mu, slope=sigma), stat="mean_abline")
  expect_no_error(print(f))
})

test_that("stat_mean_abline",{
  message()
  f <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
  ggplot2::ggplot() +
  stat_mean_abline(ggplot2::aes(intercept=mu, slope=sigma))
  expect_no_error(print(f))
})

test_that("stat_sample_mean + geom_abline",{
  message()
  f <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
  ggplot2::ggplot() +
  stat_sample_mean(ggplot2::aes(intercept=mu, slope=sigma), geom="abline")
  expect_no_error(print(f))
})

test_that("geom_point + stat_sample_mean",{
  message()
  f <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
  ggplot2::ggplot(ggplot2::aes(x=mu, y=sigma)) +
  ggplot2::geom_point() +
  ggplot2::geom_point(stat="sample_mean",color="red", size=3)
  expect_no_error(print(f))
})

test_that("stat_sample_mean",{
  message()
  f <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
  ggplot2::ggplot(ggplot2::aes(x=mu, y=sigma)) +
  ggplot2::geom_point() +
  stat_sample_mean(color="red", size=3)
  expect_no_error(print(f))
})

test_that("stat_sample_mean: density histogram",{
  message()
  f <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
  ggplot2::ggplot() +
  ggplot2::geom_histogram(ggplot2::aes(x=mu, y=ggplot2::after_stat(density)), bins=30) +
  stat_mean_vline(ggplot2::aes(xintercept=mu))
  expect_no_error(print(f))
})

test_that("stat_sample_mean: count histogram",{
  message()
  f <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
  ggplot2::ggplot() +
  ggplot2::geom_histogram(ggplot2::aes(x=mu), bins=30) +
  stat_mean_vline(ggplot2::aes(xintercept=mu))
  expect_no_error(print(f))
})

test_that("stat_sample_mean: scatter plot",{
  message()
  f <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
  ggplot2::ggplot(mapping=ggplot2::aes(x=mu, y=sigma)) +
  ggplot2::geom_point() +
  stat_mean_vline(ggplot2::aes(xintercept=mu), inherit.aes=FALSE) +
  stat_mean_hline(ggplot2::aes(yintercept=mu), inherit.aes=FALSE) +
  stat_sample_mean()
  expect_no_error(print(f))
})
