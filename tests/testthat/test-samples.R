# test-samples.R
#

test_that("samples(no samples, 1) works", {
  df <- nimble_data_m0_s0_w0_a0_c1
  expect_equal(df |> samples(),NULL)
})

test_that("samples(no samples, 1) works", {
  df <- nimble_data_m0_s1_w0_a0_c1
  expect_equal(df |> samples(),NULL)
})

test_that("samples(no summary, 1) works", {
  df <- nimble_data_m1_s0_w0_a0_c1
  n <- 500
  expect_equal(df |> samples() |> names(),c("mu","sigma",".chain",".iteration",".draw"))
  expect_equal(df |> samples() |> nrow(),n)
  expect_equal(df |> samples(NA) |> nrow(),n)
  expect_equal(df |> samples(1) |> nrow(),n)
  expect_equal(df |> samples(c(1)) |> nrow(),n)
  expect_equal(df |> samples() |> dplyr::pull(.chain) |> unique(),c(1))
  expect_equal(df |> samples() |> dplyr::pull(.iteration) |> unique(),1:n)
  expect_equal(df |> samples() |> dplyr::pull(.draw) |> unique(),1:n)
})

test_that("samples(no summary, 2) works", {
  df <- nimble_data_m1_s0_w0_a0_c2
  n <- 500
  expect_equal(df |> samples() |> names(),c("mu","sigma",".chain",".iteration",".draw"))
  expect_equal(df |> samples() |> nrow(),2 * n)
  expect_equal(df |> samples(NA) |> nrow(),2 * n)
  expect_equal(df |> samples(1) |> nrow(),n)
  expect_equal(df |> samples(2) |> nrow(),n)
  expect_equal(df |> samples(c(1,2)) |> nrow(),2 * n)
  expect_equal(df |> samples(c(1,1)) |> nrow(),2 * n)
  expect_equal(df |> samples() |> dplyr::pull(.chain) |> unique(),c(1,2))
  expect_equal(df |> samples() |> dplyr::pull(.iteration) |> unique(),1:n)
  expect_equal(df |> samples() |> dplyr::pull(.draw) |> unique() |> sort(),1:(2*n))
})

test_that("samples(summary, 1) works", {
  df <- nimble_data_m1_s1_w0_a0_c1
  n <- 500
  expect_equal(df |> samples() |> names(),c("mu","sigma",".chain",".iteration",".draw"))
  expect_equal(df |> samples() |> nrow(),n)
  expect_equal(df |> samples(NA) |> nrow(),n)
  expect_equal(df |> samples(1) |> nrow(),n)
  expect_equal(df |> samples(c(1)) |> nrow(),n)
  expect_equal(df |> samples() |> dplyr::pull(.chain) |> unique(),c(1))
  expect_equal(df |> samples() |> dplyr::pull(.iteration) |> unique(),1:n)
  expect_equal(df |> samples() |> dplyr::pull(.draw) |> unique(),1:n)
})

test_that("samples(summary, 2) works", {
  df <- nimble_data_m1_s1_w0_a0_c2
  n <- 500
  expect_equal(df |> samples() |> names(),c("mu","sigma",".chain",".iteration",".draw"))
  expect_equal(df |> samples() |> nrow(),2 * n)
  expect_equal(df |> samples(NA) |> nrow(),2 * n)
  expect_equal(df |> samples(1) |> nrow(),n)
  expect_equal(df |> samples(2) |> nrow(),n)
  expect_equal(df |> samples(c(1,2)) |> nrow(),2 * n)
  expect_equal(df |> samples() |> dplyr::pull(.chain) |> unique(),c(1,2))
  expect_equal(df |> samples() |> dplyr::pull(.iteration) |> unique(),1:n)
  expect_equal(df |> samples() |> dplyr::pull(.draw) |> unique() |> sort(),1:(2*n))
})

test_that("samples summary works", {
  df <- nimble_data_m1_s0_w0_a0_c1 |> samples() |> summary()
  expect_equal(df |> names(),c("variable","mean","median","sd","mad","q5","q95","rhat","ess_bulk","ess_tail"))
  expect_equal(nrow(df),2)
})

test_that("extract means from samples works", {
  df_mu <- nimble_data_m1_s0_w0_a0_c1 |>
    samples() |>
    summary() |>
    dplyr::filter(variable=="mu") |>
    dplyr::rename(mu := mean) |>
    dplyr::select(mu)
  df_sigma <- nimble_data_m1_s0_w0_a0_c1 |>
    samples() |>
    summary() |>
    dplyr::filter(variable=="sigma") |>
    dplyr::rename(sigma := mean) |>
    dplyr::select(sigma)

  expect_true(inherits(df_mu,"data.frame"))
  expect_equal(names(df_mu),"mu")
  expect_equal(nrow(df_mu),1)

  expect_true(inherits(df_sigma,"data.frame"))
  expect_equal(names(df_sigma),"sigma")
  expect_equal(nrow(df_sigma),1)

  df <- df_mu |> cbind(df_sigma)

  expect_true(inherits(df,"data.frame"))
  expect_equal(names(df),c("mu","sigma"))
  expect_equal(nrow(df),1)
})

test_that("pivot means wider from samples summary works", {
  df <-
    nimble_data_m1_s0_w0_a0_c1 |>
    samples() |>
    summary() |>
    dplyr::select(variable,mean) |>
    tidyr::pivot_wider(names_from="variable", values_from="mean")

  expect_true(inherits(df,"data.frame"))
  expect_equal(names(df),c("mu","sigma"))
  expect_equal(nrow(df),1)
})
