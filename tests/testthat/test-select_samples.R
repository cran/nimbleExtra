# test-select_samples.R
#

test_that("select_samples() works", {
  df <- data.frame(x=1:100, y=0)
  s <- df |> select_samples()
  expect_equal(nrow(s), 0)
  expect_equal(s$x, df$x[FALSE])
})

test_that("select_samples(n=NULL) works", {
  df <- data.frame(x=1:100, y=0)
  s <- df |> select_samples(n=NULL)
  expect_equal(nrow(s), 0)
  expect_equal(s$x, df$x[FALSE])
})

test_that("select_samples(n=NA) works", { 
  df <- data.frame(x=1:100, y=0)
  s <- df |> select_samples(n=NA)
  expect_equal(nrow(s), 0)
  expect_equal(s$x, df$x[FALSE])
})

test_that("select_samples() retains class", {
  df_class <- c("data.frame","other")
  df <- data.frame(x=1:100, y=0)
  class(df) <- df_class
  s <- df |> select_samples()
  expect_equal(class(s), df_class)
})

test_that("select_samples(n=9) works", {
  df <- data.frame(x=1:100, y=0)
  n <- 9
  s <- df |> select_samples(n)
  expect_equal(s |> dplyr::group_vars(), character())
  expect_equal(names(s),names(df))
  expect_equal(nrow(s), n)
  expect_equal(s$x, c(11, 22, 33, 44, 56, 67, 78, 89, 100))
})

test_that("select_samples(n=10) works", {
  df <- data.frame(x=1:100, y=0)
  n <- 10
  s <- df |> select_samples(n)
  expect_equal(s |> dplyr::group_vars(), character())
  expect_equal(names(s),names(df))
  expect_equal(nrow(s), n)
  expect_equal(s$x, seq(10,100,by=10))
})

test_that("select_samples(n=11) works", {
  df <- data.frame(x=1:100, y=0)
  n <- 11
  s <- df |> select_samples(n)
  expect_equal(s |> dplyr::group_vars(), character())
  expect_equal(names(s),names(df))
  expect_equal(nrow(s), n)
  expect_equal(s$x, c(9, 18, 27, 36, 45, 55, 64, 73, 82, 91, 100))
})

test_that("select_samples(n=9) works within chains", {
  df_1 <- data.frame(x=1:100, y=0, .chain=1)
  df_2 <- data.frame(x=1:100, y=0, .chain=2)
  df <- rbind(df_1, df_2)
  n <- 9
  s <- df |> dplyr::group_by(.chain) |> select_samples(n)
  expect_equal(s |> dplyr::group_vars(), ".chain")
  expect_equal(sort(names(s)),sort(names(df)))
  expect_equal(nrow(s), 2 * n)
  expect_equal(s$x, rep(c(11, 22, 33, 44, 56, 67, 78, 89, 100), 2))
})

test_that("select_samples(n=10) works within chains", {
  df_1 <- data.frame(x=1:100, y=0, .chain=1)
  df_2 <- data.frame(x=1:100, y=0, .chain=2)
  df <- rbind(df_1, df_2)
  n <- 10
  s <- df |> dplyr::group_by(.chain) |> select_samples(n)
  expect_equal(s |> dplyr::group_vars(), ".chain")
  expect_equal(sort(names(s)),sort(names(df)))
  expect_equal(nrow(s), 2 * n)
  expect_equal(s$x, rep(seq(10,100,by=10),2))
})

test_that("select_samples(n=11) works within chains", {
  df_1 <- data.frame(x=1:100, y=0, .chain=1)
  df_2 <- data.frame(x=1:100, y=0, .chain=2)
  df <- rbind(df_1, df_2)
  n <- 11
  s <- df |> dplyr::group_by(.chain) |> select_samples(n)
  expect_equal(s |> dplyr::group_vars(), ".chain")
  expect_equal(sort(names(s)),sort(names(df)))
  expect_equal(nrow(s), 2 * n)
  expect_equal(s$x, rep(c(9, 18, 27, 36, 45, 55, 64, 73, 82, 91, 100),2))
})

test_that("select_samples(n=-91) works", {
  df <- data.frame(x=1:100, y=0)
  n <- -91
  s <- df |> select_samples(n)
  expect_equal(s |> dplyr::group_vars(), character())
  expect_equal(names(s),names(df))
  expect_equal(nrow(s), 100 - abs(n))
  expect_equal(s$x, c(11, 22, 33, 44, 56, 67, 78, 89, 100))
})

test_that("select_samples(n=-90) works", {
  df <- data.frame(x=1:100, y=0)
  n <- -90
  s <- df |> select_samples(n)
  expect_equal(s |> dplyr::group_vars(), character())
  expect_equal(names(s),names(df))
  expect_equal(nrow(s), 100 - abs(n))
  expect_equal(s$x, seq(10,100,by=10))
})

test_that("select_samples(n=-89) works", {
  df <- data.frame(x=1:100, y=0)
  n <- -89
  s <- df |> select_samples(n)
  expect_equal(s |> dplyr::group_vars(), character())
  expect_equal(names(s),names(df))
  expect_equal(nrow(s), 100 - abs(n))
  expect_equal(s$x, c(9, 18, 27, 36, 45, 55, 64, 73, 82, 91, 100))
})

test_that("select_samples() works: prop=9/100", {
  df <- data.frame(x=1:100, y=0)
  n <- 9
  s <- df |> select_samples(prop=n/100)
  expect_equal(s |> dplyr::group_vars(), character())
  expect_equal(names(s),names(df))
  expect_equal(nrow(s), n)
  expect_equal(s$x, c(11, 22, 33, 44, 56, 67, 78, 89, 100))
})

test_that("select_samples() works: prop=10/100", {
  df <- data.frame(x=1:100, y=0)
  n <- 10
  s <- df |> select_samples(prop=n/100)
  expect_equal(s |> dplyr::group_vars(), character())
  expect_equal(names(s),names(df))
  expect_equal(nrow(s), n)
  expect_equal(s$x, seq(10,100,by=10))
})

test_that("select_samples() works: prop=11/100", {
  df <- data.frame(x=1:100, y=0)
  n <- 11
  s <- df |> select_samples(prop=n/100)
  expect_equal(s |> dplyr::group_vars(), character())
  expect_equal(names(s),names(df))
  expect_equal(nrow(s), n)
  expect_equal(s$x, c(9, 18, 27, 36, 45, 55, 64, 73, 82, 91, 100))
})
