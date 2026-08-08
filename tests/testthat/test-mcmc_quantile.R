# test-mcmc_quantile.R
#

test_that("nimbleExtra::mcmc_quantile()", {
  df <- data.frame(x=1:100)
  r <- 1
  q <- df |> nimbleExtra::mcmc_quantile(x,rank=r)
  expected <- df$x[r]
  expect_equal(q,expected)
})

test_that("mcmc_quantile(vector)", {
  n <- 10
  x <- 1:n
  for (i in 1:n) {
    r <- i
    q <- x |> mcmc_quantile(rank=r)
    expected <- x[r]
    expect_equal(q,expected)
  }
})

test_that("mcmc_quantile(rank=i)", {
  n <- 10
  df <- data.frame(x=1:n)
  for (i in 1:n) {
    r <- i
    q <- df |> mcmc_quantile(x,rank=r)
    expected <- df$x[r]
    expect_equal(q,expected)
  }
})

test_that("mcmc_quantile(rank=i): reversed", {
  n <- 10
  df <- data.frame(x=n:1)
  for (i in 1:n) {
    r <- i
    q <- df |> mcmc_quantile(x,rank=r)
    expected <- (1:n)[r]
    expect_equal(q,expected)
  }
})

test_that("mcmc_quantile(rank=i)", {
  n <- 10
  df <- data.frame(x=1:n, p=(1:n)/n)
  for (i in 1:n) {
    r <- i
    q <- df |> mcmc_quantile(x,rank=r)
    expected <- df$x[r]
    expect_equal(q,expected)
  }
})

test_that("mcmc_quantile(rank=+Inf)", {
  n <- 10
  df <- data.frame(x=1:n, p=(1:n)/n)
  r <- +Inf
  q <- df |> mcmc_quantile(x,rank=r)
  expected <- df$x[n]
  expect_equal(q,expected)
})

test_that("mcmc_quantile(rank=i): vector", {
  n <- 10
  df <- data.frame(x=1:n, p=(1:n)/n)
  r <- rep(1:n,2)
  q <- df |> mcmc_quantile(x,rank=r)
  expected <- c(df$x,df$x)
  expect_equal(q,expected)
})

test_that("mcmc_quantile(p=0)", {
  n <- 10
  df <- data.frame(x=1:n)
  p <- 0
  q <- df |> mcmc_quantile(x,p=p)
  expected <- df$x[1]
  expect_equal(q,expected)
})

test_that("mcmc_quantile(p=1)", {
  n <- 10
  df <- data.frame(x=1:n)
  p <- 1
  q <- df |> mcmc_quantile(x,p=p)
  expected <- df$x[n]
  expect_equal(q,expected)
})

test_that("mcmc_quantile(p=i/n, integer n*p)", {
  n <- 4
  m <- 4
  df <- data.frame(x=1:n,p=(1:n)/n)
  for (i in 0:m) {
    p <- i / m
    q <- df |> mcmc_quantile(x,p=p)
    r <- n * p
    if (p == 0) { expected <- df$x[1] }
    else if (r == ceiling(r)) { expected <- (df$x[r] + df$x[min(r+1,n)]) / 2 }
    else { expected <- df$x[r] }
    expect_equal(q,expected)
  }
})

test_that("mcmc_quantile(p=i/n, non-integer n*p)", {
  n <- 4
  m <- 4
  df <- data.frame(x=1:n,p=(1:n)/n-1/(2*n))
  for (i in 1:n) {
    p <- df$p[i]
    expected <- df$x[i]
    q <- df |> mcmc_quantile(x,p=p)
    expect_equal(q,expected)
  }
})

test_that("mcmc_quantile(p=i/n, non-integer n*p)", {
  n <- 4
  df <- data.frame(x=1:n,p=(1:n)/n)
  q <- df |> mcmc_quantile(x,p=0.1)
  expected <- df$x[1]
  expect_equal(q,expected)
})

test_that("mcmc_quantile(vector p)", {
  n <- 4
  df <- data.frame(x=1:n,p=(1:n)/n)
  q <- df |> mcmc_quantile(x,p=c(0.1,0.3,0.6,0.8,0,1,0.25))
  expected <- c(df$x,df$x[1],df$x[n],(df$x[1]+df$x[2])/2)
  expect_equal(q,expected)
})

test_that("mcmc_quantile(vector NA)", {
  n <- 4
  n_NA <- 3
  x <- c(1:n,rep(NA,n_NA))
  q <- x |> mcmc_quantile(p=c(0.1,0.3,0.6,0.8,0,1,0.25))
  expected <- c(x[1:n],x[1],x[n],(x[1]+x[2])/2)
  expect_equal(q,expected)
})

test_that("mcmc_quantile(df NA)", {
  n <- 4
  n_NA <- 3
  df <- data.frame(x=c(1:n,rep(NA,n_NA)),p=c((1:n)/n,rep(NA,n_NA)))
  q <- df |> mcmc_quantile(x,p=c(0.1,0.3,0.6,0.8,0,1,0.25))
  expected <- c(df$x[1:n],df$x[1],df$x[n],(df$x[1]+df$x[2])/2)
  expect_equal(q,expected)
})
