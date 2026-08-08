# test-MCMC_initial_values.R
#

test_that("MCMC_initial_values() works", {
  chains <- 2
  template <- list(a0=runif(1,-1,+1),	# XXX - random value, not function
                   a1=function(){ runif(1,-1,+1) },
		   sigma=function(){ runif(1,0,1) })
  initial_values <- template |> MCMC_initial_values(chains=chains)
  expect_equal(length(initial_values),chains)
  for (i in 1:chains) {
    expect_equal(length(initial_values[[i]]),length(template))
    expect_equal(names(initial_values[[i]]),c("a0","a1","sigma"))
  }
  expect_true(initial_values[[1]][[1]] == initial_values[[2]][[1]])
  for (i in 2:length(template)) {
    expect_false(initial_values[[1]][[i]] == initial_values[[2]][[i]])
  }
})
