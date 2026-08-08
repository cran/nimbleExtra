# test-nimble_test.R
#

test_that("nimble_test works", {
  message()
  expect_true(nimble_test() == isNamespaceLoaded("nimble"))
})
