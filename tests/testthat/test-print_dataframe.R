# test-print_dataframe.R
#

test_that("print_dataframe() fails for non-data.frame",{
  expect_no_error(print_dataframe(NULL))
  expect_no_error(print_dataframe(NA))
  expect_no_error(print_dataframe(""))
  expect_no_error(print_dataframe("abc"))
  expect_no_error(print_dataframe(list()))
  expect_no_error(print_dataframe(numeric()))
  expect_no_error(print_dataframe(1:10))
  expect_no_error(print_dataframe(data.frame(), output=""))
})

test_that("print_dataframe(default) works",{
  df <- nimble_data_m1_s0_w0_a0_c2 |> samples()
  expect_snapshot_output(print_dataframe(df))
})

test_that("print_dataframe(nothing) works",{
  df <- nimble_data_m1_s0_w0_a0_c2 |> samples()
  expect_snapshot_output(print_dataframe(df,output="   "))
})

test_that("print_dataframe(empty) works",{
  df <- nimble_data_m1_s0_w0_a0_c2 |> samples()
  expect_snapshot_output(print_dataframe(df,"===> empty:",output="   "))
})

test_that("print_dataframe(str) works",{
  df <- nimble_data_m1_s0_w0_a0_c2 |> samples()
  expect_snapshot_output(print_dataframe(df,"===> str:",output="str"))
})

test_that("print_dataframe(summary) works",{
  df <- nimble_data_m1_s0_w0_a0_c2 |> samples()
  expect_snapshot_output(print_dataframe(df,"===> summary:",output="summary"))
})

test_that("print_dataframe(df) works",{
  df <- nimble_data_m1_s0_w0_a0_c2 |> samples()
  expect_snapshot_output(print_dataframe(df,"===> df:",output="df"))
})

test_that("print_dataframe(head) works",{
  df <- nimble_data_m1_s0_w0_a0_c2 |> samples()
  expect_snapshot_output(print_dataframe(df,"===> head:",output="head"))
})

test_that("print_dataframe(tail) works",{
  df <- nimble_data_m1_s0_w0_a0_c2 |> samples()
  expect_snapshot_output(print_dataframe(df,"===> tail:",output="tail"))
})

test_that("print_dataframe(head,tail) works",{
  df <- nimble_data_m1_s0_w0_a0_c2 |> samples()
  expect_snapshot_output(print_dataframe(df,"===> head, tail:",output=" head , tail  "))
})

test_that("print_dataframe(str,head,tail) works",{
  df <- nimble_data_m1_s0_w0_a0_c2 |> samples()
  expect_snapshot_output(print_dataframe(df,"===> str, head, tail:",output=" str , head , tail  "))
})

test_that("print_dataframe(...) works",{
  df <- nimble_data_m1_s0_w0_a0_c2 |> samples()
  expect_snapshot_output(print_dataframe(df,"===> ... [",1,", ",3.14159,", ",NA,", ",NULL,"]:",output=""))
})

