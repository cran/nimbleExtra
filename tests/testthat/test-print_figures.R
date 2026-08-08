# test-print_figures.R
#

test_files <- function(basenames, extensions, f) {
  extensions <- data.frame(ext=extensions)
  filenames <- data.frame(basename=basenames) |>
    dplyr::cross_join(extensions) |>
    dplyr::mutate(filename=paste0(basename,ext))
    
  expect_equal(file.exists(filenames$filename), rep(FALSE, nrow(filenames)))
  expect_no_error(f())
  expect_equal(file.exists(filenames$filename), rep(TRUE, nrow(filenames)))
  expect_equal(file.remove(filenames$filename), rep(TRUE, nrow(filenames)))
}

test_that("print_figures works",{
  h <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_histogram(ggplot2::aes(mu),bins=30)
  t <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_step(ggplot2::aes(.draw,mu))

  l <- list(histogram=h,trace=t)

  expect_no_error(l |> print_figures(basename))
})

test_that("print_figures works: bundled",{
  h <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_histogram(ggplot2::aes(mu),bins=30)
  t <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_step(ggplot2::aes(.draw,mu))

  p <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_point(ggplot2::aes(mu,sigma))

  l <- list(histogram=h,trace=t,points=p)

  basenames=c("test-print_figures")
  extensions <- c(".pdf")
  test_files(basenames, extensions, function(){ l |> print_figures("test-print_figures",output="bundled") })
})

test_that("print_figures works: files",{
  h <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_histogram(ggplot2::aes(mu),bins=30)
  t <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_step(ggplot2::aes(.draw,mu))

  l <- list(histogram=h,trace=t)

  basenames=c("test-print_figures", "test-print_figures-histogram", "test-print_figures-trace")
  extensions <- c(".pdf")
  test_files(basenames, extensions, function(){ l |> print_figures("test-print_figures",output="  bundled  ,  files  ") })
})

test_that("print_figures works: device",{
  h <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_histogram(ggplot2::aes(mu),bins=30)
  t <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_step(ggplot2::aes(.draw,mu))

  l <- list(histogram=h,trace=t)

  expect_no_error(l |> print_figures("test-print_figures",output="device"))
})

test_that("print_figures works: bundled,files",{
  h <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_histogram(ggplot2::aes(mu),bins=30)
  t <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_step(ggplot2::aes(.draw,mu))

  l <- list(histogram=h,trace=t)

  basenames=c("test-print_figures","test-print_figures-histogram","test-print_figures-trace")
  extensions <- c(".pdf")
  test_files(basenames, extensions, function(){ l |> print_figures("test-print_figures",output="  bundled  ,  files  ") })
})

test_that("print_figures works: bundled,files (scaled)",{
  h <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_histogram(ggplot2::aes(mu),bins=30)
  t <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_step(ggplot2::aes(.draw,mu))

  l <- list(histogram_short=scaled(h,height=4),trace=t)

  basenames=c("test-print_figures","test-print_figures-histogram_short","test-print_figures-trace")
  extensions <- c(".pdf")
  test_files(basenames, extensions, function(){ l |> print_figures("test-print_figures",output="  bundled  ,  files  ") })
})

test_that("print_figures works: bundled,files (ignored)",{
  h <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_histogram(ggplot2::aes(mu),bins=30)
  t <- nimble_data_m1_s0_w0_a0_c1 |> samples() |>
    ggplot2::ggplot() + ggplot2::geom_step(ggplot2::aes(.draw,mu))

  l <- list(histogram_short=scaled(h,height=4),trace=t,one=1,pi=3.14159,string="string",true=TRUE,v=1:10,df=data.frame())

  basenames=c("test-print_figures","test-print_figures-histogram_short","test-print_figures-trace")
  extensions <- c(".pdf")
  test_files(basenames, extensions, function(){ l |> print_figures("test-print_figures",format=" pdf  ",output="  bundled  ,  files  ") })
})

test_that("graphics device cleanup",{
  default_graphics_device <- test_path("Rplots.pdf")
  expect_true(file.exists(default_graphics_device))
  os = Sys.info()["sysname"]
  write_permission <- file.access(default_graphics_device, 2)
  # XXX - windows users do not have permission to delete?
  if (os != "Windows" && write_permission == 0) {
    expect_true(file.remove(default_graphics_device))
    expect_false(file.exists(default_graphics_device))
  }
})
