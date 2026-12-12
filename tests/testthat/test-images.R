context("images")

test_that("capturePlot works with device functions with various signatures", {

  # If these run without throwing, that's success

  capturePlot(plot(cars), device = grDevices::png)

  capturePlot(plot(cars), device = function(filename, width, height) {
    grDevices::png(filename = filename, width = width, height = height)
  })

  capturePlot(plot(cars), device = function(filename, ...) {
    grDevices::png(filename = filename, ...)
  })

  # Ensure blank plot works
  plotTag({}, alt = "", device = png)

  # So testthat knows we didn't skip testing
  expect_true(TRUE)
})

test_that("plotTag handles omitted, NULL, and empty alt text", {
  tag <- plotTag(plot(cars), device = grDevices::png)
  expect_identical(tag$attribs$alt, "Plot object")

  tag <- plotTag(plot(cars), alt = NULL, device = grDevices::png)
  expect_identical(tag$attribs$alt, "Plot object")

  tag <- plotTag(plot(cars), alt = "", device = grDevices::png)
  expect_identical(tag$attribs$alt, "")

  tag <- plotTag(plot(cars), alt = NULL, device = grDevices::png,
    attribs = list(alt = "Stopping distance by speed"))
  expect_identical(tag$attribs$alt, "Stopping distance by speed")
})

test_that("plotTag can use alt text from a visible ggplot result", {
  skip_if_not_installed("ggplot2", "3.3.4")

  p <- ggplot2::ggplot(cars, ggplot2::aes(speed, dist)) +
    ggplot2::geom_point() +
    ggplot2::labs(alt = "Stopping distance increases with speed.")
  evaluations <- 0L
  make_plot <- function() {
    evaluations <<- evaluations + 1L
    p
  }

  tag <- plotTag(make_plot(), device = grDevices::png)
  expect_identical(tag$attribs$alt, "Stopping distance increases with speed.")
  expect_identical(evaluations, 1L)

  tag <- plotTag(p, alt = "Caller description", device = grDevices::png)
  expect_identical(tag$attribs$alt, "Caller description")
})
