extract_x_labels <- function(p) {
  if (inherits(p, "patchwork")) {
    c(vapply(p$patches$plots, function(pl) pl$labels$x, character(1)), p$labels$x)
  } else {
    p$labels$x
  }
}

extract_y_labels <- function(p) {
  if (inherits(p, "patchwork")) {
    c(vapply(p$patches$plots, function(pl) pl$labels$y, character(1)), p$labels$y)
  } else {
    p$labels$y
  }
}

extract_titles <- function(p) {
  if (inherits(p, "patchwork")) {
    c(vapply(p$patches$plots, function(pl) pl$labels$title, character(1)), p$labels$title)
  } else {
    p$labels$title
  }
}

test_that("taguchiDesign$effectPlot sets distinct default xlab per factor", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  tdo <- taguchiDesign("L9_3", randomize = FALSE)
  tdo$names(c("Factor 1", "Factor 2", "Factor 3", "Factor 4"))
  set.seed(1)
  tdo$.response(rnorm(9))
  tdo$effectPlot()

  p <- ggplot2::last_plot()
  expect_equal(extract_x_labels(p), c("A", "B", "C", "D"))
})

test_that("taguchiDesign$effectPlot supports factor subset and single factor", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  tdo <- taguchiDesign("L9_3", randomize = FALSE)
  set.seed(2)
  tdo$.response(rnorm(9))

  tdo$effectPlot(factors = c("B", "D"))
  expect_equal(extract_x_labels(ggplot2::last_plot()), c("B", "D"))

  tdo$effectPlot(factors = "C")
  expect_equal(extract_x_labels(ggplot2::last_plot()), "C")
})

test_that("taguchiDesign$effectPlot respects explicit scalar and vector xlab", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  tdo <- taguchiDesign("L9_3", randomize = FALSE)
  set.seed(3)
  tdo$.response(rnorm(9))

  tdo$effectPlot(xlab = "Factor Level")
  expect_equal(extract_x_labels(ggplot2::last_plot()), rep("Factor Level", 4))

  tdo$effectPlot(xlab = c("F1", "F2", "F3", "F4"))
  expect_equal(extract_x_labels(ggplot2::last_plot()), c("F1", "F2", "F3", "F4"))
})

test_that("taguchiDesign$effectPlot updates labels across multiple responses", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  tdo <- taguchiDesign("L9_3", randomize = FALSE)
  set.seed(4)
  tdo$.response(data.frame(y1 = rnorm(9), y2 = rnorm(9, mean = 10)))
  tdo$effectPlot()

  p <- ggplot2::last_plot()
  expect_equal(extract_x_labels(p), c("A", "B", "C", "D", "A", "B", "C", "D"))
  expect_equal(extract_y_labels(p), c(rep("mean of y1", 4), rep("mean of y2", 4)))
  expect_equal(extract_titles(p), c(rep("Effect Plot for y1", 4), rep("Effect Plot for y2", 4)))
})

test_that("snPlot preserves distinct factor xlab labels", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  tdo <- taguchiDesign("L9_3", randomize = FALSE, replicates = 2)
  set.seed(5)
  tdo$.response(rnorm(18, mean = 10))
  snPlot(tdo, type = "nominal")

  expect_equal(extract_x_labels(ggplot2::last_plot()), c("A", "B", "C", "D"))
})
