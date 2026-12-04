test_that("var_labels can label a column named x", {
  skip_if_not_installed("rlang")
  data <- data.frame(x = 1:2, y = 3:4, z = 5:6)
  result <- var_labels(data, x = "first variable", z = "third variable")

  expect_identical(attr(result$x, "label"), "first variable")
  expect_identical(result$y, data$y)
  expect_identical(attr(result$z, "label"), "third variable")
})

test_that("var_labels preserves explicit data and quasiquotation", {
  skip_if_not_installed("rlang")
  data <- data.frame(x = 1:2, y = 3:4)
  column <- "y"
  label <- "second variable"
  result <- var_labels(x = data, !!column := !!label)

  expect_identical(result$x, data$x)
  expect_identical(attr(result$y, "label"), label)
  result <- var_labels(x = data, !!!list(x = "first variable", y = label))
  expect_identical(attr(result$x, "label"), "first variable")
  expect_identical(attr(result$y, "label"), label)
  expect_identical(var_labels(data), data)
  expect_identical(var_labels(x = data), data)

  forward <- function(...) var_labels(...)
  result <- local({
    label <- "forwarded label"
    forward(data, x = !!label)
  })
  expect_identical(attr(result$x, "label"), "forwarded label")
})

test_that("var_labels evaluates positional data only once", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("rlang")
  data <- data.frame(x = 1:2, y = 3:4)
  counter <- new.env(parent = emptyenv())
  counter$calls <- 0L
  next_value <- function() {
    counter$calls <- counter$calls + 1L
    2L
  }

  result <- var_labels(dplyr::mutate(data, y = !!next_value()), y = "Y label")
  expect_identical(counter$calls, 1L)
  expect_identical(attr(result$y, "label"), "Y label")

  counter$calls <- 0L
  forward <- function(...) var_labels(...)
  result <- forward(dplyr::mutate(data, y = !!next_value()), x = "X label")
  expect_identical(counter$calls, 1L)
  expect_identical(attr(result$x, "label"), "X label")
  expect_identical(result$y, c(2L, 2L))
})
