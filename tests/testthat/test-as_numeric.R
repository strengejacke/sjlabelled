context("sjlabelled, as_numeric")

library(sjlabelled)

test_that("as_numeric", {
  expect_equal(as_numeric(factor(c(0,1,2)), keep.labels = FALSE), c(0,1,2))
  expect_equal(as_numeric(factor(c(2,3,4)), keep.labels = FALSE), c(2,3,4))
  expect_equal(as_numeric(factor(c("a", "b", "c")), keep.labels = FALSE), c(1,2,3))
  expect_equal(as_numeric(factor(c("d", "e", "f")), keep.labels = FALSE), c(1,2,3))
})

test_that("as_numeric", {
  expect_equal(as_numeric(factor(c(0,1,2)), start.at = 4, keep.labels = FALSE), c(4,5,6))
  expect_equal(as_numeric(factor(c(2,3,4)), start.at = 4, keep.labels = FALSE), c(4,5,6))
  expect_equal(as_numeric(factor(c("a", "b", "c")), start.at = 4, keep.labels = FALSE), c(4,5,6))
  expect_equal(as_numeric(factor(c("d", "e", "f")), start.at = 4, keep.labels = FALSE), c(4,5,6))
})

test_that("as_numeric uses stored values for reordered factor levels", {
  values <- set_labels(
    c(40, -1, 30, 2, 40, NA),
    labels = c(first = 40, second = -1, third = 30, fourth = 2)
  )
  labelled <- as_label(values, keep.labels = TRUE)
  reordered <- factor(labelled, levels = c("first", "second", "third", "fourth"))
  attr(reordered, "labels") <- attr(labelled, "labels")

  expect_identical(as_numeric(reordered, use.labels = TRUE), values)
  expect_identical(
    as_numeric(reordered, use.labels = TRUE, keep.labels = FALSE),
    as.numeric(values)
  )
})

test_that("as_numeric, labels follow numeric order of factor levels", {
  x <- factor(c("1", "2", "10", "2"))
  out <- as_numeric(x)
  expect_equal(as.vector(out), c(1, 2, 10, 2))
  expect_equal(attr(out, "labels"), c(`1` = 1, `2` = 2, `10` = 10))
})
