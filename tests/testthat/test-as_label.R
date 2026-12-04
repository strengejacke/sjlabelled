test_that("unused numeric labels do not shift labels on factors", {
  x <- set_labels(rep(1:2, each = 3), labels = c(Zero = 0, One = 1, Two = 2))
  x <- as_factor(x)

  expected <- rep(c("One", "Two"), each = 3)
  expect_identical(as_character(x), expected)
  expect_identical(as.character(as_label(x)), expected)
})

test_that("labelled factors preserve their level order and unmatched levels", {
  x <- ordered(c("2", "1", "4", NA), levels = c("2", "1", "3", "4"))
  x <- set_labels(x, labels = c(Unused = 0, One = 1, Two = 2))

  converted <- as_label(x)
  expect_s3_class(converted, "ordered")
  expect_identical(levels(converted), c("Two", "One", "3", "4"))
  expect_identical(as.character(converted), c("Two", "One", "4", NA))
  expect_identical(levels(as_label(x, drop.levels = TRUE)), c("Two", "One", "4"))
})

test_that("character factor keys stay distinct from numeric lookalikes", {
  x <- factor(c("002", "2", "none"), levels = c("2", "none", "002"))
  attr(x, "labels") <- c(Padded = "002", Plain = "2")

  expect_identical(as_character(x), c("Padded", "Plain", "none"))
})

test_that("numeric factor labels match formatted values and keep fallback labels", {
  x <- factor(c("002", "1", "004"), levels = c("002", "1", "004"))
  attr(x, "labels") <- c(One = "1", Two = "002")

  expect_identical(as_character(x), c("Two", "One", "004"))
  expect_identical(
    as.character(as_label(x, add.non.labelled = TRUE, prefix = TRUE)),
    c("[2] Two", "[1] One", "[004] 004")
  )
})
