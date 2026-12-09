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

test_that("as_label can return ordered factors with their original value labels", {
  values <- set_labels(c(4, 1, 4, NA), labels = c(Low = 1, High = 4))

  converted <- as_label(values, keep.labels = TRUE, ordered = TRUE)
  expect_s3_class(converted, "ordered")
  expect_identical(levels(converted), c("Low", "High"))
  expect_identical(as_numeric(converted, use.labels = TRUE), values)

  data <- data.frame(response = values, other = 1:4)
  converted_data <- as_label(data, response, keep.labels = TRUE, ordered = TRUE)
  expect_identical(converted_data$response, converted)
  expect_identical(converted_data$other, data$other)
})

test_that("prefixed labels can be converted back to their original numeric codes", {
  values <- set_labels(c(4, -1, 0, 4, NA), labels = c(High = 4, Low = -1, Neutral = 0))
  converted <- as_label(values, prefix = TRUE, keep.labels = TRUE)

  expect_identical(levels(converted), c("[-1] Low", "[0] Neutral", "[4] High"))
  expect_identical(as_numeric(converted, use.labels = TRUE), values)
  expect_identical(get_labels(as_numeric(converted)), get_labels(values))
  expect_null(attr(remove_all_labels(converted), "sjlabelled.prefixed.values"))
  expect_null(attr(remove_all_labels(converted), "sjlabelled.prefixed.labels"))
})

test_that("prefixed labels that share a numeric code keep their own label", {
  values <- set_labels(c(1, 2, 1), labels = c(First = 1, Alias = 1, Second = 2))
  converted <- as_label(values, prefix = TRUE, keep.labels = TRUE)

  expect_identical(levels(converted), c("[1] First", "[1] Alias", "[2] Second"))
  expect_identical(get_labels(as_numeric(converted)), c("First", "Alias", "Second"))
  expect_identical(
    get_labels(as_numeric(converted)),
    get_labels(as_numeric(as_label(values, keep.labels = TRUE)))
  )
  expect_identical(as_numeric(converted, use.labels = TRUE), values)
})

test_that("as_numeric treats user-written prefixes as ordinary factor labels", {
  x <- factor(c("[99] High", "[12] Low"))
  expect_identical(as_numeric(x, keep.labels = FALSE), c(2, 1))
  expect_identical(get_labels(as_numeric(x)), levels(x))
})
