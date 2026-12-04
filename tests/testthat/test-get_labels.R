test_that("retained factor labels are included once with their original keys", {
  labels <- c(Independent = 1, `Slightly dependent` = 2, Dependent = 3, `Severely dependent` = 4)
  x <- as_label(add_labels(1:4, labels = labels), keep.labels = TRUE)
  expected <- stats::setNames(names(labels), as.character(labels))

  expect_identical(get_labels(x, values = "n", non.labelled = TRUE), expected)
  expect_identical(get_labels(x, attr.only = TRUE, values = "n", non.labelled = TRUE), expected)
  expect_identical(get_labels(x, non.labelled = TRUE), unname(expected))
  expect_identical(get_labels(data.frame(x), values = "n", non.labelled = TRUE)$x, expected)
})

test_that("genuinely unlabelled factor levels are retained", {
  x <- ordered(c("1", "3", "2", NA), levels = c("3", "1", "2"))
  x <- add_labels(x, labels = c(One = 1, Two = 2))
  x <- as_label(x, keep.labels = TRUE)

  expect_identical(
    get_labels(x, values = "n", non.labelled = TRUE),
    c(`1` = "One", `2` = "Two", `3` = "3")
  )

  x <- factor(c("a", "Other"))
  attr(x, "labels") <- c(Other = "a")
  actual <- get_labels(x, values = "n", non.labelled = TRUE)
  expect_identical(actual[c("a", "Other")], c(a = "Other", Other = "Other"))
})
