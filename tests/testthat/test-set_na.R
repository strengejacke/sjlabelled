test_that("set_na removes the label of the value when labels are unsorted", {
  skip_if_not_installed("sjmisc")
  x <- c(1, 2, 9)
  attr(x, "labels") <- c(one = 1, nine = 9, two = 2)

  res <- set_na(x, na = 9)

  expect_identical(as.vector(res), c(1, 2, NA))
  expect_identical(attr(res, "labels"), c(one = 1, two = 2))
})

test_that("set_na keeps the labels of tagged NA values", {
  skip_if_not_installed("sjmisc")
  skip_if_not_installed("haven")
  x <- c(1, 2, haven::tagged_na("a"))
  attr(x, "labels") <- c(one = 1, two = 2, refused = haven::tagged_na("a"))

  res <- set_na(x, na = 2)

  expect_identical(names(attr(res, "labels")), c("one", "refused"))
})

test_that("set_na(as.tag = TRUE) tags the label of the given value", {
  skip_if_not_installed("sjmisc")
  skip_if_not_installed("haven")
  x <- c(1, 2, 9)
  attr(x, "labels") <- c(one = 1, nine = 9, two = 2)

  res <- set_na(x, na = 9, as.tag = TRUE)
  labs <- attr(res, "labels")

  expect_identical(names(labs), c("one", "nine", "two"))
  expect_identical(haven::na_tag(labs), c(NA, "9", NA))
})
