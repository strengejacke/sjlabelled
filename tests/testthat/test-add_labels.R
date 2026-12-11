test_that("add_labels selects columns with where predicates", {
  skip_if_not_installed("tidyselect")
  data <- data.frame(a = 0:1, b = c("a", "b"), c = 2:3, stringsAsFactors = FALSE)
  labels <- c(None = 0)

  result <- add_labels(data, where(~is.numeric(.x)), labels = labels)
  expect_identical(attr(result$a, "labels"), labels)
  expect_identical(result$b, data$b)
  expect_identical(attr(result$c, "labels"), labels)

  minimum <- 1
  result <- replace_labels(
    data,
    tidyselect::where(~is.numeric(.x) && min(.x) > minimum),
    labels = labels
  )
  expect_identical(result$a, data$a)
  expect_identical(result$b, data$b)
  expect_identical(attr(result$c, "labels"), labels)
})

test_that("where selects data columns without adding grouping variables", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("tidyselect")
  data <- data.frame(group = c("a", "b"), value = 0:1, stringsAsFactors = FALSE)
  data <- dplyr::group_by(data, group)
  labels <- c(None = 0)

  result <- add_labels(data, dplyr::where(is.numeric), labels = labels)
  expect_identical(dplyr::group_vars(result), "group")
  expect_identical(result$group, data$group)
  expect_identical(attr(result$value, "labels"), labels)
})

test_that("where composes with other selectors and with legacy aliases", {
  skip_if_not_installed("tidyselect")
  data <- data.frame(
    count = 0:1,
    location = c("a", "b"),
    note = c("x", "y"),
    stringsAsFactors = FALSE
  )
  labels <- c(None = 0)
  labeled <- function(x) {
    names(x)[vapply(x, function(v) {
      identical(attr(v, "labels"), labels)
    }, logical(1L))]
  }

  result <- add_labels(data, c(where(is.numeric), starts_with("not")), labels = labels)
  expect_identical(labeled(result), c("count", "note"))
  result <- add_labels(data, !where(is.numeric), labels = labels)
  expect_identical(labeled(result), c("location", "note"))
  result <- add_labels(data, starts("not"), "2", where(is.numeric), labels = labels)
  expect_identical(labeled(result), names(data))
  result <- add_labels(data, c(ends("ion"), where(is.numeric)), labels = labels)
  expect_identical(labeled(result), c("count", "location"))
  result <- add_labels(data, starts("not"), -where(is.numeric), labels = labels)
  expect_identical(labeled(result), "note")
})

test_that("add_labels can label a previously unlabelled missing tag", {
  skip_if_not_installed("haven")

  x <- haven::labelled(c(0, 1, NA, haven::tagged_na("r")), c(No = 0, Yes = 1))
  result <- add_labels(x, labels = c(Unsure = haven::tagged_na("r")))
  expect_identical(get_na(result, as.tag = TRUE), c(Unsure = "NA(r)"))
  expect_identical(haven::na_tag(result), haven::na_tag(x))
  expect_identical(as_character(result, drop.na = FALSE), c("No", "Yes", NA, "Unsure"))

  result <- add_labels(result, labels = c(Declined = haven::tagged_na("d")))
  expect_identical(
    get_na(result, as.tag = TRUE),
    c(Declined = "NA(d)", Unsure = "NA(r)")
  )

  expect_message(
    result <- replace_labels(result, labels = c(Refused = haven::tagged_na("r"))),
    "Unsure"
  )
  expect_identical(
    sort(get_na(result, as.tag = TRUE)),
    c(Declined = "NA(d)", Refused = "NA(r)")
  )
})
