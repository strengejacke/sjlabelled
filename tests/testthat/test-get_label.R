test_that("get_label accepts injected column selectors", {
  skip_if_not_installed("rlang")

  x <- data.frame(age = set_label(1:3, "Age"), score = set_label(4:6, "Score"))
  column <- rlang::sym("age")
  label_name <- "score"
  quoted_column <- rlang::quo(score)
  columns <- c("score", "age")
  label_for <- function(data, column) get_label(data, {{ column }})

  from_symbol <- get_label(x, !!column)
  from_string <- get_label(x, !!label_name)
  from_quosure <- get_label(x, !!quoted_column)
  from_names <- get_label(x, !!!columns)
  from_wrapper <- label_for(x, age)

  expect_identical(from_symbol, c(age = "Age"))
  expect_identical(from_string, c(score = "Score"))
  expect_identical(from_quosure, c(score = "Score"))
  expect_identical(from_names, c(score = "Score", age = "Age"))
  expect_identical(from_wrapper, c(age = "Age"))
})

test_that("get_label preserves existing column selection and defaults", {
  x <- data.frame(age = set_label(1:3, "Age"), score = 4:6)

  expect_identical(get_label(x), c(age = "Age", score = ""))
  expect_identical(get_label(x, "age"), c(age = "Age"))
  expect_identical(get_label(x, starts_with("ag")), c(age = "Age"))
  expect_identical(get_label(x, score:age, def.value = "Missing"), c(score = "Missing", age = "Age"))
  invisible(capture.output(empty <- get_label(x, )))
  expect_length(empty, 0L)
})
