test_that("set_label stores custom attributes through the public setter", {
  format_price <- function(x) sprintf("$%.2f", x)
  data <- data.frame(price = c(12, 15), attribute = c(3, 5), .attribute = c(8, 9))
  data <- var_labels(data, price = "Unit price", attribute = "Existing column", .attribute = "Other column")

  modified <- set_label(data, list(price = format_price), attribute = "format")
  formatter <- attr(modified$price, "format", exact = TRUE)

  expect_identical(formatter, format_price)
  expect_identical(formatter(modified$price), c("$12.00", "$15.00"))
  expect_identical(get_label(modified$price), "Unit price")
  expect_identical(get_label(modified$attribute), "Existing column")
  expect_identical(get_label(modified$.attribute), "Other column")
  expect_null(attr(data$price, "format", exact = TRUE))
  expect_identical(set_label(modified, list(price = NULL), attribute = "format"), data)

  vector <- set_label(data$price, format_price, attribute = "format")
  expect_identical(attr(vector, "format", exact = TRUE), format_price)
  expect_identical(set_label(vector, NULL, attribute = "format"), data$price)
  expect_identical(set_label(data$price, "New price"), set_label(data$price, "New price", attribute = "label"))
})

test_that("set_label assigns custom attributes to named or positional variables", {
  data <- list(first = 1:3, second = 4:6)
  modified <- set_label(data, list("%.1f", "%.2f"), attribute = "format")

  expect_identical(attr(modified$first, "format", exact = TRUE), "%.1f")
  expect_identical(attr(modified$second, "format", exact = TRUE), "%.2f")
  expect_error(set_label(data, list(missing = 1), attribute = "format"), "Unknown variable")
  expect_error(set_label(data, list(1), attribute = "format"), "each variable")
})
