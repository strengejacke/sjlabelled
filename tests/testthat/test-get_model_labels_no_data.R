make_fit_without_data <- function() {
  skip_if_not_installed("insight")
  fit <- local({
    d <- data.frame(y = c(1, 3, 2, 5, 4, 6), x = c(1, 2, 3, 4, 5, 6))
    lm(y ~ x, data = d)
  })
  fit$model <- NULL
  environment(fit$terms) <- new.env(parent = baseenv())
  fit$call$data <- quote(not_there)
  fit
}

test_that("term_labels() and get_term_labels() do not warn when model data are unavailable", {
  fit <- make_fit_without_data()
  expect_no_warning(term_labels(fit))
  expect_no_warning(get_term_labels(fit))
})

test_that("response_labels() and get_dv_labels() fall back to the response name when model data are unavailable", {
  fit <- make_fit_without_data()
  expect_no_warning(response_labels(fit))
  expect_no_warning(get_dv_labels(fit))
  expect_identical(response_labels(fit), "y")
  expect_identical(get_dv_labels(fit), "y")
})
