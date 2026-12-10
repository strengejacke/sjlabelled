test_that("term_labels labels interaction terms", {
  skip_if_not_installed("insight")

  d <- iris
  d$Petal.Width <- set_label(d$Petal.Width, "Petal width")
  d$Petal.Length <- set_label(d$Petal.Length, "Petal length")
  d$Species <- set_label(d$Species, "Species of flower")
  m <- lm(Petal.Length ~ Petal.Width * Species, data = d)

  out <- get_term_labels(m)
  expect_identical(
    out[["Petal.Width:Speciesversicolor"]],
    "Petal width \u00d7 versicolor"
  )
  expect_identical(
    out[["Petal.Width:Speciesvirginica"]],
    "Petal width \u00d7 virginica"
  )

  out <- get_term_labels(m, prefix = "label")
  expect_identical(
    out[["Petal.Width:Speciesvirginica"]],
    "Petal width \u00d7 Species of flower: virginica"
  )

  out <- get_term_labels(m, mark.cat = TRUE)
  expect_length(attr(out, "category.value"), length(out))

  # models without interactions are unchanged
  m2 <- lm(Petal.Length ~ Petal.Width + Species, data = d)
  expect_false(any(grepl(":", names(get_term_labels(m2)), fixed = TRUE)))
})
