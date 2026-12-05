test_that("set_labels uses tidyselect helpers to select value-label columns", {
  skip_if_not_installed("tidyselect")
  dat <- data.frame(
    age = 0:1, score = 1:2, group = c("a", "b"), stringsAsFactors = FALSE
  )
  labels <- c(Zero = 0)
  columns <- c("score", "absent")

  by_name <- set_labels(dat, any_of(columns), labels = labels)
  expect_identical(by_name$age, dat$age)
  expect_identical(attr(by_name$score, "labels"), labels)
  expect_identical(by_name$group, dat$group)

  by_type <- set_labels(dat, where(is.numeric), labels = labels)
  expect_identical(attr(by_type$age, "labels"), labels)
  expect_identical(attr(by_type$score, "labels"), labels)
  expect_identical(by_type$group, dat$group)

  threshold <- 1
  has_high_values <- function(column) {
    is.numeric(column) && max(column) > threshold
  }
  by_local_predicate <- set_labels(dat, where(has_high_values), labels = labels)
  expect_identical(by_local_predicate$age, dat$age)
  expect_identical(attr(by_local_predicate$score, "labels"), labels)
  expect_identical(by_local_predicate$group, dat$group)

  by_pattern <- set_labels(dat, matches("^sc"), labels = labels)
  expect_identical(attr(by_pattern$score, "labels"), labels)
  expect_identical(by_pattern$age, dat$age)
  expect_silent(no_match <- set_labels(dat, any_of("absent"), labels = labels))
  expect_identical(no_match, dat)
})

test_that("set_labels preserves selection order with mixed selectors", {
  skip_if_not_installed("tidyselect")
  dat <- data.frame(
    age = 0:1, score = 1:2, group = c("a", "b"), stringsAsFactors = FALSE
  )
  labels <- list(c(Score = 1), c(Age = 0), c(Group = "a"))

  result <- set_labels(
    dat,
    c(tidyselect::any_of("score"), "1", starts("gr")),
    labels = labels
  )
  expect_identical(names(result), names(dat))
  expect_identical(attr(result$score, "labels"), labels[[1]])
  expect_identical(attr(result$age, "labels"), labels[[2]])
  expect_identical(attr(result$group, "labels"), labels[[3]])

  reordered <- c("score", "age")
  by_reordered_names <- set_labels(dat, any_of(reordered), labels = labels[1:2])
  expect_identical(attr(by_reordered_names$score, "labels"), labels[[1]])
  expect_identical(attr(by_reordered_names$age, "labels"), labels[[2]])
  expect_identical(by_reordered_names$group, dat$group)

  by_negation <- set_labels(
    dat,
    c(where(is.numeric) & !any_of("age"), starts("gr")),
    labels = labels[c(1, 3)]
  )
  expect_identical(by_negation$age, dat$age)
  expect_identical(attr(by_negation$score, "labels"), labels[[1]])
  expect_identical(attr(by_negation$group, "labels"), labels[[3]])
})

test_that("set_labels preserves ordinary column and vector labelling", {
  dat <- data.frame(age = 0:1, score = 1:2, stringsAsFactors = FALSE)
  labels <- list(c(Score = 1), c(Age = 0))

  result <- set_labels(dat, 2, "age", labels = labels)
  expect_identical(attr(result$score, "labels"), labels[[1]])
  expect_identical(attr(result$age, "labels"), labels[[2]])
  expect_identical(
    set_labels(dat, starts_with("sc"), labels = labels[[1]])$age,
    dat$age
  )
  result <- set_labels(dat$age, labels = labels[[2]])
  expect_identical(attr(result, "labels"), labels[[2]])
})
