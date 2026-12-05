test_that("to_factor sets the reference level of existing factors", {
  party <- factor(c("partyA", "partyB", "partyC", NA))
  expected <- stats::relevel(party, ref = "partyB")

  expect_identical(to_factor(party, ref.lvl = "partyB"), expected)
  expect_identical(to_factor(party, ref.lvl = 2), expected)
  expect_identical(to_factor(party), party)
})


test_that("as_factor accepts value labels and preserves the original values", {
  party <- set_labels(c(10, 20, 30, NA), labels = c(partyA = 10, partyB = 20, partyC = 30))
  party <- set_label(party, label = "Party")
  original <- as_factor(party)
  by_label <- as_factor(original, ref.lvl = "partyB")

  expect_identical(levels(by_label), c("20", "10", "30"))
  expect_identical(as_factor(party, ref.lvl = "partyB"), by_label)
  expect_identical(as_factor(original, ref.lvl = 20), by_label)
  expect_identical(as.character(by_label), as.character(original))
  expect_identical(attributes(by_label)$labels, attributes(original)$labels)
  expect_identical(get_label(by_label), get_label(original))
})


test_that("as_factor applies ref.lvl to selected data-frame columns", {
  data <- data.frame(party = factor(c("partyA", "partyB")), number = 1:2)
  out <- as_factor(data, party, ref.lvl = "partyB")

  expect_identical(out$party, stats::relevel(data$party, ref = "partyB"))
  expect_identical(out$number, data$number)
})


test_that("changing the reference keeps missing values distinct from an NA level", {
  party <- factor(c("partyA", NA, "partyB", "partyA"), exclude = NULL)
  is.na(party)[4] <- TRUE
  out <- to_factor(party, ref.lvl = "partyB")

  expect_identical(levels(out), c("partyB", "partyA", NA))
  expect_identical(as.integer(out), c(2L, 3L, 1L, NA_integer_))
  expect_identical(is.na(out), is.na(party))
  expect_identical(as.character(out), as.character(party))
})


test_that("as_factor rejects ambiguous or invalid reference levels", {
  party <- factor(c(10, 20, 30))
  attr(party, "labels") <- c(shared = 10, shared = 20)

  expect_error(as_factor(party, ref.lvl = "shared"), "matches more than one factor level")
  expect_error(as_factor(party, ref.lvl = c(10, 20)), "must be a single level name")
  expect_error(as_factor(party, ref.lvl = "missing"), "must be an existing level")
  expect_error(as_factor(ordered(party), ref.lvl = "10"), "only supported for unordered factors")
})
