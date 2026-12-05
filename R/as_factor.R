#' @title Convert variable into factor and keep value labels
#' @name as_factor
#'
#' @description This function converts a variable into a factor, but preserves
#'                variable and value label attributes.
#'
#' @param x A vector or data frame.
#' @param ... Optional, unquoted names of variables that should be selected for
#'          further processing. Required, if \code{x} is a data frame (and no
#'          vector) and only selected variables from \code{x} should be processed.
#'          You may also use functions like \code{:} or tidyselect's select-helpers.
#'          See 'Examples'.
#' @param add.non.labelled Logical, if \code{TRUE}, non-labelled values also
#'          get value labels.
#' @param ref.lvl Reference level for an unordered factor. Use a level name,
#'          a unique value label, a numeric value for factors with numeric
#'          levels, or a level position for other factors. The default
#'          \code{NULL} keeps the current level order.
#'
#' @return A factor, including variable and value labels. If \code{x}
#'           is a data frame, the complete data frame \code{x} will be returned,
#'           where variables specified in \code{...} are coerced
#'           to factors (including variable and value labels);
#'           if \code{...} is not specified, applies to all variables in the
#'           data frame.
#'
#' @note This function is intended for use with vectors that have value and variable
#'        label attributes. Unlike \code{\link{as.factor}}, \code{as_factor} converts
#'        a variable into a factor and preserves the value and variable label attributes.
#'        \cr \cr
#'        Adding label attributes is automatically done by importing data sets
#'        with one of the \code{read_*}-functions, like \code{\link{read_spss}}.
#'        Else, value and variable labels can be manually added to vectors
#'        with \code{\link{set_labels}} and \code{\link{set_label}}.
#'
#' @details \code{as_factor} converts numeric values into a factor with numeric
#'            levels. \code{\link{as_label}}, however, converts a vector into
#'            a factor and uses value labels as factor levels.
#'
#' @examples
#' party <- factor(c("partyA", "partyB", "partyA"))
#' to_factor(party, ref.lvl = "partyB")
#'
#' if (require("sjmisc") && require("magrittr")) {
#'   data(efc)
#'   # normal factor conversion, loses value attributes
#'   x <- as.factor(efc$e42dep)
#'   frq(x)
#'
#'   # factor conversion, which keeps value attributes
#'   x <- as_factor(efc$e42dep)
#'   frq(x)
#'
#'   # create partially labelled vector
#'   x <- set_labels(
#'     efc$e42dep,
#'     labels = c(
#'       `1` = "independent",
#'       `4` = "severe dependency",
#'       `9` = "missing value"
#'    ))
#'
#'   # only copy existing value labels
#'   as_factor(x) %>% head()
#'   get_labels(as_factor(x), values = "p")
#'
#'   # also add labels to non-labelled values
#'   as_factor(x, add.non.labelled = TRUE) %>% head()
#'   get_labels(as_factor(x, add.non.labelled = TRUE), values = "p")
#'
#'
#'   # easily coerce specific variables in a data frame to factor
#'   # and keep other variables, with their class preserved
#'   as_factor(efc, e42dep, e16sex, c172code) %>% head()
#'
#'   # use select-helpers from dplyr-package
#'   if (require("dplyr")) {
#'     as_factor(efc, contains("cop"), c161sex:c175empl) %>% head()
#'   }
#' }
#' @export
as_factor <- function(x, ...) {
  UseMethod("as_factor")
}


#' @rdname as_factor
#' @export
to_factor <- as_factor


#' @rdname as_factor
#' @export
as_factor.default <- function(x, add.non.labelled = FALSE, ..., ref.lvl = NULL) {
  to_fac_helper(x, add.non.labelled, ref.lvl)
}


#' @rdname as_factor
#' @export
as_factor.data.frame <- function(x, ..., add.non.labelled = FALSE, ref.lvl = NULL) {
  dots <- sapply(eval(substitute(alist(...))), deparse)
  .dat <- .get_dot_data(x, dots)

  for (i in colnames(.dat)) {
    x[[i]] <- to_fac_helper(.dat[[i]], add.non.labelled, ref.lvl)
  }

  x
}


to_fac_helper <- function(x, add.non.labelled, ref.lvl) {
  # is already factor?
  if (is.factor(x)) return(.set_factor_reference(x, ref.lvl))

  # retrieve value labels
  lab <- get_labels(
    x,
    attr.only = TRUE,
    values = "n",
    non.labelled = add.non.labelled
  )

  # retrieve variable labels
  varlab <- attr(x, "label", exact = TRUE)
  na_values <- attr(x, "na_values", exact = TRUE)
  if (is.null(na_values)) {
    na_values <- attr(x, "na.values", exact = TRUE)
  }

  # switch value and names attribute, since get_labels
  # returns the values as names, and the value labels
  # as "vector content"
  if (!is.null(lab)) {
    if (is.character(x) || (is.factor(x) && !is.num.fac(x)))
      lab.switch <- names(lab)
    else
      lab.switch <- as.numeric(names(lab))

    names(lab.switch) <- as.character(lab)
  } else {
    lab.switch <- NULL
  }

  # convert variable to factor
  x <- factor(x, exclude = c(NA_character_, "NaN"))

  # set back value labels
  x <- suppressMessages(
    set_labels(
      x,
      labels = lab.switch,
      force.labels = TRUE,
      force.values = FALSE
    )
  )

  # set back variable labels
  attr(x, "label") <- varlab
  attr(x, "na_values") <- na_values
  attr(x, "na.values") <- na_values

  .set_factor_reference(x, ref.lvl)
}


.set_factor_reference <- function(x, ref.lvl) {
  if (is.null(ref.lvl)) {
    return(x)
  }
  if (length(ref.lvl) != 1L || is.na(ref.lvl) || !(is.character(ref.lvl) || is.numeric(ref.lvl))) {
    stop("`ref.lvl` must be a single level name, value label, or number.", call. = FALSE)
  }
  if (is.ordered(x)) {
    stop("`ref.lvl` is only supported for unordered factors.", call. = FALSE)
  }

  levels_x <- levels(x)
  numeric_levels <- is.num.fac(x)
  if (is.numeric(ref.lvl) && numeric_levels) {
    ref.lvl <- as.character(ref.lvl)
  }

  if (is.character(ref.lvl)) {
    ref.lvl <- .resolve_factor_reference(x, ref.lvl, numeric_levels)
  }
  if (!ref.lvl %in% seq_along(levels_x)) {
    stop("`ref.lvl` must be an existing level position.", call. = FALSE)
  }

  level_order <- c(ref.lvl, seq_along(levels_x)[-ref.lvl])
  # Reorder the codes directly to preserve both NA levels and missing entries.
  out <- match(as.integer(x), level_order)
  metadata <- attributes(x)
  metadata$levels <- levels_x[level_order]
  # Drop contrasts tied to the previous level order.
  metadata$contrasts <- NULL
  attributes(out) <- metadata
  out
}


.resolve_factor_reference <- function(x, ref.lvl, numeric_levels) {
  levels_x <- levels(x)
  position <- match(ref.lvl, levels_x)
  if (!is.na(position)) {
    return(position)
  }

  labels <- get_labels(x, attr.only = TRUE, values = "n")
  keys <- names(labels)[labels %in% ref.lvl]
  if (numeric_levels) {
    levels_x <- as.character(as.numeric(levels_x))
    keys <- c(ref.lvl, keys)
  }
  matches <- which(levels_x %in% keys)
  if (length(matches) > 1L) {
    stop("`ref.lvl` matches more than one factor level.", call. = FALSE)
  }
  if (!length(matches)) {
    stop("`ref.lvl` must be an existing level.", call. = FALSE)
  }
  matches
}
