#' @rdname set_label
#' @export
var_labels <- function(..., x) {
  arguments <- as.list(substitute(list(...)))[-1L]
  if (!length(arguments)) {
    return(x)
  }
  if (missing(x) && length(arguments) == 1L && is.null(names(arguments))) {
    return(..1)
  }
  if (!requireNamespace("rlang", quietly = TRUE)) {
    stop("Package 'rlang' required for this function to work. Please install it.")
  }

  argument_names <- names(arguments)
  first_unnamed <- if (is.null(argument_names)) 1L else match("", argument_names)
  positional_data <- !is.na(first_unnamed) &&
    (missing(x) || !.var_labels_injection(arguments[[first_unnamed]]))
  x_label <- if (positional_data && !missing(x)) list(x = rlang::ensym(x))

  # This formal receives the original data promise before labels are captured.
  label_data <- function(x, ...) {
    .set_var_labels(x, c(rlang::ensyms(...), x_label))
  }
  if (positional_data) {
    label_data(...)
  } else {
    label_data(x, ...)
  }
}

.var_labels_injection <- function(label_call) {
  label_function <- if (is.call(label_call)) label_call[[1L]] else NULL
  legacy_splice <- identical(label_function, quote(UQS)) || identical(label_function, quote(rlang::UQS))
  if (identical(label_function, quote(`:=`)) || legacy_splice) {
    return(TRUE)
  }

  # Three nested ! calls represent a tidy splice.
  for (level in seq_len(3L)) {
    unary_not <- is.call(label_call) && length(label_call) == 2L &&
      identical(label_call[[1L]], quote(`!`))
    if (!unary_not) {
      return(FALSE)
    }
    label_call <- label_call[[2L]]
  }
  TRUE
}

.set_var_labels <- function(x, label_symbols) {
  .dots <- unlist(lapply(label_symbols, rlang::as_string))
  # select variables
  vars <- names(.dots)
  # get new labels
  labels <- unname(.dots)

  # non-matching column names
  non.vars <- which(!(vars %in% colnames(x)))

  # check if all variables exist in data frame
  if (!isempty(non.vars)) {
    # tell user
    warning(sprintf(
      "Following elements are no valid column names in `x`: %s",
      paste(vars[non.vars], collapse = ",")
    ),
    call. = FALSE)
    # remove invalid names
    vars <- vars[-non.vars]
    labels <- labels[-non.vars]
  }

  # set label for all variables
  for (i in seq_len(length(vars))) {
    attr(x[[vars[i]]], "label") <- labels[i]
  }

  # return data
  x
}
