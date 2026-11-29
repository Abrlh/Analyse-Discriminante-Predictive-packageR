#' Check the predictor data frame
#'
#' Internal helper. Stops with an informative message if `X` is not a
#' non-empty data frame with unique column names and supported column types.
#'
#' @param X Object supplied by the user as predictors.
#' @return `invisible(TRUE)` if all checks pass.
#' @noRd
check_X <- function(X) {

  # 1. X must be a data frame
  if (!is.data.frame(X)) {
    stop("`X` must be a data.frame, not an object of class '",
         class(X)[1], "'.", call. = FALSE)
  }

  # 2. X must not be empty
  if (nrow(X) == 0) {
    stop("`X` has no rows.", call. = FALSE)
  }
  if (ncol(X) == 0) {
    stop("`X` has no columns.", call. = FALSE)
  }

  # 3. Column names must exist and be unique
  if (any(names(X) == "") || anyDuplicated(names(X)) > 0) {
    stop("All columns of `X` must have unique, non-empty names.", call. = FALSE)
  }

  # 4. Each column must be numeric, factor, character or logical
  ok_type <- vapply(X, function(col) {
    is.numeric(col) || is.factor(col) || is.character(col) || is.logical(col)
  }, logical(1))

  if (!all(ok_type)) {
    stop("Unsupported column type in `X`: ",
         paste(names(X)[!ok_type], collapse = ", "),
         ". Only numeric, factor, character or logical columns are allowed.",
         call. = FALSE)
  }

  invisible(TRUE)
}

#' Check the target variable
#'
#' Internal helper. Stops with an informative message if `y` is not a factor
#' of the same length as the number of rows of `X`, without missing values,
#' and with at least two observed classes.
#'
#' @param y Object supplied by the user as the target variable.
#' @param X The predictor data frame (already checked by `check_X()`).
#' @return `invisible(TRUE)` if all checks pass.
#' @noRd
check_y <- function(y, X) {

  # 1. y must be a factor
  if (!is.factor(y)) {
    stop("`y` must be a factor, not an object of class '", class(y)[1], "'. ",
         "Use `as.factor(y)` to convert it.", call. = FALSE)
  }

  # 2. y must have as many values as X has rows
  if (length(y) != nrow(X)) {
    stop("`y` has ", length(y), " values but `X` has ", nrow(X), " rows. ",
         "They must have the same length.", call. = FALSE)
  }

  # 3. y must not contain missing values
  if (anyNA(y)) {
    stop("`y` contains ", sum(is.na(y)), " missing value(s). ",
         "Remove these observations before fitting.", call. = FALSE)
  }

  # 4. At least 2 classes actually present (not only declared)
  n_classes <- length(unique(y))
  if (n_classes < 2) {
    stop("`y` must contain at least 2 different classes, found ",
         n_classes, ".", call. = FALSE)
  }

  invisible(TRUE)
}

#' Check the number of observations per class
#'
#' Internal helper. Emits a warning if some classes contain fewer than
#' `min_size` observations, since their mean is then poorly estimated.
#'
#' @param y A factor (already checked by `check_y()`).
#' @param min_size Minimum recommended number of observations per class.
#' @return `invisible(TRUE)`, possibly with a warning.
#' @noRd
check_class_sizes <- function(y, min_size = 2) {

  # Class sizes (present classes only)
  sizes <- table(droplevels(y))
  small <- sizes[sizes < min_size]

  # Warning (non-blocking) for classes that are too small
  if (length(small) > 0) {
    warning("The following class(es) have fewer than ", min_size,
            " observations: ",
            paste0(names(small), " (n = ", small, ")", collapse = ", "),
            ". Their estimates may be unreliable.", call. = FALSE)
  }

  invisible(TRUE)
}

#' Check that there are enough observations for the number of variables
#'
#' Internal helper. The pooled within-class covariance matrix W (p x p) has
#' rank at most n - K, so it cannot be inverted when n - K < p.
#'
#' @param n Number of observations.
#' @param p Number of variables after encoding of categorical predictors.
#' @param K Number of classes.
#' @return `invisible(TRUE)` if the check passes.
#' @noRd
check_dimensions <- function(n, p, K) {

  # W has rank at most n - K: it is not invertible if n - K < p
  if (n - K < p) {
    stop("Not enough observations: n - K = ", n - K, " but p = ", p,
         " variables (after encoding). The within-class covariance matrix ",
         "cannot be inverted. Use variable selection or method = \"highdim\".",
         call. = FALSE)
  }

  invisible(TRUE)
}

#' Check for constant columns
#'
#' Internal helper. Stops with an informative message if some columns of `X`
#' take a single value (ignoring missing values). Such columns carry no
#' information and make the within-class covariance matrix singular.
#'
#' @param X The predictor data frame (already checked by `check_X()`).
#' @return `invisible(TRUE)` if no column is constant.
#' @noRd
check_constant <- function(X) {

  # A column is constant if all its values (except NA) are equal to the
  # first one. Faster than unique(), which sorts all the values.
  is_const <- vapply(X, function(col) {
    v <- col[!is.na(col)]
    length(v) == 0 || all(v == v[1])
  }, logical(1))

  # Stops, naming the columns concerned
  if (any(is_const)) {
    stop("The following column(s) of `X` are constant: ",
         paste(names(X)[is_const], collapse = ", "),
         ". Remove them before fitting.", call. = FALSE)
  }

  invisible(TRUE)
}

#' Determine the kind of a column
#'
#' Internal helper. Numeric columns are "numeric"; factor, character and
#' logical columns are "categorical".
#'
#' @param col A column of a data frame.
#' @return Either `"numeric"` or `"categorical"`.
#' @noRd
column_kind <- function(col) {
  if (is.numeric(col)) "numeric" else "categorical"
}

#' Check that the model has been fitted
#'
#' Internal helper. Stops if a method requiring a fitted model is called
#' before `$fit()`.
#'
#' @param is_fitted Logical flag stored by the model (`TRUE` after `$fit()`).
#' @return `invisible(TRUE)` if the model is fitted.
#' @noRd
check_fitted <- function(is_fitted) {

  # The model must be fitted before predict / summary
  if (!isTRUE(is_fitted)) {
    stop("The model is not fitted yet. Call `$fit(X, y)` first.", call. = FALSE)
  }

  invisible(TRUE)
}

#' Check that new data are compatible with the training data
#'
#' Internal helper. Stops if some training variables are missing from `X`,
#' or if their kind (numeric / categorical) differs from training.
#' Extra columns in `X` are allowed and will be ignored.
#'
#' @param X New predictor data frame (already checked by `check_X()`).
#' @param train_kinds Named character vector giving the kind of each training
#'   variable, e.g. `c(age = "numeric", city = "categorical")`.
#' @return `invisible(TRUE)` if `X` is compatible.
#' @noRd
check_compatible <- function(X, train_kinds) {

  # 1. All the variables of the fit must be present
  missing_vars <- setdiff(names(train_kinds), names(X))
  if (length(missing_vars) > 0) {
    stop("The following variable(s) used for fitting are missing from `X`: ",
         paste(missing_vars, collapse = ", "), ".", call. = FALSE)
  }

  # 2. Each variable must be of the same kind (numeric or categorical) as in the fit
  new_kinds <- vapply(X[names(train_kinds)], column_kind, character(1))
  wrong <- names(train_kinds)[new_kinds != train_kinds]
  if (length(wrong) > 0) {
    stop("The following variable(s) do not have the same type as during fitting: ",
         paste0(wrong, " (expected ", train_kinds[wrong], ")", collapse = ", "),
         ".", call. = FALSE)
  }

  invisible(TRUE)
}