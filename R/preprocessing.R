#' Data preprocessing for LDA
#'
#' Internal R6 class that prepares a raw predictor data frame for the LDA
#' classes: removal of incomplete rows, memory of the kind of each variable,
#' compatibility checks for new data and encoding of the categorical
#' variables. The encoding itself is delegated to [CategoricalEncoder]
#' (indicators with the most frequent level as reference, rare levels grouped
#' into `"other"`), so that it is learned on the training data and applied
#' identically to new data.
#'
#' @noRd
Preprocessor <- R6::R6Class("Preprocessor",

  public = list(

    #' @description Create a new preprocessor.
    #' @param min_freq Minimum frequency of a level, passed to
    #'   [CategoricalEncoder]. Default 0.01.
    initialize = function(min_freq = 0.01) {
      private$.encoder <- CategoricalEncoder$new(min_freq = min_freq)
    },

    #' @description Learn the encoding from training data and apply it.
    #' @param X Predictor data frame (already checked by `check_X()`).
    #' @return A list with `Z` (numeric matrix) and `rows` (indices of the
    #'   rows of `X` that were kept).
    fit_transform = function(X) {

      # 1. Only the complete rows (without NA) are kept
      rows <- which(stats::complete.cases(X))
      n_removed <- nrow(X) - length(rows)
      if (n_removed > 0) {
        warning(n_removed, " row(s) with missing values removed before fitting.",
                call. = FALSE)
      }
      X <- X[rows, , drop = FALSE]

      # 2. The kind of each variable is stored (numeric / categorical)
      private$.kinds <- vapply(X, column_kind, character(1))

      # 3. The levels seen in the fit are stored (to report unknown
      #    levels at prediction time)
      cat_vars <- names(private$.kinds)[private$.kinds == "categorical"]
      private$.levels <- lapply(X[cat_vars], function(col) {
        levels(droplevels(as.factor(col)))
      })

      # 4. Encoding by CategoricalEncoder (learnt here, reused for prediction)
      Z <- private$.encoder$fit_transform(X)
      private$.feature_names <- colnames(Z)
      private$.is_fitted <- TRUE

      list(Z = Z, rows = rows)
    },

    #' @description Apply the encoding learned by `fit_transform()` to new data.
    #' @param X New predictor data frame (already checked by `check_X()`).
    #' @return A list with `Z` (numeric matrix of the complete rows) and `rows`
    #'   (indices of the rows of `X` that could be encoded).
    transform = function(X) {

      # 1. The object must be fitted
      check_fitted(private$.is_fitted)

      # 2. Same variables and same kinds as in the fit
      check_compatible(X, private$.kinds)

      # 3. The variables of the fit are kept, in the order of the fit
      X <- X[names(private$.kinds)]

      # 4. Complete rows only (the others will get an NA prediction)
      rows <- which(stats::complete.cases(X))
      n_na <- nrow(X) - length(rows)
      if (n_na > 0) {
        warning(n_na, " row(s) with missing values cannot be predicted ",
                "(NA will be returned).", call. = FALSE)
      }
      X <- X[rows, , drop = FALSE]

      # 5. Levels never seen in the fit are reported to the user
      #    (the encoder codes them as "other" if it exists, else as the reference)
      enc_levels <- private$.encoder$levels
      for (v in names(private$.levels)) {
        unknown <- setdiff(unique(as.character(X[[v]])), private$.levels[[v]])
        if (length(unknown) > 0) {
          treated_as <- if ("other" %in% enc_levels[[v]]) "other" else
            private$.encoder$reference[[v]]
          warning("Unknown level(s) in `", v, "`: ",
                  paste(unknown, collapse = ", "),
                  ". They are treated as the level '", treated_as, "'.",
                  call. = FALSE)
        }
      }

      # 6. Same encoding as in the fit
      list(Z = private$.encoder$transform(X), rows = rows)
    }
  ),

  private = list(
    .encoder = NULL,        # CategoricalEncoder object (learnt encoding)
    .kinds = NULL,          # kind of each variable of the fit
    .levels = NULL,         # levels seen in the fit
    .feature_names = NULL,  # column names of the encoded matrix
    .is_fitted = FALSE
  ),

  active = list(

    #' @field kinds Kind (numeric / categorical) of each training variable.
    kinds = function(value) {
      if (!missing(value)) stop("`kinds` is read-only.", call. = FALSE)
      private$.kinds
    },

    #' @field levels Levels of each categorical variable seen during fitting.
    levels = function(value) {
      if (!missing(value)) stop("`levels` is read-only.", call. = FALSE)
      private$.levels
    },

    #' @field reference Reference level of each categorical variable (the
    #'   most frequent one).
    reference = function(value) {
      if (!missing(value)) stop("`reference` is read-only.", call. = FALSE)
      private$.encoder$reference
    },

    #' @field feature_names Column names of the encoded matrix.
    feature_names = function(value) {
      if (!missing(value)) stop("`feature_names` is read-only.", call. = FALSE)
      private$.feature_names
    },

    #' @field dummies Named list giving, for each categorical variable, the
    #'   names of its indicator columns in the encoded matrix.
    dummies = function(value) {
      if (!missing(value)) stop("`dummies` is read-only.", call. = FALSE)
      private$.encoder$dummies
    }
  )
)
