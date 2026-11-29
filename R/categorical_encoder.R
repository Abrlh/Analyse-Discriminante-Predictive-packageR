#' @title Dummy coding of categorical variables
#'
#' @description
#' Turns categorical columns into 0/1 indicators, giving a numeric
#' matrix usable by the selection classes and the LDA.
#'
#' @details
#' K levels give K - 1 indicators; the reference is the most frequent
#' level. Numeric columns are kept as they are, constant columns are
#' ignored. At least two levels rarer than `min_freq` are grouped into
#' `"other"`. In `transform()`, an unseen level becomes `"other"` if it
#' exists, otherwise the reference.
#'
#' @examples
#' X <- data.frame(
#'   size = c(1.2, 3.4, 2.2, 0.8),
#'   color = c("red", "blue", "red", "green")
#' )
#' enc <- CategoricalEncoder$new(min_freq = 0)
#' Z <- enc$fit_transform(X)
#' enc$output_names
#' enc$summary()
#'
#' @importFrom stats var
#' @export
CategoricalEncoder <- R6Class(
  "CategoricalEncoder",
  private = list(
    .min_freq = NULL,
    .columns = NULL,
    .numeric = NULL,
    .levels = NULL,
    .reference = NULL,
    .output_names = NULL,
    .dummies = NULL,
    .is_fitted = FALSE
  ),
  public = list(
    #' @description
    #' Create a new encoder.
    #' @param min_freq Minimum frequency of a level, in \[0, 1\]. Default 0.01.
    #' @return A new `CategoricalEncoder` object.
    initialize = function(min_freq = 0.01) {
      private$.min_freq <- verif_threshold(value = min_freq, name = "min_freq")
    },

    #' @description
    #' Learn the levels, the references and the output columns.
    #' @param X Data frame or matrix with column names, no missing values.
    #' @return The object itself, invisibly.
    fit = function(X) {
      private$.columns <- NULL
      private$.numeric <- NULL
      private$.levels <- NULL
      private$.reference <- NULL
      private$.output_names <- NULL
      private$.dummies <- NULL
      private$.is_fitted <- FALSE

      if (is.null(colnames(X))) {
        stop("X must have column names")
      }

      X <- as.data.frame(X)

      if (anyNA(X)) {
        stop("X must not contain missing values")
      }

      private$.columns <- colnames(X)
      is_num <- vapply(X, is.numeric, logical(1))
      private$.numeric <- names(X)[is_num]
      is_cat <- names(X)[!is_num]

      private$.reference <- character(0)
      private$.levels <- list()

      constant <- character(0)
      for (col in private$.numeric) {
        if (var(X[[col]]) == 0) {
          constant <- c(constant, col)
          warning("column ", col, " is constant and is ignored")
        }
      }
      private$.numeric <- setdiff(private$.numeric, constant)

      for (col in is_cat) {
        values <- as.character(X[[col]])
        freq <- prop.table(table(values))
        rares <- names(freq)[freq < private$.min_freq]

        if (length(rares) >= 2) {
          values[values %in% rares] <- "other"
          freq <- prop.table(table(values))
        }

        if (length(freq) < 2) {
          warning("column ", col, " is constant and is ignored")
          next
        }

        private$.levels[[col]] <- names(freq)
        private$.reference[col] <- names(freq)[which.max(freq)]
      }

      # Same order as the loop in transform()
      out_names <- character(0)
      owners <- character(0)   # variable of each output column (NA if numeric)

      for (col in private$.columns) {
        if (col %in% private$.numeric) {
          out_names <- c(out_names, col)
          owners <- c(owners, NA_character_)
        } else if (col %in% names(private$.levels)) {
          for (m in setdiff(private$.levels[[col]], private$.reference[col])) {
            out_names <- c(out_names, paste0(col, "_", m))
            owners <- c(owners, col)
          }
        }
      }

      private$.output_names <- make.names(out_names, unique = TRUE)

      # Final names of the indicators of each categorical variable
      is_dummy <- !is.na(owners)
      private$.dummies <- split(private$.output_names[is_dummy],
                                factor(owners[is_dummy], levels = names(private$.levels)))

      private$.is_fitted <- TRUE
      invisible(self)
    },

    #' @description
    #' Encode a data set with what was learned in `fit()`.
    #' @param X Data frame or matrix with the columns used in `fit()`.
    #' @return Numeric matrix with `output_names` as column names.
    transform = function(X) {
      if (!private$.is_fitted) {
        stop("the object is not fitted")
      } else if (is.null(colnames(X))) {
        stop("X must have column names")
      } else {
        X <- as.data.frame(X)
        needed <- c(private$.numeric, names(private$.levels))
        absent <- setdiff(needed, colnames(X))

        if (length(absent) > 0) {
          stop("missing columns in X: ", paste(absent, collapse = ", "))
        }
        if (anyNA(X[, needed, drop = FALSE])) {
          stop("X must not contain missing values")
        }

        out_mat <- matrix(0, nrow = nrow(X), ncol = length(private$.output_names))
        j <- 0

        for (col in private$.columns) {
          if (col %in% private$.numeric) {
            if (!is.numeric(X[[col]])) {
              stop("column ", col, " must be numeric")
            }
            j <- j + 1
            out_mat[, j] <- X[[col]]
          } else if (col %in% names(private$.levels)) {
            lev <- private$.levels[[col]]
            values <- as.character(X[[col]])
            # Also catches the levels grouped in fit()
            unknown <- !(values %in% lev)
            values[unknown] <- if ("other" %in% lev) "other" else private$.reference[col]

            for (m in setdiff(lev, private$.reference[col])) {
              j <- j + 1
              out_mat[, j] <- as.numeric(values == m)
            }
          }
        }

        colnames(out_mat) <- private$.output_names
        return(out_mat)
      }
    },

    #' @description
    #' Shortcut for `fit(X)` followed by `transform(X)`.
    #' @param X See `fit()`.
    #' @return See `transform()`.
    fit_transform = function(X) {
      self$fit(X)
      self$transform(X)
    },

    #' @description
    #' Print the parameter and, once fitted, the number of columns.
    #' @param ... Not used.
    #' @return The object itself, invisibly.
    print = function(...) {
      cat(class(self)[1], "\n")
      cat("min_freq =", private$.min_freq, "\n")
      if (!private$.is_fitted) {
        cat("not fitted yet\n")
        return(invisible(self))
      }

      cat("input columns       =", length(private$.columns), "\n")
      cat("numeric kept        =", length(private$.numeric), "\n")
      cat("categorical encoded =", length(private$.levels), "\n")
      cat("output columns      =", length(private$.output_names), "\n")

      invisible(self)
    },

    #' @description
    #' Print one row per encoded variable: levels, reference, `"other"`.
    #' @return The printed data frame, invisibly.
    summary = function() {
      if (!private$.is_fitted) {
        stop("the object is not fitted")
      }
      vars <- names(private$.levels)
      tab <- data.frame(
        variable = vars,
        n_levels = unname(lengths(private$.levels)),
        reference = unname(private$.reference[vars]),
        other = unname(vapply(private$.levels, function(l) "other" %in% l, logical(1)))
      )
      cat(class(self)[1], "\n")
      print(tab)
      invisible(tab)
    }
  ),
  active = list(
    #' @field min_freq Minimum frequency of a level (read-only).
    min_freq = function(value) {
      if (missing(value)) {
        return(private$.min_freq)
      } else {
        stop("min_freq is read-only")
      }
    },

    #' @field levels Levels kept for each categorical variable (read-only).
    levels = function(value) {
      if (missing(value)) {
        return(private$.levels)
      } else {
        stop("levels is read-only")
      }
    },

    #' @field reference Reference level of each categorical variable (read-only).
    reference = function(value) {
      if (missing(value)) {
        return(private$.reference)
      } else {
        stop("reference is read-only")
      }
    },

    #' @field output_names Output column names, `variable_level` for
    #'   indicators (read-only).
    output_names = function(value) {
      if (missing(value)) {
        return(private$.output_names)
      } else {
        stop("output_names is read-only")
      }
    },

    #' @field dummies Named list giving, for each encoded categorical
    #'   variable, the names of its indicator columns (read-only).
    dummies = function(value) {
      if (missing(value)) {
        return(private$.dummies)
      } else {
        stop("dummies is read-only")
      }
    },

    #' @field is_fitted TRUE once `fit()` has been called (read-only).
    is_fitted = function(value) {
      if (missing(value)) {
        return(private$.is_fitted)
      } else {
        stop("is_fitted is read-only")
      }
    }
  )
)
