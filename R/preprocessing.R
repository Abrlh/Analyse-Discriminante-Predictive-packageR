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

      # 1. On garde uniquement les lignes complètes (sans NA)
      rows <- which(stats::complete.cases(X))
      n_removed <- nrow(X) - length(rows)
      if (n_removed > 0) {
        warning(n_removed, " row(s) with missing values removed before fitting.",
                call. = FALSE)
      }
      X <- X[rows, , drop = FALSE]

      # 2. On mémorise le genre de chaque variable (numeric / categorical)
      private$.kinds <- vapply(X, column_kind, character(1))

      # 3. On mémorise les modalités vues à l'apprentissage (pour signaler
      #    les modalités inconnues en prédiction)
      cat_vars <- names(private$.kinds)[private$.kinds == "categorical"]
      private$.levels <- lapply(X[cat_vars], function(col) {
        levels(droplevels(as.factor(col)))
      })

      # 4. Encodage par CategoricalEncoder (appris ici, réutilisé en prédiction)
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

      # 1. L'objet doit avoir été entraîné
      check_fitted(private$.is_fitted)

      # 2. Mêmes variables et même genre qu'au fit
      check_compatible(X, private$.kinds)

      # 3. On garde les variables du fit, dans l'ordre du fit
      X <- X[names(private$.kinds)]

      # 4. Lignes complètes uniquement (les autres auront une prédiction NA)
      rows <- which(stats::complete.cases(X))
      n_na <- nrow(X) - length(rows)
      if (n_na > 0) {
        warning(n_na, " row(s) with missing values cannot be predicted ",
                "(NA will be returned).", call. = FALSE)
      }
      X <- X[rows, , drop = FALSE]

      # 5. Modalités jamais vues à l'apprentissage : signalées à l'utilisateur
      #    (l'encodeur les code comme "other" s'il existe, sinon la référence)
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

      # 6. Même encodage qu'au fit
      list(Z = private$.encoder$transform(X), rows = rows)
    }
  ),

  private = list(
    .encoder = NULL,        # objet CategoricalEncoder (encodage appris)
    .kinds = NULL,          # genre de chaque variable du fit
    .levels = NULL,         # modalités vues à l'apprentissage
    .feature_names = NULL,  # noms des colonnes de la matrice codée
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
