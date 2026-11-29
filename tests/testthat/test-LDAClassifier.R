test_that("constructor sets defaults and rejects invalid values", {
  m <- LDAClassifier$new()
  expect_equal(m$method, "classic")
  expect_equal(m$selection, "none")
  expect_false(m$is_fitted)
  expect_error(LDAClassifier$new(method = "toto"))
  expect_error(LDAClassifier$new(selection = "toto"))
})

test_that("methods behave correctly before fit", {
  m <- LDAClassifier$new()
  expect_output(print(m), "not fitted yet")
  expect_error(m$predict(iris), "not fitted")
  expect_error(m$summary(), "not fitted")

  # The fields return NULL before the fit, without failing
  expect_null(m$confusion)
  expect_null(m$accuracy)
  expect_null(m$coefficients)
})

test_that("the real LDA gives correct results on iris", {
  m <- LDAClassifier$new()
  m$fit(iris[, 1:4], iris$Species)
  expect_true(m$is_fitted)

  # An LDA on iris correctly classifies 98 % of the observations
  expect_equal(m$score(iris[, 1:4], iris$Species), 0.98)

  # Probabilities: one row per observation, each row sums to 1
  P <- m$predict_proba(iris[1:10, 1:4])
  expect_equal(dim(P), c(10, 3))
  expect_equal(unname(rowSums(P)), rep(1, 10))
})

test_that("selection thresholds are passed to the selection", {
  strict <- LDAClassifier$new(selection = "forward", slentry = 1e-7)
  strict$fit(iris[, 1:4], iris$Species)
  expect_lt(length(strict$selected_vars), 4)
})

test_that("fit, predict and predict_proba orchestrate the pipeline", {
  m <- LDAClassifier$new()
  expect_invisible(m$fit(iris[, 1:4], iris$Species))
  expect_true(m$is_fitted)
  expect_equal(m$classes, levels(iris$Species))
  expect_equal(m$selected_vars, names(iris)[1:4])

  pred <- m$predict(iris)
  expect_s3_class(pred, "factor")
  expect_length(pred, 150)
  expect_equal(levels(pred), levels(iris$Species))

  P <- m$predict_proba(iris)
  expect_equal(dim(P), c(150, 3))
  expect_equal(colnames(P), levels(iris$Species))
  expect_equal(unname(rowSums(P)), rep(1, 150))

  # The predicted class is the one with the highest probability
  expect_equal(as.character(pred), colnames(P)[max.col(P)])

  expect_output(print(m), "fitted on 150")
})

test_that("predictions keep the size of X when rows contain NA", {
  m <- LDAClassifier$new()$fit(iris[, 1:4], iris$Species)
  new <- iris[1:5, 1:4]
  new$Sepal.Length[2] <- NA

  expect_warning(pred <- m$predict(new), "missing")
  expect_length(pred, 5)
  expect_true(is.na(pred[2]))
  expect_false(anyNA(pred[-2]))

  expect_warning(P <- m$predict_proba(new), "missing")
  expect_true(all(is.na(P[2, ])))
})

test_that("categorical predictors go through the whole pipeline", {
  df <- iris[, 1:4]
  df$size <- ifelse(iris$Petal.Length > 4, "big", "small")
  m <- LDAClassifier$new()$fit(df, iris$Species)
  expect_true("size_small" %in% m$selected_vars)
  expect_length(m$predict(df), 150)
})

test_that("fit computes the confusion matrix and accuracy, score and summary work", {
  m <- LDAClassifier$new()$fit(iris[, 1:4], iris$Species)

  # 3 x 3 matrix containing the 150 observations
  expect_equal(dim(m$confusion), c(3, 3))
  expect_equal(sum(m$confusion), 150)

  # The accuracy is the share of the diagonal (correct predictions)
  expect_equal(m$accuracy, sum(diag(m$confusion)) / 150)

  # score() on the same data gives back the training accuracy
  expect_equal(m$score(iris, iris$Species), m$accuracy)

  # summary() prints the summary
  expect_output(m$summary(), "Confusion matrix")

  # Read-only
  expect_error(m$accuracy <- 1, "read-only")
})

test_that("evaluate returns the confusion matrix and accuracy on new data", {
  set.seed(1)
  test_idx <- sample(150, 45)
  m <- LDAClassifier$new()$fit(iris[-test_idx, 1:4], iris$Species[-test_idx])
  ev <- m$evaluate(iris[test_idx, ], iris$Species[test_idx])

  expect_equal(dim(ev$confusion), c(3, 3))
  expect_equal(sum(ev$confusion), 45)
  expect_equal(ev$accuracy, sum(diag(ev$confusion)) / 45)
  expect_equal(m$score(iris[test_idx, ], iris$Species[test_idx]), ev$accuracy)
})

test_that("a categorical variable is kept as a whole after selection", {
  df <- iris
  df$taille <- cut(df$Sepal.Width, 3, labels = c("petite", "moyenne", "grande"))
  m <- LDAClassifier$new(selection = "stepwise")
  m$fit(df[, c(1, 3, 4, 6)], df$Species)

  # Only one dummy of "taille" is given: the other one must be added
  priv <- m$.__enclos_env__$private
  dummies <- priv$.preprocessor$dummies$taille
  expect_length(dummies, 2)
  out <- priv$complete_dummies(c("Petal.Length", dummies[1]))
  expect_setequal(out, c("Petal.Length", dummies))
})

test_that("Wilks' lambda and partial F tests match the reference values on iris", {
  m <- LDAClassifier$new()
  m$fit(iris[, 1:4], iris$Species)

  w <- m$wilks
  expect_equal(w$lambda, 0.02344, tolerance = 1e-3)
  expect_equal(w$F, 199.15, tolerance = 1e-3)
  expect_equal(c(w$df1, w$df2), c(8, 288))

  vt <- m$variable_tests
  expect_equal(vt$F, c(4.72, 21.94, 35.59, 24.90), tolerance = 1e-3)
})

# ---------------------------------------------------------------------------
# train_test_split (defined in R/LDAClassifier.R)
# ---------------------------------------------------------------------------

test_that("train_test_split returns samples of the right size", {
  sp <- train_test_split(iris[, 1:4], iris$Species, test_size = 0.3, seed = 123)
  expect_equal(nrow(sp$X_test), 45)
  expect_equal(nrow(sp$X_train), 105)
  expect_length(sp$y_test, 45)
  expect_length(sp$y_train, 105)
})

test_that("the split is stratified by default", {
  sp <- train_test_split(iris[, 1:4], iris$Species, test_size = 0.3, seed = 123)
  expect_equal(as.vector(table(sp$y_test)), c(15, 15, 15))
})

test_that("training and test samples are disjoint and cover all rows", {
  sp <- train_test_split(iris[, 1:4], iris$Species, seed = 1)
  train_rows <- setdiff(seq_len(150), sp$test_index)
  expect_length(intersect(train_rows, sp$test_index), 0)
  expect_equal(sort(c(train_rows, sp$test_index)), 1:150)
  expect_equal(sp$X_test, iris[sp$test_index, 1:4])
})

test_that("the same seed gives the same split", {
  sp1 <- train_test_split(iris[, 1:4], iris$Species, seed = 42)
  sp2 <- train_test_split(iris[, 1:4], iris$Species, seed = 42)
  sp3 <- train_test_split(iris[, 1:4], iris$Species, seed = 43)
  expect_equal(sp1$test_index, sp2$test_index)
  expect_false(identical(sp1$test_index, sp3$test_index))
})

test_that("a non-stratified split also works", {
  sp <- train_test_split(iris[, 1:4], iris$Species, test_size = 0.3,
                         seed = 123, stratify = FALSE)
  expect_equal(nrow(sp$X_test), 45)
})

test_that("invalid inputs are rejected", {
  expect_error(train_test_split(iris[, 1:4], iris$Species, test_size = 0), "strictly between")
  expect_error(train_test_split(iris[, 1:4], iris$Species, test_size = 1.5), "strictly between")
  expect_error(train_test_split(iris[, 1:4], as.character(iris$Species)), "must be a factor")
  # 1 observation per class: 10 % of 1 rounds to 0, the test sample would be empty
  expect_error(train_test_split(iris[c(1, 51), 1:4], droplevels(iris$Species[c(1, 51)]),
                                test_size = 0.1), "empty")
})

# ---------------------------------------------------------------------------
# Correct computations: comparison with the reference MASS::lda()
# ---------------------------------------------------------------------------

test_that("predictions and probabilities are identical to MASS::lda (iris)", {
  skip_if_not_installed("MASS")
  X <- iris[, 1:4]
  y <- iris$Species

  m <- LDAClassifier$new()$fit(X, y)
  ref <- predict(MASS::lda(X, y), X)   # priors = class proportions

  expect_equal(m$predict(X), ref$class)
  expect_equal(unname(m$predict_proba(X)), unname(ref$posterior),
               tolerance = 1e-8)
})

test_that("results match MASS::lda with categorical predictors (penguins)", {
  skip_if_not_installed("MASS")
  df <- stats::na.omit(palmer_penguins)

  m <- LDAClassifier$new()$fit(df[, -1], df$species)
  ref <- predict(MASS::lda(species ~ ., data = df), df)

  expect_equal(m$predict(df), ref$class)
  expect_equal(unname(m$predict_proba(df)), unname(ref$posterior),
               tolerance = 1e-8)
})


# ---------------------------------------------------------------------------
# High dimension (simu_highdim: 150 variables, 5 of them informative)
# ---------------------------------------------------------------------------

test_that("high-dimensional LDA and forward selection work on simu_highdim", {
  sp <- train_test_split(simu_highdim[, -1], simu_highdim$class, seed = 1)

  # The classic LDA refuses (n - K < p), the high-dimensional one works
  expect_error(LDAClassifier$new()$fit(sp$X_train, sp$y_train),
               "Not enough observations")
  hd <- LDAClassifier$new(method = "highdim")$fit(sp$X_train, sp$y_train)
  expect_true(hd$shrinkage > 0 && hd$shrinkage <= 1)
  expect_null(hd$wilks)   # Wilks' tests not defined when n - K < p

  # The forward selection finds the informative variables
  fw <- LDAClassifier$new(method = "highdim", selection = "forward",
                          slentry = 0.01)$fit(sp$X_train, sp$y_train)
  expect_true(all(c("V001", "V002", "V003", "V004") %in% fw$selected_vars))
  expect_lt(length(fw$selected_vars), 10)

  # ... and improves the classification on the test sample
  expect_gte(fw$score(sp$X_test, sp$y_test), hd$score(sp$X_test, sp$y_test))
})

test_that("ANOVA filter and ANOVA pre-filter work on simu_highdim", {
  X <- simu_highdim[, -1]
  y <- simu_highdim$class
  informative <- c("V001", "V002", "V003", "V004", "V005")

  # ANOVA filter alone: at most 10 variables, including the 5 informative ones
  an <- LDAClassifier$new(method = "highdim", selection = "anova",
                          slentry = 0.01, max_var = 10)$fit(X, y)
  expect_lte(length(an$selected_vars), 10)
  expect_true(all(informative %in% an$selected_vars))
  expect_true(all(an$selection_history$action == "keep"))

  # ANOVA pre-filter then stepwise: the classic LDA becomes possible again
  pf <- LDAClassifier$new(selection = "stepwise", slentry = 0.01, slstay = 0.01,
                          max_var = 20, anova_prefilter = TRUE)$fit(X, y)
  expect_true(all(c("V001", "V002", "V003", "V004") %in% pf$selected_vars))
  expect_true(all(c("keep", "add") %in% pf$selection_history$action))
})

test_that("shrinkage must be NULL or a number in [0, 1]", {
  expect_error(LDAClassifier$new(method = "highdim", shrinkage = 5), "shrinkage")
  expect_error(LDAClassifier$new(method = "highdim", shrinkage = "a"), "shrinkage")
  expect_silent(LDAClassifier$new(method = "highdim", shrinkage = 0.3))
})

test_that("anova_prefilter is ignored with a warning without stepwise selection", {
  expect_warning(LDAClassifier$new(anova_prefilter = TRUE), "ignored")
})

test_that("evaluate counts the classes unknown to the model as errors", {
  sub <- iris$Species != "virginica"
  m <- LDAClassifier$new()$fit(iris[sub, 1:4], droplevels(iris$Species[sub]))
  expect_warning(res <- m$evaluate(iris[, 1:4], iris$Species), "unknown")
  expect_equal(nrow(res$confusion), 3)
  expect_lte(res$accuracy, 100 / 150)
})

test_that("a failed refit leaves no result of the previous model", {
  m <- LDAClassifier$new()$fit(iris[, 1:4], iris$Species)
  expect_error(m$fit(iris[, 1:4], factor(rep("a", 150))))
  expect_false(m$is_fitted)
  expect_null(m$accuracy)
  expect_null(m$coefficients)
})
