# =============================================================================
# Performance benchmark of the ldapred package
# =============================================================================
# Measures the computing time of ldapred according to the number of
# observations (n) and of variables (p), and compares it with the reference
# MASS::lda().
#
# Parts 1 and 2 compare three measures:
#   - MASS_fit        : MASS::lda() (reference)
#   - ldapred_LDA_fit : the LDA alone (LDA_classic), same work as MASS
#   - ldapred_complet : the whole LDAClassifier$fit() pipeline (checks,
#                       encoding, LDA, confusion matrix, Wilks, partial F)
# Part 3 measures the complete chain with categorical variables and the
# stepwise selection.
#
# To run from the root of the project (takes a few minutes):
#   source("dev/benchmark.R")
# The results (CSV files and PNG plots) are written in dev/benchmark_results/.
# =============================================================================

devtools::load_all()
if (!requireNamespace("MASS", quietly = TRUE)) {
  stop("The MASS package is needed for the comparison.")
}

# --- Parameters --------------------------------------------------------------
reps     <- 3                         # repetitions (the median is kept)
n_values <- c(1e3, 1e4, 1e5, 3e5)     # sample sizes (part 1)
p_values <- c(10, 50, 100, 200)       # numbers of variables (part 2)

out_dir <- "dev/benchmark_results"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
set.seed(1)

# --- Tools -------------------------------------------------------------------

# Simulated data: n observations, p numeric variables, K classes with
# shifted means
simule <- function(n, p, K = 3) {
  y <- factor(sample(paste0("C", seq_len(K)), n, replace = TRUE))
  Z <- matrix(stats::rnorm(n * p), n, p) + as.integer(y)
  colnames(Z) <- paste0("V", seq_len(p))
  list(X = as.data.frame(Z), Z = Z, y = y)
}

# Median time (in seconds) of `reps` runs of a function
chrono <- function(f) {
  stats::median(replicate(reps, system.time(f())[["elapsed"]]))
}

# Log-log plot of the computing time
trace_temps <- function(res, x, fichier, titre, xlab) {
  cols <- c(MASS_fit = "grey40", ldapred_LDA_fit = "#0f766e",
            ldapred_complet = "#4f46e5")
  grDevices::png(file.path(out_dir, fichier), width = 900, height = 600, res = 120)
  y_max <- max(unlist(res[names(cols)]), 0.01)
  graphics::plot(res[[x]], pmax(res$MASS_fit, 0.001), log = "xy", type = "b",
                 pch = 19, col = cols[1], ylim = c(0.001, y_max),
                 xlab = xlab, ylab = "Temps (secondes, échelle log)", main = titre)
  graphics::lines(res[[x]], pmax(res$ldapred_LDA_fit, 0.001), type = "b",
                  pch = 19, col = cols[2])
  graphics::lines(res[[x]], pmax(res$ldapred_complet, 0.001), type = "b",
                  pch = 19, col = cols[3])
  graphics::legend("topleft", bty = "n", col = cols, pch = 19, lty = 1,
                   legend = c("MASS::lda()", "ldapred : LDA seule",
                              "ldapred : fit() complet"))
  grDevices::dev.off()
}

# --- Part 1: time according to n (p = 20) ------------------------------------
cat("\n== Part 1: time according to the number of observations n (p = 20) ==\n")
res_n <- NULL
for (n in n_values) {
  d <- simule(n, p = 20)
  m <- LDA_classic$new()$fit(d$Z, d$y)     # models already fitted,
  r <- MASS::lda(d$Z, d$y)                 # to measure the prediction
  res_n <- rbind(res_n, data.frame(
    n               = n,
    MASS_fit        = chrono(function() MASS::lda(d$Z, d$y)),
    ldapred_LDA_fit = chrono(function() LDA_classic$new()$fit(d$Z, d$y)),
    ldapred_complet = chrono(function() LDAClassifier$new()$fit(d$X, d$y)),
    MASS_predict    = chrono(function() stats::predict(r, d$Z)),
    ldapred_predict = chrono(function() m$predict(d$Z))
  ))
  print(res_n)
}
utils::write.csv(res_n, file.path(out_dir, "temps_selon_n.csv"), row.names = FALSE)
trace_temps(res_n, "n", "temps_selon_n.png",
            "Temps d'apprentissage selon n (p = 20)", "Nombre d'individus n")

# --- Part 2: time according to p (n = 10,000) --------------------------------
cat("\n== Part 2: time according to the number of variables p (n = 10,000) ==\n")
res_p <- NULL
for (p in p_values) {
  d <- simule(1e4, p)
  res_p <- rbind(res_p, data.frame(
    p               = p,
    MASS_fit        = chrono(function() MASS::lda(d$Z, d$y)),
    ldapred_LDA_fit = chrono(function() LDA_classic$new()$fit(d$Z, d$y)),
    ldapred_complet = chrono(function() LDAClassifier$new()$fit(d$X, d$y))
  ))
  print(res_p)
}
utils::write.csv(res_p, file.path(out_dir, "temps_selon_p.csv"), row.names = FALSE)
trace_temps(res_p, "p", "temps_selon_p.png",
            "Temps d'apprentissage selon p (n = 10 000)", "Nombre de variables p")

# --- Part 3: complete chain (encoding, selection, LDA) -----------------------
# Mixed simulated data: 20 numeric and 2 categorical variables, 3 classes.
# Compared with the native encoding of R (model.matrix) followed by
# MASS::lda(), which does no selection.
cat("\n== Part 3: complete chain, with categorical variables and selection ==\n")
set.seed(2026)

simu_mixed <- function(n, p) {
  y <- factor(sample(c("A", "B", "C"), n, replace = TRUE))
  X <- as.data.frame(matrix(stats::rnorm(n * p), n, p))
  X[, 1:3] <- X[, 1:3] + as.integer(y)                            # 3 useful variables
  X$cat1 <- factor(sample(letters[1:4], n, replace = TRUE))       # noise
  X$cat2 <- factor(ifelse(stats::runif(n) < 0.7, as.character(y), "A"))  # useful
  list(X = X, y = y)
}

pen <- palmer_penguins[stats::complete.cases(palmer_penguins), ]
cases <- list(
  "Penguins (n = 333, p = 6)"      = list(X = pen[, -1], y = pen$species),
  "Simulated (n = 10,000, p = 22)"  = simu_mixed(1e4, 20),
  "Simulated (n = 100,000, p = 22)" = simu_mixed(1e5, 20),
  "Simulated (n = 300,000, p = 22)" = simu_mixed(3e5, 20)
)

res_chain <- do.call(rbind, lapply(names(cases), function(nm) {
  d <- cases[[nm]]
  data.frame(
    data         = nm,
    no_selection = chrono(function() LDAClassifier$new()$fit(d$X, d$y)),
    stepwise     = chrono(function() LDAClassifier$new(selection = "stepwise")$fit(d$X, d$y)),
    MASS         = chrono(function() MASS::lda(stats::model.matrix(~ ., d$X)[, -1], d$y))
  )
}))
print(res_chain)
utils::write.csv(res_chain, file.path(out_dir, "temps_chaine_complete.csv"),
                 row.names = FALSE)

cat("\nResults saved in", out_dir, "\n")
