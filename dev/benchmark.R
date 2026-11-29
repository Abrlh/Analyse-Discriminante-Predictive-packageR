# =============================================================================
# Benchmark de performance du package ldapred
# =============================================================================
# Mesure le temps de calcul de ldapred selon le nombre d'individus (n) et de
# variables (p), et le compare à la référence MASS::lda().
#
# Trois mesures sont comparées :
#   - MASS_fit        : MASS::lda() (référence)
#   - ldapred_LDA_fit : la LDA seule (LDA_classic), même travail que MASS
#   - ldapred_complet : tout le pipeline LDAClassifier$fit() (vérifications,
#                       codage, LDA, matrice de confusion, Wilks, F partiels)
#
# À lancer depuis la racine du projet (dure quelques minutes) :
#   source("dev/benchmark.R")
# Les résultats (CSV et graphiques PNG) sont écrits dans dev/benchmark_results/.
# =============================================================================

devtools::load_all()
if (!requireNamespace("MASS", quietly = TRUE)) {
  stop("Le package MASS est nécessaire pour la comparaison.")
}

# --- Paramètres --------------------------------------------------------------
reps          <- 3                         # répétitions (on garde la médiane)
n_values      <- c(1e3, 1e4, 1e5, 3e5)     # tailles d'échantillon (partie 1)
p_values      <- c(10, 50, 100, 200)       # nombres de variables (partie 2)
run_covertype <- FALSE                     # TRUE : partie 3 (télécharge ~11 Mo)

out_dir <- "dev/benchmark_results"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
set.seed(1)

# --- Outils ------------------------------------------------------------------

# Données simulées : n individus, p variables numériques, K classes dont les
# moyennes sont décalées
simule <- function(n, p, K = 3) {
  y <- factor(sample(paste0("C", seq_len(K)), n, replace = TRUE))
  Z <- matrix(stats::rnorm(n * p), n, p) + as.integer(y)
  colnames(Z) <- paste0("V", seq_len(p))
  list(X = as.data.frame(Z), Z = Z, y = y)
}

# Temps médian (en secondes) de `reps` exécutions d'une fonction
chrono <- function(f) {
  stats::median(replicate(reps, system.time(f())[["elapsed"]]))
}

# Graphique log-log du temps de calcul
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

# --- Partie 1 : temps selon n (p = 20) ---------------------------------------
cat("\n== Partie 1 : temps selon le nombre d'individus n (p = 20) ==\n")
res_n <- NULL
for (n in n_values) {
  d <- simule(n, p = 20)
  m <- LDA_classic$new()$fit(d$Z, d$y)     # modèles déjà entraînés,
  r <- MASS::lda(d$Z, d$y)                 # pour mesurer la prédiction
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

# --- Partie 2 : temps selon p (n = 10 000) -----------------------------------
cat("\n== Partie 2 : temps selon le nombre de variables p (n = 10 000) ==\n")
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

# --- Partie 3 (optionnelle) : un vrai gros jeu, Covertype --------------------
# 581 012 parcelles de forêt, 7 types de couvert, 10 variables numériques et
# 2 variables catégorielles (zone : 4 modalités, type de sol : 40 modalités).
# Source : Blackard J. (1998), Covertype, UCI Machine Learning Repository,
# https://doi.org/10.24432/C50K5N (réutilisation libre en citant les auteurs).
if (run_covertype) {
  cat("\n== Partie 3 : Covertype (téléchargement puis mesures) ==\n")
  url <- paste0("https://archive.ics.uci.edu/ml/machine-learning-databases/",
                "covtype/covtype.data.gz")
  tmp <- tempfile(fileext = ".gz")
  utils::download.file(url, tmp, mode = "wb")
  cov <- utils::read.csv(gzfile(tmp), header = FALSE)

  # 10 numériques + regroupement des indicatrices en 2 variables catégorielles
  X_cov <- cov[, 1:10]
  names(X_cov) <- c("elevation", "aspect", "slope", "h_dist_hydrology",
                    "v_dist_hydrology", "h_dist_roadways", "hillshade_9am",
                    "hillshade_noon", "hillshade_3pm", "h_dist_fire_points")
  X_cov$wilderness <- factor(paste0("W", max.col(as.matrix(cov[, 11:14]))))
  X_cov$soil <- factor(sprintf("S%02d", max.col(as.matrix(cov[, 15:54]))))
  y_cov <- factor(cov[, 55])

  res_cov <- NULL
  for (n in c(5e4, 1e5, 3e5, nrow(X_cov))) {
    idx <- sort(sample(nrow(X_cov), n))
    X <- X_cov[idx, ]
    y <- droplevels(y_cov[idx])
    df <- data.frame(y = y, X)
    # tryCatch : un type de sol très rare peut rendre W non inversible
    t_ldapred <- tryCatch(chrono(function() LDAClassifier$new()$fit(X, y)),
                          error = function(e) { message(conditionMessage(e)); NA })
    t_mass <- tryCatch(chrono(function() MASS::lda(y ~ ., data = df)),
                       error = function(e) { message(conditionMessage(e)); NA })
    res_cov <- rbind(res_cov, data.frame(n = n, MASS_fit = t_mass,
                                         ldapred_complet = t_ldapred))
    print(res_cov)
  }
  utils::write.csv(res_cov, file.path(out_dir, "temps_covertype.csv"),
                   row.names = FALSE)
}

cat("\nRésultats enregistrés dans", out_dir, "\n")
