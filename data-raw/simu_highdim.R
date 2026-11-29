# Création du jeu de données simulé `simu_highdim` (grande dimension) :
# 90 individus, 3 classes, 150 variables dont seulement 5 sont informatives.
# À lancer une fois, depuis la racine du projet :
#   source("data-raw/simu_highdim.R")

set.seed(2026)
n_per_class <- 30
p <- 150
class <- factor(rep(c("A", "B", "C"), each = n_per_class))

# Bruit gaussien (loi normale centrée réduite) pour toutes les variables
X <- matrix(rnorm(length(class) * p), ncol = p)
colnames(X) <- sprintf("V%03d", seq_len(p))

# Seules les 5 premières variables séparent les classes :
# moyenne -1.5 (A), 0 (B) et +1.5 (C)
shift <- c(A = -1.5, B = 0, C = 1.5)
X[, 1:5] <- X[, 1:5] + shift[as.character(class)]

simu_highdim <- data.frame(class = class, X)

# Version R du jeu (dossier data/)
usethis::use_data(simu_highdim, overwrite = TRUE)
