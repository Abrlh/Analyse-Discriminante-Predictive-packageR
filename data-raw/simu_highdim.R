# Creation of the simulated data set `simu_highdim` (high dimension):
# 90 observations, 3 classes, 150 variables, only 5 of them informative.
# To run once, from the root of the project:
#   source("data-raw/simu_highdim.R")

set.seed(2026)
n_per_class <- 30
p <- 150
class <- factor(rep(c("A", "B", "C"), each = n_per_class))

# Gaussian noise (standard normal distribution) for all the variables
X <- matrix(rnorm(length(class) * p), ncol = p)
colnames(X) <- sprintf("V%03d", seq_len(p))

# Only the first 5 variables separate the classes:
# mean -1.5 (A), 0 (B) and +1.5 (C)
shift <- c(A = -1.5, B = 0, C = 1.5)
X[, 1:5] <- X[, 1:5] + shift[as.character(class)]

simu_highdim <- data.frame(class = class, X)

# R version of the data set (folder data/)
usethis::use_data(simu_highdim, overwrite = TRUE)
