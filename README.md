# ldapred: Predictive Linear Discriminant Analysis

`ldapred` is an R package for **predictive linear discriminant analysis (LDA)**
of a categorical target with two or more classes. It offers:

- an **R6 class**, `LDAClassifier`, with a scikit-learn style interface:
  `$fit()`, `$predict()`, `$predict_proba()`, `$print()`, `$summary()`;
- **numeric and categorical predictors** (dummy coding) and missing values;
- the **classification functions** (coefficients of the model);
- a **global evaluation** of the model (confusion matrix, accuracy, Wilks'
  lambda with Rao's F test) and the **relevance of each variable** (partial
  F tests);
- **variable selection**: forward, backward and stepwise (as in SAS PROC
  STEPDISC), and an ANOVA filter for high-dimensional data;
- a **high-dimensional LDA** with shrinkage, for more variables than
  observations;
- an interactive **Shiny application**.

Results are identical to `MASS::lda()` (see [Validation](#validation)) and
the package is faster on large data sets (see [Performance](#performance)).

---

## Contents

1. [Installation](#installation)
2. [Quick start](#quick-start)
3. [Reading the results](#reading-the-results)
4. [Predicting new observations](#predicting-new-observations)
5. [Variable selection](#variable-selection)
6. [High-dimensional data](#high-dimensional-data)
7. [The Shiny application](#the-shiny-application)
8. [Reference](#reference)
9. [Validation](#validation)
10. [Performance](#performance)
11. [Repository structure](#repository-structure)

---

## Installation

**Requirements**: R (>= 3.5). The package contains only R code, so no
compiler (Rtools) is needed, even on Windows. Choose one of the two
options below; both end with the same check
([Check the installation and launch the application](#check-the-installation-and-launch-the-application)).

### Option 1: from GitHub (recommended)

```r
install.packages("remotes")
remotes::install_github("Abrlh/Analyse-Discriminante-Predictive-packageR",
                        dependencies = TRUE, upgrade = "never")
```

`dependencies = TRUE` also installs the packages used by the Shiny
application (`shiny`, `bslib`, `bsicons`, `DT`, `readxl`). If R offers to
update other packages, you can answer *None*.

### Option 2: from the source archive (plan B)

1. Download `ldapred_1.0.0.tar.gz` from the root of the repository (open the
   file on GitHub, then click *Download raw file*).
2. An archive does not install the dependencies: install them first, then
   install the archive, giving the folder where you saved it:

```r
# 1. Packages needed by ldapred (R6) and by its Shiny application
install.packages(c("R6", "shiny", "bslib", "bsicons", "DT", "readxl"))

# 2. The archive: replace path/to/folder with the folder of the file
install.packages("path/to/folder/ldapred_1.0.0.tar.gz",
                 repos = NULL, type = "source")
```

For example, `"C:/Users/yourname/Downloads/ldapred_1.0.0.tar.gz"` on Windows
or `"~/Downloads/ldapred_1.0.0.tar.gz"` on macOS and Linux. In R, use `/` to
separate the folders, even on Windows. To pick the file in a dialog box
instead of typing its path:

```r
install.packages(file.choose(), repos = NULL, type = "source")
```

### Check the installation and launch the application

The same for both options:

```r
library(ldapred)
packageVersion("ldapred")   # 1.0.0
run_app()                   # opens the Shiny application in the browser
```

A quick tour of the application (its interface is in French):

1. **Données** tab: click *Manchots de Palmer (mixte)*;
2. **Variables** tab: choose `species` as the target and the explanatory
   variables, then click *Entraîner le modèle*;
3. **Résultats** tab: read the results of the model;
4. **Prédiction** tab: click *Prédire cet individu*, or
   *Ou l'exemple : 12 nouveaux manchots* to predict a whole file.

To stop the application, press *Esc* in the R console (or the *Stop* button
of RStudio).

---

## Quick start

The package includes the example data set `palmer_penguins`: 344 penguins of
three species (Adelie, Chinstrap, Gentoo), with four numeric measurements,
two categorical variables (`island`, `sex`) and some missing values.

```r
head(palmer_penguins)
?palmer_penguins
```

Split the data into a training and a test sample (stratified and
reproducible), then fit the model:

```r
split <- train_test_split(palmer_penguins[, -1], palmer_penguins$species,
                          test_size = 0.3, seed = 123)

model <- LDAClassifier$new()
model$fit(split$X_train, split$y_train)
model
```

`$fit()` checks the data, removes the rows with missing values (with a
warning), encodes the categorical variables, fits the LDA and computes the
evaluation indicators. `print(model)` gives a short description:
method, number of observations, variables and classes.

---

## Reading the results

`$summary()` prints the detailed results:

```r
model$summary()
```

Each part can also be accessed as a field of the object:

| Field | Content | How to read it |
|---|---|---|
| `model$coefficients` | Classification functions: one column per class, the first row (`intercept`) is the constant | An observation is assigned to the class with the highest score `intercept + sum(coefficient x value)` |
| `model$confusion`, `model$accuracy` | Classification of the training data | The training accuracy is **optimistic**: use a test sample (below) |
| `model$wilks` | Wilks' lambda and Rao's F test | Lambda close to 0 and small p-value: the classes are well separated |
| `model$variable_tests` | Partial lambda, partial R², F and p-value of each variable, given all the others | A large p-value means the variable brings nothing more than the others |
| `model$selected_vars` | Encoded variables used by the model | Categorical variables appear as dummies, e.g. `island_Dream`, `sex_female` |

**Categorical predictors.** Each categorical variable is replaced by one 0/1
column per level, except the most frequent level (the reference). For
example, `island` becomes `island_Dream` and `island_Torgersen`, with
`Biscoe` (the most frequent island) as the reference. Levels rarer than 1 %
of the observations are grouped into a level `"other"`, and a level never
seen during fitting is treated as `"other"` (or as the reference), with a
warning.

---

## Predicting new observations

```r
# Predicted classes and membership probabilities
model$predict(split$X_test)
model$predict_proba(split$X_test)

# Evaluation on the test sample (observations not used for fitting)
model$evaluate(split$X_test, split$y_test)   # confusion matrix and accuracy
model$score(split$X_test, split$y_test)      # accuracy only
```

`$predict()` returns a factor with one class per row of `X`, and
`$predict_proba()` a matrix with one row per observation and one column per
class. Rows with missing values get `NA`, so the output always has the size
of `X`.

---

## Variable selection

Four strategies are available. The first three are based on Wilks' lambda,
as in SAS PROC STEPDISC; the fourth is a fast filter for high-dimensional
data:

| `selection` | Principle | Parameters used |
|---|---|---|
| `"forward"` | Starts with no variable and adds the most significant one while its p-value ≤ `slentry` | `slentry` |
| `"backward"` | Starts with all variables and removes the least significant one while its p-value > `slstay` | `slstay` |
| `"stepwise"` | Forward, but a variable that has become non-significant can be removed | `slentry` ≤ `slstay` |
| `"anova"` | Tests each variable alone with a one-way ANOVA F test and keeps those with p-value ≤ `slentry`, sorted by decreasing F | `slentry`, `max_var` |

```r
sel <- LDAClassifier$new(selection = "stepwise", slentry = 0.05, slstay = 0.05)
sel$fit(split$X_train, split$y_train)
sel$selected_vars
sel$selection_history   # one row per step: variable, Wilks' lambda, F, p-value
```

A categorical variable is kept **as a whole**: if one of its dummies is
selected, all of them are kept.

With `anova_prefilter = TRUE`, the ANOVA filter is applied **before** a
forward, backward or stepwise selection, to reduce the number of candidate
variables in high dimension. `max_var` limits the number of variables kept
by the filter. The steps of the filter then appear in `selection_history`.

---

## High-dimensional data

When there are more variables than observations, the within-class
covariance matrix *W* cannot be inverted and the classic LDA cannot be used.
The high-dimensional LDA (`method = "highdim"`) shrinks *W* toward its
diagonal: *W*<sub>λ</sub> = (1 − λ) *W* + λ diag(*W*), with λ estimated from
the data (Schäfer and Strimmer, 2005) or given by `shrinkage`.

The data set `simu_highdim` has 90 observations and 150 variables, of which
only `V001` to `V005` separate the 3 classes:

```r
split_hd <- train_test_split(simu_highdim[, -1], simu_highdim$class, seed = 1)

# The classic LDA refuses: more variables than n - K
try(LDAClassifier$new()$fit(split_hd$X_train, split_hd$y_train))

# High-dimensional LDA on all the variables
hd <- LDAClassifier$new(method = "highdim")
hd$fit(split_hd$X_train, split_hd$y_train)
hd$shrinkage
hd$score(split_hd$X_test, split_hd$y_test)

# With a forward selection: finds the informative variables
fw <- LDAClassifier$new(method = "highdim", selection = "forward", slentry = 0.01)
fw$fit(split_hd$X_train, split_hd$y_train)
fw$selected_vars
fw$score(split_hd$X_test, split_hd$y_test)
```

The selection keeps most of the informative variables and removes the
noise, which improves the accuracy on the test sample.

The ANOVA filter does not invert any matrix, so it works even when there
are more variables than observations. It can be used alone, or as a
pre-filter, after which the classic LDA becomes possible again:

```r
# ANOVA filter alone: at most 10 variables
an <- LDAClassifier$new(method = "highdim", selection = "anova", slentry = 0.01,
                        max_var = 10)
an$fit(split_hd$X_train, split_hd$y_train)
an$selected_vars

# ANOVA pre-filter, then stepwise selection, with the classic LDA
pf <- LDAClassifier$new(selection = "stepwise", slentry = 0.01, slstay = 0.01,
                        anova_prefilter = TRUE, max_var = 20)
pf$fit(split_hd$X_train, split_hd$y_train)
pf$selected_vars
pf$selection_history   # steps of the filter, then of the stepwise selection
```

**Bonus: a real example.** The `Khan` data (package `ISLR2`) has 2,308 gene
expression measurements for 83 tumours of 4 types:

```r
# install.packages("ISLR2")
library(ISLR2)
khan <- LDAClassifier$new(method = "highdim")
khan$fit(as.data.frame(Khan$xtrain), factor(Khan$ytrain))
khan$score(as.data.frame(Khan$xtest), factor(Khan$ytest))
```

On these data, the selection strategies give (accuracy on the 20 test
tumours):

| Strategy | Genes kept | Test accuracy | Time |
|---|---|---|---|
| Forward selection (`method = "highdim"`) | 59 | 100 % | 1.8 s |
| ANOVA filter alone (`max_var = 50`) | 50 | 95 % | 0.6 s |
| ANOVA pre-filter (`max_var = 100`) + stepwise | 20 | 100 % | 0.6 s |

The ANOVA pre-filter gives a much smaller model, as accurate and three
times faster than the forward selection.

---

## The Shiny application

Once the package is installed (see [Installation](#installation)):

```r
library(ldapred)
run_app()
```

The application (in French) follows four steps, one tab each. The
screenshots below use the `iris` data, loaded from a tab-separated file.

**1. Data**: load a file (tab-separated text, CSV or XLSX), a file from a
URL, or the example data set (button *Manchots de Palmer*). The tab shows
the number of rows and columns, the numeric and categorical variables, and
a preview of the table.

![Data tab: a tab-separated file loaded, with a preview of the table](man/figures/Donnees.png)

**2. Variables**: choose the target, the explanatory and the illustrative
variables, the LDA method, the variable selection and its thresholds, and
an optional test sample. A recap checks the choices before fitting.

![Variables tab: target, explanatory variables, parameters of the model and recap](man/figures/Variables.png)

**3. Results**: key indicators (accuracy, number of observations and
variables, classes), confusion matrix as a heat map, evaluation on the test
sample, global test (Wilks' lambda), relevance of the variables, selection
steps and classification functions.

![Results tab: key indicators, confusion matrix and description of the model](man/figures/Resultats.png)

**4. Prediction**: predict one observation (form, with the membership
probabilities) or a whole file, and download the predictions.

![Prediction tab: predicted class and membership probabilities of a new observation](man/figures/Prediction.png)

Two example files are installed with the package:

```r
system.file("extdata", "palmer_penguins.txt", package = "ldapred")      # to fit a model
system.file("extdata", "palmer_penguins_new.txt", package = "ldapred")  # 12 new penguins to predict
```

The *Prediction* tab also has a button to load the 12 new penguins directly.

---

## Reference

### `LDAClassifier$new()`

| Argument | Default | Description |
|---|---|---|
| `method` | `"classic"` | `"classic"` or `"highdim"` (shrinkage of *W*) |
| `selection` | `"none"` | `"none"`, `"forward"`, `"backward"`, `"stepwise"` or `"anova"` |
| `slentry` | `0.15` | Significance level to enter a variable |
| `slstay` | `0.15` | Significance level to stay in the model |
| `max_iter` | `100` | Maximum number of selection steps |
| `max_var` | `NULL` | Maximum number of variables kept by the ANOVA filter (`NULL`: no limit) |
| `anova_prefilter` | `FALSE` | Applies the ANOVA filter before a forward, backward or stepwise selection |
| `shrinkage` | `NULL` | Shrinkage intensity in [0, 1] for `"highdim"` (`NULL`: estimated) |

### Methods

| Method | Description |
|---|---|
| `$fit(X, y)` | Fits the model (`X`: data frame, `y`: factor) |
| `$predict(X)` | Predicted classes (factor) |
| `$predict_proba(X)` | Membership probabilities (matrix) |
| `$evaluate(X, y)` | Confusion matrix and accuracy on new data |
| `$score(X, y)` | Accuracy on new data |
| `$print()` / `$summary()` | Short / detailed description |

### Other functions and data sets

| Name | Description |
|---|---|
| `train_test_split()` | Stratified split into training and test samples |
| `run_app()` | Launches the Shiny application |
| `palmer_penguins` | Example data set (344 penguins, numeric and categorical) |
| `simu_highdim` | Simulated high-dimensional data (90 × 150) |

Full documentation: `?LDAClassifier`, `?ldapred`, `?palmer_penguins`,
`?simu_highdim`, `?train_test_split`, `?run_app`.

---

## Validation

The predicted classes and posterior probabilities are identical to those of
the reference implementation `MASS::lda()`, on `iris` and on
`palmer_penguins` with categorical predictors (largest difference about
10<sup>-14</sup>, the precision of the computer). These comparisons are part
of the automatic tests of the package.

```r
library(MASS)
df <- na.omit(palmer_penguins)
ours <- LDAClassifier$new()$fit(df[, -1], df$species)
ref  <- lda(species ~ ., data = df)
all(ours$predict(df) == predict(ref, df)$class)                 # TRUE
max(abs(ours$predict_proba(df) - predict(ref, df)$posterior))  # ~ 1e-14
```

---

## Performance

Parts 1 and 2 of the benchmark script `dev/benchmark.R` measure the fitting time according to
the number of observations n (p = 20) and to the number of variables p
(n = 10,000), for `MASS::lda()`, the LDA alone and the complete `$fit()`.
Median time on simulated data (3 classes), compared with `MASS::lda()`:

| Data | `MASS::lda()` | ldapred: LDA only | ldapred: complete `$fit()` |
|---|---|---|---|
| n = 300,000, p = 20 | 1.35 s | 0.18 s | 0.77 s |
| n = 10,000, p = 200 | 2.13 s | 0.22 s | 0.75 s |

The complete `$fit()` also checks and encodes the data and computes all the
evaluation indicators, and is still faster than `MASS::lda()` alone.
Prediction is about 12 times faster than `predict()` of `MASS` for
300,000 observations, and the time grows linearly with the number of
observations.

![Time according to n](dev/benchmark_results/temps_selon_n.png)
![Time according to p](dev/benchmark_results/temps_selon_p.png)

**Complete chain.** Median time (3 runs) of `$fit()` from start to end
(checks, missing values, encoding, selection, LDA and summary), compared
with the native encoding of R (`model.matrix()`) followed by `MASS::lda()`,
without selection. The simulated data have 20 numeric and 2 categorical
variables and 3 classes.

| Data | No selection | Stepwise | `model.matrix()` + `MASS::lda()` |
|---|---|---|---|
| Penguins (n = 333, p = 6) | 0.01 s | 0.02 s | < 0.01 s |
| Simulated (n = 10,000, p = 22) | 0.05 s | 0.07 s | 0.05 s |
| Simulated (n = 100,000, p = 22) | 0.39 s | 0.52 s | 0.67 s |
| Simulated (n = 300,000, p = 22) | 1.33 s | 1.79 s | 2.16 s |

The whole chain takes less than a tenth of a second on small data sets and
grows linearly with n. From 100,000 observations, it is faster than
`MASS::lda()`, even with the stepwise selection, which adds about a third of
the time.

All the timings of this section (tables and plots) can be reproduced with
`source("dev/benchmark.R")`, from the root of the project (parts 1 to 3 of
the script).

---

## Repository structure

```
R/
  LDAClassifier.R        main class (orchestrates the steps) + train_test_split()
  preprocessing.R        preparation of the data: checks of compatibility,
                         missing values (class Preprocessor)
  categorical_encoder.R  dummy coding of the categorical variables
                         (class CategoricalEncoder)
  lda.R                  abstract LDA class
  lda_classic.R          classic LDA
  lda_high_dim.R         high-dimensional LDA (shrinkage)
  selection.R            variable selection (forward, backward, stepwise,
                         ANOVA filter)
  Summary.R              evaluation of the model (confusion, Wilks, partial F)
  checks.R               checks of the inputs
  run_app.R              launches the Shiny application
  data.R                 documentation of the data sets
  ldapred-package.R      help page of the package (?ldapred)
inst/app/                Shiny application
inst/extdata/            example files for the application
data/, data-raw/         data sets and the scripts that create them
tests/testthat/          automatic tests
man/                     help pages (generated by roxygen2)
man/figures/             screenshots of the application
dev/                     benchmark script and results
```

Steps of `LDAClassifier$fit(X, y)`:

```
checks  ->  Preprocessor (NA, CategoricalEncoder)  ->  Selection (optional)
        ->  LDA_classic / LDA_high_dim  ->  Summary
```

---

## References

- Rakotomalala R. (2020), *Pratique de l'Analyse Discriminante Linéaire*,
  version 1.0, Université Lumière Lyon 2,
  <https://eric.univ-lyon2.fr/ricco/cours/cours/Pratique_Analyse_Discriminante_Lineaire.pdf>.
- Rao C. R. (1951), An asymptotic expansion of the distribution of Wilks'
  criterion, *Bulletin of the International Statistical Institute*, 33,
  177-180.
- Schäfer J., Strimmer K. (2005), A shrinkage approach to large-scale
  covariance matrix estimation and implications for functional genomics,
  *Statistical Applications in Genetics and Molecular Biology*, 4(1),
  article 32, <https://doi.org/10.2202/1544-6115.1175>.
- SAS Institute, *The STEPDISC Procedure*, SAS/STAT User's Guide.
- Gorman K. B., Williams T. D., Fraser W. R. (2014), Ecological sexual
  dimorphism and environmental variability within a community of Antarctic
  penguins (genus *Pygoscelis*), *PLoS ONE*, 9(3), e90081,
  <https://doi.org/10.1371/journal.pone.0090081>.
- Venables W. N., Ripley B. D. (2002), *Modern Applied Statistics with S*,
  4th edition, Springer, ISBN 0-387-95457-0 (package `MASS`).

## License

MIT © ldapred team
