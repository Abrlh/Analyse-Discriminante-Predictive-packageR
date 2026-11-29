### Code pour utiliser la sélection de variables (R/selection.R) :

```r
X <- iris[, 1:4]          # data.frame ou matrice numérique, avec noms de colonnes, sans NA
y <- iris$Species         # facteur (ou vecteur), au moins 2 classes

sel <- SelectionStepwise$new(slentry = 0.15, slstay = 0.15)
sel$fit(X, y)
```

| nom | description |
| - | - |
| sel | paramètres + variables sélectionnées |
| sel$selected | noms des variables retenues, dans l'ordre d'entrée |
| sel$summary() | historique étape par étape (lambda, lambda partiel, R2 partiel, F, p-value) |
| sel$history | le même historique en data.frame (pour Shiny / le manager) |
| X_sel <- sel$transform(X) | X réduit aux variables retenues, même type que X |

### En une ligne

```r
X_sel <- SelectionStepwise$new()$fit_transform(X, y)
```

### Les méthodes disponibles (même utilisation pour toutes)

| classe | principe | paramètres | quand l'utiliser |
| - | - | - | - |
| SelectionStepwise | ajout puis retrait à chaque tour (STEPDISC) | slentry <= slstay, max_iter | cas général, méthode de référence |
| SelectionForward | ajouts uniquement (STEPDISC) | slentry, max_iter | cas général, marche en grande dimension |
| SelectionBackward | retraits uniquement, part de toutes les variables (STEPDISC) | slstay, max_iter | petit p, nécessite n - K >= p |
| SelectionANOVA | un F d'ANOVA par variable, prise seule | slentry, max_var | grande dimension, seule ou en pré-filtre |

```r
SelectionForward$new(slentry = 0.15)
SelectionBackward$new(slstay = 0.15)
SelectionANOVA$new(slentry = 0.05, max_var = NULL)
```

Paramètres (tous fixés à la création, en lecture seule ensuite) :

- slentry : une variable entre si la p-value de son F partiel est <= slentry (défaut 0.15, comme SAS)
- slstay : une variable sélectionnée sort si sa p-value devient > slstay (défaut 0.15)
- max_iter : nombre maximal de tours (défaut 100)
- max_var (ANOVA uniquement) : nombre maximal de variables gardées (défaut NULL, pas de limite)

### Grande dimension

- Backward est refusé si p > n - K (le modèle complet n'est pas calculable).
- Avec beaucoup de variables, STEPDISC au seuil 0.15 garde des variables de bruit (sur Madelon, 500 variables : 88 retenues, pas mieux que 2 ou 3). Deux solutions :
  - un seuil plus strict : `SelectionStepwise$new(slentry = 0.001, slstay = 0.001)`
  - un pré-filtre ANOVA, puis STEPDISC sur les variables restantes :

```r
X_filtre <- SelectionANOVA$new(max_var = 50)$fit_transform(X, y)
sel <- SelectionStepwise$new()$fit(X_filtre, y)
```

- SelectionANOVA ignore la redondance entre variables (deux variables très corrélées peuvent être gardées toutes les deux) : c'est un filtre, pas un remplaçant de STEPDISC donc dans l'idéal il faut faire tourner l'un PUIS l'autre dans le cas de la grande dimension.
- Sur ce dernier point je dirai qu'il faut laisser le choix à l'utilisateur de s'il veut faire une double sélection ANOVA + stepwise dans le cas de la grande dim. ou juste une sélection unique avec ANOVA, au risque qu'elle soit moins précise.

### Variables catégorielles (R/categorical_encoder.R)

La sélection et la LDA n'acceptent que des colonnes numériques. `CategoricalEncoder` transforme les colonnes catégorielles en indicatrices 0/1 (codage K-1) et rend une matrice numérique utilisable telle quelle par les deux.

```r
data(GermanCredit, package = "klaR")   # exemple : 7 numériques, 13 catégorielles
X <- GermanCredit[, -21]                # data.frame, avec noms de colonnes, sans NA
y <- GermanCredit$credit_risk

enc <- CategoricalEncoder$new(min_freq = 0.01)
Z <- enc$fit_transform(X)               # matrice numérique 1000 x 48
```

| nom | description |
| - | - |
| enc | paramètre + nombre de colonnes (entrée, numériques, catégorielles, sortie) |
| enc$summary() | une ligne par variable catégorielle : nb de modalités, référence, regroupement "other" |
| enc$output_names | noms des colonnes de sortie, `variable_modalite` pour les indicatrices |
| enc$levels / enc$reference | modalités gardées / modalité de référence de chaque variable |
| Z <- enc$transform(X) | encode un nouveau jeu avec ce qui a été appris au fit |

Règles :

- une variable à K modalités donne K - 1 indicatrices ; la référence (la plus fréquente) n'a pas de colonne
- les colonnes numériques passent sans changement, les colonnes constantes sont ignorées (avec un warning)
- min_freq : les modalités plus rares que min_freq sont regroupées en "other", s'il y en a au moins deux (défaut 0.01, 0 pour ne rien regrouper)
- au transform, une modalité jamais vue devient "other" s'il existe, sinon la référence (toutes ses indicatrices à 0) : pas d'erreur en prédiction
- une colonne manquante au transform donne une erreur

### Chaîne complète : encodeur, sélection, LDA

Le fit de l'encodeur et de la sélection se fait sur l'apprentissage uniquement, puis on applique transform au test.

```r
enc <- CategoricalEncoder$new()
Z_app <- enc$fit_transform(X_app)
Z_test <- enc$transform(X_test)

sel <- SelectionStepwise$new()
Z_app <- sel$fit_transform(Z_app, y_app)
Z_test <- sel$transform(Z_test)

lda <- LDA_classic$new()
lda$fit(Z_app, y_app)
pred <- lda$predict(Z_test)
```

- La sélection porte sur des modalités et non sur des variables entières : elle peut garder `purpose_car..used.` sans les autres modalités de `purpose`.
- Sur un jeu sans catégorielle, l'encodeur ne change rien (même sélection, même résultat).
