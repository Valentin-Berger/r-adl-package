


# Charger les fonctions
source("prepare_data.R")
source("adl_stats.R")
source("adl_coefficients.R")
source("adl_prediction_proba.R")


# Préparer les données
data(iris)

set.seed(123)

# Séparation stratifiée :
# 40 observations par classe pour l'apprentissage
train_indices <- unlist(
  lapply(
    split(seq_len(nrow(iris)), iris$Species),
    sample,
    size = 40
  )
)

train_data <- iris[train_indices, ]
test_data <- iris[-train_indices, ]


# Préparation des données d'apprentissage


prepared <- prepare_train(
  data = train_data,
  target = "Species",
  standardize = TRUE
)

X_train <- prepared$X
y_train <- prepared$y
prep <- prepared$prep

# Préparation des nouvelles données avec
# les paramètres appris sur le train
X_test <- prepare_new(test_data, prep)

y_test <- factor(
  test_data$Species,
  levels = levels(y_train)
)


# Initialisation des paramètres de l'ADL

# Barycentres des classes
G <- compute_barycenters(X_train, y_train)

# Probabilités a priori
priors <- compute_priors(y_train)

pi_k <- priors$pi_k

# Covariance intra-classes poolée
W <- compute_pooled_cov(X_train, y_train, G)

# Vérification de la matrice de covariance
check_cov_matrix(W, ncol(X_train))

# Calcul des coefficients et constantes
params <- compute_coefficients(W, G, pi_k)

coefficients <- params$coefficients
constants <- params$constants

# Affichage des paramètres
cat("\nBarycentres :\n")
print(G)

cat("\nProbabilités a priori :\n")
print(pi_k)

cat("\nCovariance poolée :\n")
print(W)

cat("\nCoefficients discriminants :\n")
print(coefficients)

cat("\nConstantes discriminantes :\n")
print(constants)

# Calcul des scores discriminants
scores <- compute_scores(
  X_test,
  coefficients,
  constants
)

cat("\nScores discriminants :\n")
print(head(scores))

# Vérification des dimensions
cat("\nDimensions des scores :\n")
print(dim(scores))

# Calcul des probabilités a posteriori

probas <- compute_proba(scores)

cat("\nProbabilités a posteriori :\n")
print(head(probas))

# Vérifier que chaque ligne totalise 1
cat("\nSomme des probabilités par individu :\n")
print(rowSums(probas))

cat("\nToutes les sommes sont-elles égales à 1 ?\n")
print(all(abs(rowSums(probas) - 1) < 1e-10))

# Vérifier les bornes des probabilités
cat("\nToutes les probabilités sont-elles entre 0 et 1 ?\n")
print(all(probas >= 0 & probas <= 1))

# Prédiction des classes

classes <- levels(y_train)

predicted <- factor(
  classes[max.col(scores, ties.method = "first")],
  levels = classes
)

cat("\nClasses prédites :\n")
print(head(predicted))

# Évaluation des prédictions

cat("\nMatrice de confusion :\n")
print(table(
  Reel = y_test,
  Predit = predicted
))

accuracy <- mean(predicted == y_test)

cat("\nTaux de bonnes prédictions :\n")
print(accuracy)

# Comparaison avec MASS::lda()

library(MASS)

model_mass <- MASS::lda(
  x = X_train,
  grouping = y_train,
  prior = pi_k
)

pred_mass <- predict(
  model_mass,
  newdata = X_test
)

cat("\nComparaison des classes prédites :\n")
print(table(
  Notre_modele = predicted,
  MASS = pred_mass$class
))

cat("\nComparaison des probabilités :\n")
print(head(probas))
print(head(pred_mass$posterior))

cat("\nDifférence maximale entre les probabilités :\n")
print(max(abs(probas - pred_mass$posterior)))

cat("\nTaux de bonnes prédictions de MASS :\n")
print(mean(pred_mass$class == y_test))

