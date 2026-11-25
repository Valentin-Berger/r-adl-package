
# Tests du Lambda de Wilks et des tests de significativité (Ticket #4)
# Lancement depuis la racine du projet : source("tests/tests_lambda.R")

# Chargement des fonctions du projet
source("R/prepare_data.R")
source("R/adl_stats.R")
source("R/adl_coefficients.R")
source("R/adl_lambda.R")

# stopifnot() ne dit rien si tout est TRUE ; is_error() renvoie TRUE si l'expression produit une erreur
is_error <- function(expr) inherits(try(expr, silent = TRUE), "try-error")

# Calcul de référence (formules du livre, sans nos fonctions)
reference_wilks <- function(X, y) {
  n <- nrow(X); p <- ncol(X); K <- nlevels(y)
  V <- stats::cov(X)                                              # covariance totale
  W <- Reduce("+", lapply(levels(y), function(k) {
    (sum(y == k) - 1) * stats::cov(X[y == k, , drop = FALSE])     # (n_k - 1) * covariance de la classe k
  })) / (n - K)                                                   # covariance intra-classes
  lambda <- det((n - K) / n * W) / det((n - 1) / n * V)           # det(Wb) / det(Vb)
  LB <- -(n - 1 - (p + K) / 2) * log(lambda)                      # Bartlett
  A <- n - K - (p - K + 2) / 2                                    # A, B, C : termes de Rao
  denominator <- p^2 + (K - 1)^2 - 5
  B <- ifelse(denominator > 0, sqrt((p^2 * (K - 1)^2 - 4) / denominator), 1)
  C <- (p * (K - 1) - 2) / 2
  FRAO <- ((1 - lambda^(1 / B)) / lambda^(1 / B)) * ((A * B - C) / (p * (K - 1)))   # F de Rao
  c(lambda, LB, FRAO)                                             # Wilks, Bartlett, Rao
}

# DATA 1 du livre : 11 individus, 2 variables, 2 classes
X <- as.matrix(data.frame(X1 = c(0,2,4,6,8, 5,7,9,11,13,4),
                          X2 = c(3,1,6,9,7, 2,0,4,8,6,0)))
y <- factor(c(rep("g1", 5), rep("g2", 6)))   # 5 individus en g1, 6 en g2

G <- compute_barycenters(X, y)               # centres des classes
W <- compute_pooled_cov(X, y, G)             # covariance intra-classes (ticket #8)

n <- nrow(X); p <- ncol(X); K <- nlevels(y)  # effectif, nombre de variables, nombre de classes

# 1 Matrices de dispersion totale (T) et intra-classes (E)
T_mat <- compute_total_sscp(X)
E_mat <- compute_within_sscp(W, n, K)
stopifnot(isTRUE(all.equal(as.numeric(T_mat), c(148.181818, 59.454545, 59.454545, 103.636364), tolerance = 1e-6)))
stopifnot(isTRUE(all.equal(as.numeric(E_mat), c(100.833333, 80.666667, 80.666667, 94.133333), tolerance = 1e-6)))

# 2 Lambda de Wilks (livre : 0.2524633)
log_lambda <- compute_log_wilks(E_mat, T_mat)
stopifnot(isTRUE(all.equal(compute_wilks_lambda(E_mat, T_mat), 0.2524633, tolerance = 1e-6)))

# 3 Test de Bartlett (livre : 11.01192, ddl 2, p = 0.004062495)
bart <- bartlett_test(log_lambda, n, p, K)
stopifnot(isTRUE(all.equal(bart$statistic, 11.01192, tolerance = 1e-6)), bart$df == 2)
stopifnot(isTRUE(all.equal(bart$p_value, 0.004062495, tolerance = 1e-6)))

# 4 Test de Rao (livre : 11.84389, ddl 2 et 8, p = 0.004062495)
rao <- rao_test(log_lambda, n, p, K)
stopifnot(isTRUE(all.equal(rao$statistic, 11.84389, tolerance = 1e-6)))
stopifnot(isTRUE(all.equal(c(rao$df1, rao$df2), c(2, 8))))
stopifnot(isTRUE(all.equal(rao$p_value, 0.004062495, tolerance = 1e-6)))

# 5 Tableau récapitulatif et interprétation
stopifnot(nrow(wilks_summary(X, y)) == 3)                                        # 3 lignes : Wilks, Bartlett, Rao
stopifnot(startsWith(interpret_wilks_test(0.001), "H0 rejected"))                # p-value petite : on rejette H0
stopifnot(startsWith(interpret_wilks_test(0.5), "H0 not rejected"))              # p-value grande : on ne rejette pas
stopifnot(startsWith(interpret_wilks_test(NA_real_), "The test cannot be computed"))   # test impossible

# 6 Eaux de vie
load("data/eaux_train.rda")
res_eaux <- prepare_train(eaux_train, "TYPE")
ws_eaux <- wilks_summary(res_eaux$X, res_eaux$y)
stopifnot(isTRUE(all.equal(ws_eaux$statistic[1], 0.06671324, tolerance = 1e-6)))
stopifnot(isTRUE(all.equal(ws_eaux$statistic[2], 123.1845, tolerance = 1e-6)))
stopifnot(isTRUE(all.equal(ws_eaux$statistic[3], 15.07606, tolerance = 1e-6)))
stopifnot(isTRUE(all.equal(c(ws_eaux$df1[2], ws_eaux$df1[3], ws_eaux$df2[3]), c(16, 16, 84))))

# 7 Cas d'erreur : un message clair, jamais un plantage incompréhensible
# error_message() renvoie le message d'erreur de l'expression, ou "" s'il n'y a pas d'erreur
error_message <- function(expr) tryCatch({ expr; "" }, error = function(e) conditionMessage(e))

X_collin <- cbind(X, X3 = 2 * X[, "X1"])                    # variable colinéaire
stopifnot(grepl("singular", error_message(wilks_summary(X_collin, y))))

X_const <- cbind(X, X3 = 5)                                 # variable constante
stopifnot(grepl("singular", error_message(wilks_summary(X_const, y))))

set.seed(1)                                                 # plus de variables que d'individus (6 x 8)
X_wide <- matrix(rnorm(6 * 8), nrow = 6)
y_wide <- factor(rep(c("a", "b"), 3))
stopifnot(grepl("singular", error_message(wilks_summary(X_wide, y_wide))))

X_na <- X; X_na[1, 1] <- NA                                 # valeur manquante
stopifnot(grepl("missing", error_message(wilks_summary(X_na, y))))

# Rao avec trop peu d'observations : pas d'erreur, le résultat est NA
stopifnot(is.na(rao_test(-1, n = 5, p = 8, K = 2)$statistic))
cat("tous les tests passent\n")


