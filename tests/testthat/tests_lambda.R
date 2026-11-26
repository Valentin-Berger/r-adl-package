# Tests du Lambda de Wilks et des tests de significativité

# DATA 1 du livre : 11 individus, 2 variables, 2 classes
X <- as.matrix(data.frame(X1 = c(0,2,4,6,8, 5,7,9,11,13,4),
                          X2 = c(3,1,6,9,7, 2,0,4,8,6,0)))
y <- factor(c(rep("g1", 5), rep("g2", 6)))   # 5 individus en g1, 6 en g2

G <- compute_barycenters(X, y)               # centres des classes
W <- compute_pooled_cov(X, y, G)             # covariance intra-classes (ticket #8)

n <- nrow(X); p <- ncol(X); K <- nlevels(y)  # effectif, nombre de variables, nombre de classes

T_mat <- compute_total_sscp(X)               # dispersion totale
E_mat <- compute_within_sscp(W, n, K)        # dispersion intra-classes
log_lambda <- compute_log_wilks(E_mat, T_mat)

test_that("matrices de dispersion totale (T) et intra-classes (E)", {
  expect_equal(as.numeric(T_mat), c(148.181818, 59.454545, 59.454545, 103.636364),
               tolerance = 1e-6)
  expect_equal(as.numeric(E_mat), c(100.833333, 80.666667, 80.666667, 94.133333),
               tolerance = 1e-6)
})

test_that("Lambda de Wilks reproduit le livre (0.2524633)", {
  expect_equal(compute_wilks_lambda(E_mat, T_mat), 0.2524633, tolerance = 1e-6)
})

test_that("test de Bartlett reproduit le livre", {
  bart <- bartlett_test(log_lambda, n, p, K)
  expect_equal(bart$statistic, 11.01192, tolerance = 1e-6)
  expect_equal(bart$df, 2)
  expect_equal(bart$p_value, 0.004062495, tolerance = 1e-6)
})

test_that("test de Rao reproduit le livre", {
  rao <- rao_test(log_lambda, n, p, K)
  expect_equal(rao$statistic, 11.84389, tolerance = 1e-6)
  expect_equal(c(rao$df1, rao$df2), c(2, 8))
  expect_equal(rao$p_value, 0.004062495, tolerance = 1e-6)
})

test_that("tableau récapitulatif et phrases d'interprétation", {
  expect_equal(nrow(wilks_summary(X, y)), 3)                     # Wilks, Bartlett, Rao
  expect_match(interpret_wilks_test(0.001), "^H0 rejected")      # p petite : on rejette H0
  expect_match(interpret_wilks_test(0.5), "^H0 not rejected")    # p grande : on ne rejette pas
  expect_match(interpret_wilks_test(NA_real_), "^The test cannot be computed")
})

test_that("eaux-de-vie reproduit le livre (DATA 2 TRAIN)", {
  res_eaux <- prepare_train(eaux_train, "TYPE")
  ws_eaux <- wilks_summary(res_eaux$X, res_eaux$y)

  expect_equal(ws_eaux$statistic[1], 0.06671324, tolerance = 1e-6)   # Lambda
  expect_equal(ws_eaux$statistic[2], 123.1845,   tolerance = 1e-6)   # Bartlett
  expect_equal(ws_eaux$statistic[3], 15.07606,   tolerance = 1e-6)   # Rao
  expect_equal(c(ws_eaux$df1[2], ws_eaux$df1[3], ws_eaux$df2[3]), c(16, 16, 84))
})

test_that("cas d'erreur : message clair, jamais un plantage incompréhensible", {
  X_collin <- cbind(X, X3 = 2 * X[, "X1"])           # variable colinéaire
  expect_error(wilks_summary(X_collin, y), "singular")

  X_const <- cbind(X, X3 = 5)                        # variable constante
  expect_error(wilks_summary(X_const, y), "singular")

  set.seed(1)                                        # plus de variables que d'individus (6 x 8)
  X_wide <- matrix(rnorm(6 * 8), nrow = 6)
  y_wide <- factor(rep(c("a", "b"), 3))
  expect_error(wilks_summary(X_wide, y_wide), "singular")

  X_na <- X; X_na[1, 1] <- NA                        # valeur manquante
  expect_error(wilks_summary(X_na, y), "missing")
})

test_that("Rao avec trop peu d'observations : pas d'erreur, résultat NA", {
  expect_true(is.na(rao_test(-1, n = 5, p = 8, K = 2)$statistic))
})

# Calcul de référence : formules du livre, sans nos fonctions
reference_wilks <- function(X, y) {
  n <- nrow(X); p <- ncol(X); K <- nlevels(y)
  V <- stats::cov(X)                                              # covariance totale
  W <- Reduce("+", lapply(levels(y), function(k) {
    (sum(y == k) - 1) * stats::cov(X[y == k, , drop = FALSE])     # (n_k - 1) * covariance de la classe k
  })) / (n - K)                                                   # covariance intra-classes
  lambda <- det((n - K) / n * W) / det((n - 1) / n * V)           # det(Wb) / det(Vb)
  LB <- -(n - 1 - (p + K) / 2) * log(lambda)                      # Bartlett
  A <- n - K - (p - K + 2) / 2                                    # termes de Rao
  denominator <- p^2 + (K - 1)^2 - 5
  B <- ifelse(denominator > 0, sqrt((p^2 * (K - 1)^2 - 4) / denominator), 1)
  C <- (p * (K - 1) - 2) / 2
  FRAO <- ((1 - lambda^(1 / B)) / lambda^(1 / B)) * ((A * B - C) / (p * (K - 1)))
  c(lambda, LB, FRAO)                                             # Wilks, Bartlett, Rao
}

test_that("Wilks, Bartlett et Rao concordent avec la référence (penguins)", {
  skip_if_not_installed("palmerpenguins")                         # ignoré si le package est absent
  peng <- as.data.frame(palmerpenguins::penguins)
  peng$year <- NULL                                               # l'année n'est pas une caractéristique
  res_peng <- suppressWarnings(prepare_train(peng, "species"))    # 11 lignes avec NA supprimées

  ws  <- wilks_summary(res_peng$X, res_peng$y)
  ref <- reference_wilks(res_peng$X, res_peng$y)
  expect_equal(ws$statistic, ref, tolerance = 1e-6)               # même ordre : Wilks, Bartlett, Rao
})
