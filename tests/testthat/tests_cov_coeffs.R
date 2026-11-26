# Tests de la covariance intra-classes, des a priori, des coefficients
# et des matrices non inversibles

# DATA 1 (11 individus du livre de Ricco)
X <- as.matrix(data.frame(X1 = c(0,2,4,6,8, 5,7,9,11,13,4),
                          X2 = c(3,1,6,9,7, 2,0,4,8,6,0)))
y <- factor(c(rep("g1", 5), rep("g2", 6)))   # 5 individus en g1, 6 en g2

G <- compute_barycenters(X, y)               # centres des classes
W <- compute_pooled_cov(X, y, G)             # covariance intra-classes
pi_k <- compute_priors(y)$pi_k               # probabilités a priori

test_that("barycentres de DATA 1 : g1 = (4 ; 5.2), g2 = (8.166667 ; 3.333333)", {
  expect_equal(unname(G), matrix(c(4, 8.166667, 5.2, 3.333333), nrow = 2),
               tolerance = 1e-6)
})

test_that("matrice W de DATA 1", {
  expect_equal(as.numeric(W), c(11.203704, 8.962963, 8.962963, 10.459259),
               tolerance = 1e-5)
})

test_that("propriétés de W : check_cov_matrix", {
  expect_true(check_cov_matrix(W, ncol(X)))                    # cas normal
  expect_error(check_cov_matrix(W, 3))                         # mauvaise taille

  W_asym <- W; W_asym[1, 2] <- 0
  expect_error(check_cov_matrix(W_asym, 2))                    # non symétrique

  W_sing <- matrix(c(1, 2, 2, 4), 2)
  expect_error(check_cov_matrix(W_sing, 2))                    # non inversible
})

test_that("probabilités a priori", {
  expect_equal(unname(compute_priors(y)$n_k), c(5, 6))
  expect_equal(unname(compute_priors(y)$pi_k), c(5, 6) / 11)
  expect_equal(unname(compute_priors(y, priors = c(g1 = 0.5, g2 = 0.5))$pi_k), c(0.5, 0.5))
  expect_equal(unname(compute_priors(y, priors = c(g2 = 0.6, g1 = 0.4))$pi_k),
               c(0.4, 0.6))                                     # noms dans le désordre
  expect_error(compute_priors(y, priors = c(0.7, 0.7)))         # somme différente de 1
  expect_error(compute_priors(y, priors = c(1, 0)))             # valeur nulle
})

test_that("coefficients et constantes de DATA 1", {
  res <- compute_coefficients(W, G, pi_k)
  expect_equal(as.numeric(res$coefficients[, "g1"]), c(-0.129462, 0.608108), tolerance = 1e-5)
  expect_equal(as.numeric(res$coefficients[, "g2"]), c(1.507304, -0.972973), tolerance = 1e-5)
  expect_equal(as.numeric(res$constants), c(-2.110615, -5.139339), tolerance = 1e-5)
})

test_that("eaux-de-vie, apprentissage : dimensions, W et coefficients du livre", {
  res_eaux <- prepare_train(eaux_train, "TYPE")
  expect_identical(dim(res_eaux$X), c(52L, 8L))
  expect_equal(as.numeric(table(res_eaux$y)), c(17, 15, 20))    # KIRSCH, MIRAB, POIRE

  G_eaux <- compute_barycenters(res_eaux$X, res_eaux$y)
  W_eaux <- compute_pooled_cov(res_eaux$X, res_eaux$y, G_eaux)
  expect_equal(unname(diag(W_eaux)),
               c(40223.7025, 15093.4728, 36.221265, 2825.92714,
                 2156.40818, 245.69489, 340956.9520, 66.145806),
               tolerance = 1e-6)
  expect_equal(unname(W_eaux[1, 2]), 7653.7918, tolerance = 1e-6)
  expect_true(check_cov_matrix(W_eaux, 8))

  pi_eaux <- compute_priors(res_eaux$y)$pi_k
  res_e <- compute_coefficients(W_eaux, G_eaux, pi_eaux)
  coef_livre <- matrix(c(                                       # tableau du livre (8 variables x 3 classes)
    0.003428,  0.029028,  0.033390,
    0.006390,  0.016413,  0.007513,
    -0.063681,  0.405390,  0.318047,
    -0.000883,  0.071352,  0.114993,
    0.023082,  0.029763, -0.008486,
    0.037494, -0.128942,  0.061780,
    0.001971, -0.005413, -0.008318,
    0.066184, -0.226424, -0.130332), nrow = 8, byrow = TRUE)
  expect_equal(unname(round(res_e$coefficients, 6)), coef_livre, tolerance = 1e-6)
  expect_equal(unname(round(res_e$constants, 6)), c(-5.016453, -18.840685, -24.764879),
               tolerance = 1e-6)
})

test_that("matrices non inversibles : erreur claire attendue", {
  X3 <- cbind(X, X3 = 2 * X[, "X1"])                            # colinéarité
  G3 <- compute_barycenters(X3, y)
  expect_error(compute_coefficients(compute_pooled_cov(X3, y, G3), G3, pi_k))

  Xc <- cbind(X, X3 = 5)                                        # variable constante
  Gc <- compute_barycenters(Xc, y)
  expect_error(compute_coefficients(compute_pooled_cov(Xc, y, Gc), Gc, pi_k))

  set.seed(1)                                                   # plus de variables que d'individus
  X_wide <- matrix(rnorm(6 * 8), nrow = 6)
  y_wide <- factor(rep(c("a", "b"), 3))
  G_wide <- compute_barycenters(X_wide, y_wide)
  expect_error(compute_coefficients(compute_pooled_cov(X_wide, y_wide, G_wide), G_wide,
                                    compute_priors(y_wide)$pi_k))

  W_na <- W; W_na[1, 1] <- NA                                   # NA dans W
  expect_error(compute_coefficients(W_na, G, pi_k))
})

# Implémentation de référence : le calcul du livre (boucle sur les classes, cov(), inverse explicite de W)
reference_lda <- function(X, y) {
  n <- nrow(X); K <- nlevels(y)
  n_k <- table(y); pi_k <- as.numeric(n_k) / n
  mb_k <- t(sapply(levels(y), function(k) colMeans(X[y == k, , drop = FALSE])))   # barycentres (K x p)
  W <- Reduce("+", lapply(levels(y), function(k) {
    (sum(y == k) - 1) * stats::cov(X[y == k, , drop = FALSE])                      # (n_k - 1) * V_k
  })) / (n - K)
  invW <- solve(W)                                                                  # inverse explicite
  list(W = W,
       coefficients = t(mb_k %*% invW),                                             # formule du livre
       constants = log(pi_k) - 0.5 * diag(mb_k %*% invW %*% t(mb_k)))
}

# Compare notre calcul à la référence : TRUE si W, coefficients et constantes coïncident
same_as_reference <- function(X, y) {
  G <- compute_barycenters(X, y)
  W <- compute_pooled_cov(X, y, G)
  res <- compute_coefficients(W, G, compute_priors(y)$pi_k)
  ref <- reference_lda(X, y)
  isTRUE(all.equal(unname(W), unname(ref$W), tolerance = 1e-8)) &&
    isTRUE(all.equal(unname(res$coefficients), unname(ref$coefficients), tolerance = 1e-8)) &&
    isTRUE(all.equal(unname(res$constants), unname(ref$constants), tolerance = 1e-8))
}

test_that("comparaison avec la référence : DATA 1", {
  expect_true(same_as_reference(X, y))
})

test_that("comparaison avec la référence : eaux-de-vie", {
  res_eaux <- prepare_train(eaux_train, "TYPE")
  expect_true(same_as_reference(res_eaux$X, res_eaux$y))
})

test_that("comparaison avec la référence : penguins (3 classes déséquilibrées)", {
  skip_if_not_installed("palmerpenguins")                       # ignoré si le package est absent
  peng <- as.data.frame(palmerpenguins::penguins)
  peng$year <- NULL                                             # l'année n'est pas une caractéristique
  res_peng <- suppressWarnings(prepare_train(peng, "species"))  # 11 lignes avec NA supprimées
  expect_true(same_as_reference(res_peng$X, res_peng$y))
})
