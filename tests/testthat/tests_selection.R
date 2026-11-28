# Tests de la sélection de variables forward (Ticket #5)

# DATA 1 du livre (sert à vérifier le F partiel contre l'ANOVA de R)
X <- as.matrix(data.frame(X1 = c(0,2,4,6,8, 5,7,9,11,13,4),
                          X2 = c(3,1,6,9,7, 2,0,4,8,6,0)))
y <- factor(c(rep("g1", 5), rep("g2", 6)))
G <- compute_barycenters(X, y)
W <- compute_pooled_cov(X, y, G)
n <- nrow(X); K <- nlevels(y)
T_mat <- compute_total_sscp(X)
E_mat <- compute_within_sscp(W, n, K)

# Référence naïve : la même méthode avec det() et cov(), sans nos fonctions
reference_forward <- function(X, y, alpha) {
  n <- nrow(X); K <- nlevels(y)
  lambda_of <- function(cols) {
    Xs <- X[, cols, drop = FALSE]
    V <- stats::cov(Xs)
    W <- Reduce("+", lapply(levels(y), function(k) {
      (sum(y == k) - 1) * stats::cov(Xs[y == k, , drop = FALSE])
    })) / (n - K)
    det((n - K) / n * W) / det((n - 1) / n * V)
  }
  selected <- character(0); lambda_current <- 1
  repeat {
    candidates <- setdiff(colnames(X), selected)
    if (length(candidates) == 0) break
    lambdas <- vapply(candidates, function(v) lambda_of(c(selected, v)), numeric(1))
    best <- which.min(lambdas)
    df2 <- n - K - (length(selected) + 1) + 1
    f <- df2 / (K - 1) * (lambda_current / lambdas[[best]] - 1)
    if (stats::pf(f, K - 1, df2, lower.tail = FALSE) >= alpha) break
    selected <- c(selected, candidates[best]); lambda_current <- lambdas[[best]]
  }
  selected
}

test_that("F partiel de la 1re variable = F de l'ANOVA de R", {
  lambda <- compute_wilks_lambda(E_mat[1, 1, drop = FALSE], T_mat[1, 1, drop = FALSE])
  pf <- compute_partial_f(1, lambda, n, K, p = 1)
  f_anova <- summary(stats::aov(X[, "X1"] ~ y))[[1]][["F value"]][1]
  expect_equal(pf$statistic, f_anova, tolerance = 1e-6)
})

test_that("F partiel : NA si trop peu d'observations", {
  expect_true(is.na(compute_partial_f(0.5, 0.4, n = 5, K = 2, p = 8)$statistic))
})

test_that("eaux-de-vie : forward à 0.01 retient MEOH, BU1, MEPR (livre)", {
  res <- prepare_train(eaux_train, "TYPE")
  sel <- forward_selection(res$X, res$y, alpha = 0.01)
  expect_setequal(sel$selected, c("MEOH", "BU1", "MEPR"))
})

test_that("penguins : même sélection que la référence naïve", {
  skip_if_not_installed("palmerpenguins")
  peng <- as.data.frame(palmerpenguins::penguins)
  peng$year <- NULL
  res <- suppressWarnings(prepare_train(peng, "species"))
  sel <- forward_selection(res$X, res$y, alpha = 0.01)
  expect_equal(sel$selected, reference_forward(res$X, res$y, alpha = 0.01))
})

# Constante écartée, testée sur eaux-de-vie (3 variables réellement sélectionnées)
test_that("variable constante : écartée, la sélection reste la même", {
  res <- prepare_train(eaux_train, "TYPE")
  X_const <- cbind(res$X, CONST = 5)            # colonne constante ajoutée
  sel <- forward_selection(X_const, res$y, alpha = 0.01)
  expect_false("CONST" %in% sel$selected)
  expect_setequal(sel$selected, c("MEOH", "BU1", "MEPR"))
})

test_that("aucune variable utile : sélection vide, sans erreur", {
  set.seed(1)                                                   # même tirage à chaque exécution
  X_noise <- matrix(rnorm(40 * 3), nrow = 40,
                    dimnames = list(NULL, c("a", "b", "c")))    # 3 colonnes de bruit pur
  y_noise <- factor(rep(c("u", "v"), 20))                       # 2 classes sans lien avec X
  sel <- forward_selection(X_noise, y_noise, alpha = 1e-10)     # seuil très strict
  expect_length(sel$selected, 0)                                # aucune variable retenue
})

test_that("arguments invalides : messages clairs", {
  expect_error(forward_selection(X, y, alpha = 2), "alpha")
  expect_error(forward_selection(X, y[1:5]), "same number")
  expect_error(forward_selection(unname(X), y), "column names")
  expect_error(forward_selection(X, factor(rep("g1", 11))), "2 classes")
})