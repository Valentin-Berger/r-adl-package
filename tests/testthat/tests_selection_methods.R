# Tests de la contribution des variables, du backward et du stepwise

# DATA 1 du livre
X <- as.matrix(data.frame(X1 = c(0,2,4,6,8, 5,7,9,11,13,4),
                          X2 = c(3,1,6,9,7, 2,0,4,8,6,0)))
y <- factor(c(rep("g1", 5), rep("g2", 6)))

# iris (déjà dans R)
Xi <- as.matrix(iris[, 1:4])
yi <- iris$Species

# Petit jeu construit : xa = xb + xc (à peu près), xc entre en premier puis devient redondante
Xs <- cbind(
  xa = c(0.2, -1.0, -0.2, 0.2, -1.8, -0.8, -0.2, 1.0, -2.4, -0.3, -2.2, -1.0,
         1.8, 3.9, 4.0, 6.4, 2.7, 3.2, 1.4, 2.2, 3.8, 1.5, 2.6, 1.0),
  xb = c(1.2, -0.6, 0.7, 1.0, -0.1, 0.1, 0.4, 2.9, -1.6, 0.3, -2.0, -0.4,
         1.1, 1.5, 2.2, 3.2, 2.1, 2.4, 0.2, 0.6, 3.0, -0.5, 2.0, -0.2),
  xc = c(-0.9, -0.2, -1.3, -1.2, -1.9, -0.7, -0.7, -1.9, -1.3, -0.6, 0.0, -0.4,
         0.5, 2.1, 2.0, 3.5, 0.1, 0.8, 0.9, 1.6, 1.0, 1.7, 0.7, 1.2)
)
ys <- factor(rep(c("g1", "g2"), each = 12))

# Référence naïve du backward : det() et cov(), sans nos fonctions
reference_backward <- function(X, y, alpha_stay) {
  n <- nrow(X); K <- nlevels(y)
  lambda_of <- function(cols) {
    if (length(cols) == 0) return(1)
    Xs <- X[, cols, drop = FALSE]
    V <- stats::cov(Xs)
    W <- Reduce("+", lapply(levels(y), function(k) {
      (sum(y == k) - 1) * stats::cov(Xs[y == k, , drop = FALSE])
    })) / (n - K)
    det((n - K) / n * W) / det((n - 1) / n * V)
  }
  selected <- colnames(X)
  repeat {
    if (length(selected) == 0) break
    p <- length(selected)
    lambda_full <- lambda_of(selected)
    df2 <- n - K - p + 1
    pvals <- vapply(selected, function(v) {
      lw <- lambda_of(setdiff(selected, v))
      f <- df2 / (K - 1) * (lw / lambda_full - 1)
      stats::pf(f, K - 1, df2, lower.tail = FALSE)
    }, numeric(1))
    worst <- which.max(pvals)
    if (pvals[[worst]] < alpha_stay) break
    selected <- setdiff(selected, selected[worst])
  }
  selected
}

# ---- contribution des variables ----

test_that("contribution sur DATA 1 : les deux variables comptent dans le modèle complet", {
  vc <- variable_contribution(X, y)
  expect_equal(vc$variable, c("X1", "X2"))                       # triées par F décroissant
  expect_equal(vc$statistic, c(20.7821, 13.5626), tolerance = 1e-4)
  expect_equal(vc$p_value, c(0.001853, 0.006195), tolerance = 1e-3)
})

test_that("contribution d'une seule variable = F de l'ANOVA de R", {
  vc <- variable_contribution(X, y, variables = "X1")
  f_anova <- summary(stats::aov(X[, "X1"] ~ y))[[1]][["F value"]][1]
  expect_equal(vc$statistic, f_anova, tolerance = 1e-6)
})

test_that("contribution sur iris : Petal.Length est la plus utile", {
  vc <- variable_contribution(Xi, yi)
  expect_equal(vc$variable, c("Petal.Length", "Petal.Width", "Sepal.Width", "Sepal.Length"))
  expect_equal(vc$statistic, c(35.5902, 24.9043, 21.9359, 4.7212), tolerance = 1e-4)
})

# ---- backward ----

test_that("backward sur iris à 0.01 : retire Sepal.Length", {
  res <- backward_selection(Xi, yi, alpha_stay = 0.01)
  expect_setequal(res$selected, c("Sepal.Width", "Petal.Length", "Petal.Width"))
  expect_equal(res$steps$variable, "Sepal.Length")
  expect_equal(res$steps$p_value, 0.01033, tolerance = 1e-3)
})

test_that("backward sur iris à 0.05 : aucune variable retirée", {
  res <- backward_selection(Xi, yi, alpha_stay = 0.05)
  expect_length(res$selected, 4)
  expect_equal(nrow(res$steps), 0)
})

test_that("DATA 1 : le backward garde X1 et X2, le forward n'en trouve aucune (complémentarité)", {
  expect_setequal(backward_selection(X, y, alpha_stay = 0.05)$selected, c("X1", "X2"))
  expect_length(forward_selection(X, y, alpha = 0.05)$selected, 0)
})

test_that("backward : même sélection que la référence naïve (eaux-de-vie)", {
  res <- prepare_train(eaux_train, "TYPE")
  expect_equal(backward_selection(res$X, res$y, alpha_stay = 0.05)$selected,
               reference_backward(res$X, res$y, alpha_stay = 0.05))
})

test_that("backward : même sélection que la référence naïve (penguins)", {
  skip_if_not_installed("palmerpenguins")
  peng <- as.data.frame(palmerpenguins::penguins)
  peng$year <- NULL
  res <- suppressWarnings(prepare_train(peng, "species"))
  expect_equal(backward_selection(res$X, res$y, alpha_stay = 0.01)$selected,
               reference_backward(res$X, res$y, alpha_stay = 0.01))
})

# ---- stepwise ----

test_that("stepwise sur iris (0.01 / 0.05) : 3 entrées, aucune sortie", {
  res <- stepwise_selection(Xi, yi, alpha_enter = 0.01, alpha_stay = 0.05)
  expect_equal(res$selected, c("Petal.Length", "Sepal.Width", "Petal.Width"))
  expect_equal(res$steps$action, rep("enter", 3))
})

test_that("stepwise sur iris (0.05 / 0.05) : 4 variables", {
  res <- stepwise_selection(Xi, yi, alpha_enter = 0.05, alpha_stay = 0.05)
  expect_length(res$selected, 4)
})

test_that("stepwise sur DATA 1 à 0.10 : X1 puis X2", {
  res <- stepwise_selection(X, y, alpha_enter = 0.10, alpha_stay = 0.10)
  expect_equal(res$selected, c("X1", "X2"))
  expect_equal(res$steps$action, c("enter", "enter"))
})

test_that("stepwise retire une variable devenue redondante (action remove)", {
  res <- stepwise_selection(Xs, ys, alpha_enter = 0.05, alpha_stay = 0.10)
  expect_equal(res$steps$action, c("enter", "enter", "enter", "remove"))
  expect_equal(res$steps$variable, c("xc", "xa", "xb", "xc"))
  expect_equal(res$selected, c("xa", "xb"))
  expect_equal(res$steps$p_value[4], 0.15386, tolerance = 1e-3)
})

test_that("backward sur le même jeu construit : retire aussi xc", {
  res <- backward_selection(Xs, ys, alpha_stay = 0.10)
  expect_equal(res$selected, c("xa", "xb"))
  expect_equal(res$steps$variable, "xc")
})

# ---- cas d'erreur ----

test_that("arguments invalides : messages clairs", {
  expect_error(backward_selection(X, y, alpha_stay = 2), "alpha_stay")
  expect_error(stepwise_selection(X, y, alpha_enter = 0.1, alpha_stay = 0.05),
               "must not be greater")
  expect_error(variable_contribution(X, y, variables = "zz"), "column names")
})

test_that("backward : erreur claire si le modèle complet n'est pas estimable", {
  set.seed(2)
  X_wide <- matrix(rnorm(10 * 12), nrow = 10, dimnames = list(NULL, paste0("v", 1:12)))
  y_wide <- factor(rep(c("u", "v"), 5))
  expect_error(backward_selection(X_wide, y_wide), "estimable")
})