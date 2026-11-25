# Lambda de Wilks et tests de significativité (Bartlett, Rao)
# Ce fichier ne contient que des fonctions

#' Total sums of squares and cross-products matrix
#' @param X numeric matrix (n x p) of explanatory variables.
#' @return p x p matrix: crossproduct of the centered data (not divided).
compute_total_sscp <- function(X) {
  X_centered <- sweep(X, 2, colMeans(X))   # chaque colonne moins sa moyenne
  crossprod(X_centered)                    # t(X_centered) %*% X_centered
}

#' Within-class sums of squares and cross-products matrix
#' @param W p x p pooled within-class covariance, see compute_pooled_cov().
#' @param n number of observations.
#' @param K number of classes.
#' @return p x p matrix: W multiplied back by n - K.
compute_within_sscp <- function(W, n, K) {
  (n - K) * W                              # on annule la division faite dans covariance et coefficients discriminents
}

#' Logarithm of the determinant of a positive definite matrix
#' @param M square numeric matrix.
#' @return log(det(M)), or an error if M is singular.
compute_log_det <- function(M) {
  if (!all(is.finite(M))) stop("The matrix contains missing or infinite values.", call. = FALSE)
  if (rcond(M) < 1e-12) {                  # même seuil que dans cov et coefficients
    stop("The matrix is singular: collinear or constant variables, ",
         "or more variables than observations.", call. = FALSE)
  }
  as.numeric(determinant(M, logarithm = TRUE)$modulus)   # log(det) sans calculer det : pas de dépassement
}

#' Logarithm of Wilks' Lambda
#' @param E p x p within-class SSCP matrix.
#' @param T_mat p x p total SSCP matrix.
#' @return log(det(E) / det(T_mat)), a number lower than or equal to 0.
compute_log_wilks <- function(E, T_mat) {
  compute_log_det(E) - compute_log_det(T_mat)            # log d'un rapport = différence des logs
}

#' Wilks' Lambda
#' @param E p x p within-class SSCP matrix.
#' @param T_mat p x p total SSCP matrix.
#' @return Lambda, between 0 (well separated classes) and 1 (confounded classes).
compute_wilks_lambda <- function(E, T_mat) {
  exp(compute_log_wilks(E, T_mat))
}

#' Bartlett chi-square test of Wilks' Lambda
#' @param log_lambda logarithm of Wilks' Lambda, see compute_log_wilks().
#' @param n number of observations.
#' @param p number of explanatory variables.
#' @param K number of classes.
#' @return list(statistic, df, p_value).
bartlett_test <- function(log_lambda, n, p, K) {
  statistic <- -(n - 1 - (p + K) / 2) * log_lambda
  df <- p * (K - 1)
  list(statistic = statistic,
       df = df,
       p_value = stats::pchisq(statistic, df = df, lower.tail = FALSE))
}

#' Rao F test of Wilks' Lambda
#' @param log_lambda logarithm of Wilks' Lambda, see compute_log_wilks().
#' @param n number of observations.
#' @param p number of explanatory variables.
#' @param K number of classes.
#' @return list(statistic, df1, df2, p_value).
rao_test <- function(log_lambda, n, p, K) {
  A <- n - K - (p - K + 2) / 2
  denominator <- p^2 + (K - 1)^2 - 5
  B <- if (denominator > 0) sqrt((p^2 * (K - 1)^2 - 4) / denominator) else 1
  C <- (p * (K - 1) - 2) / 2
  df1 <- p * (K - 1)
  df2 <- A * B - C
  if (df2 <= 0) {                          # trop peu d'observations : test impossible
    return(list(statistic = NA_real_, df1 = df1, df2 = df2, p_value = NA_real_))
  }
  lambda_root <- exp(log_lambda / B)       # Lambda puissance 1/B
  statistic <- (1 - lambda_root) / lambda_root * df2 / df1
  list(statistic = statistic,
       df1 = df1,
       df2 = df2,
       p_value = stats::pf(statistic, df1, df2, lower.tail = FALSE))
}

#' Wilks' Lambda and significance tests in one table
#' @param X numeric matrix (n x p) of explanatory variables.
#' @param y factor of length n giving the classes.
#' @return data.frame with one row per statistic: Wilks' Lambda, Bartlett, Rao.
wilks_summary <- function(X, y) {
  n <- nrow(X); p <- ncol(X); K <- nlevels(y)
  G <- compute_barycenters(X, y)                         # ticket #3
  W <- compute_pooled_cov(X, y, G)                       # ticket #8
  log_lambda <- compute_log_wilks(compute_within_sscp(W, n, K), compute_total_sscp(X))
  bartlett <- bartlett_test(log_lambda, n, p, K)
  rao <- rao_test(log_lambda, n, p, K)
  data.frame(test = c("Wilks' Lambda", "Bartlett", "Rao"),
             statistic = c(exp(log_lambda), bartlett$statistic, rao$statistic),
             df1 = c(NA, bartlett$df, rao$df1),
             df2 = c(NA, NA, rao$df2),
             p_value = c(NA, bartlett$p_value, rao$p_value))
}

#' Plain-language interpretation of a significance test
#' @param p_value p-value of the test.
#' @param alpha significance level, 0.05 by default.
#' @return a sentence.
interpret_wilks_test <- function(p_value, alpha = 0.05) {
  if (is.na(p_value)) return("The test cannot be computed: not enough observations.")
  if (p_value < alpha) {
    "H0 rejected: the class means differ, the variables discriminate the classes."
  } else {
    "H0 not rejected: no evidence that the class means differ."
  }
}