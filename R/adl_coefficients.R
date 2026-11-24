
# covariance intra-classes, contrôle de W, coefficients et constantes
# Ce fichier ne contient que des fonctions

#' Pooled within-class covariance matrix
#'
#' @param X numeric matrix (n x p) of explanatory variables.
#' @param y factor of length n giving the classes.
#' @param G matrix (K x p) of class barycenters, see compute_barycenters().
#' @return p x p matrix: pooled within-class covariance, divided by n - K.
compute_pooled_cov <- function(X, y, G) {
  n <- nrow(X)
  K <- nrow(G)
  X_centered <- X - G[as.integer(y), , drop = FALSE]   # écart de chaque individu au centre de sa classe
  crossprod(X_centered) / (n - K)
}

#' Check that a matrix is a valid covariance matrix
#'
#' @param W matrix to check.
#' @param p expected number of variables.
#' @return TRUE (invisibly) if W is p x p, symmetric and positive definite; an error otherwise.
check_cov_matrix <- function(W, p) {
  if (!all(dim(W) == c(p, p))) stop("W must be a p x p matrix.", call. = FALSE)
  if (!isSymmetric(W)) stop("W must be symmetric.", call. = FALSE)
  eigenvalues <- eigen(W, symmetric = TRUE, only.values = TRUE)$values
  if (any(eigenvalues <= 1e-10 * max(eigenvalues))) stop("W must be positive definite.", call. = FALSE)
  invisible(TRUE)
}

#' Classification coefficients and constants
#'
#' @param W pooled within-class covariance matrix (p x p).
#' @param G matrix (K x p) of class barycenters.
#' @param pi_k vector of prior probabilities (length K).
#' @return list with `coefficients` (p x K matrix) and `constants` (vector of length K).
compute_coefficients <- function(W, G, pi_k) {
  if (!all(is.finite(W))) stop("W contains missing or infinite values.", call. = FALSE)
  if (rcond(W) < 1e-12) {                               # W quasi non inversible : on refuse proprement
    stop("The pooled covariance matrix W is singular: collinear or constant variables, ",
         "or more variables than observations.", call. = FALSE)
  }
  coefficients <- solve(W, t(G))                        # W^-1 %*% barycentres (variables x classes)
  constants <- log(pi_k) - 0.5 * colSums(t(G) * coefficients)
  list(coefficients = coefficients, constants = constants)
}