# Barycentres (moyennes conditionnelles) des classes
# X : matrice numérique des variables explicatives
# y : facteur des classes
# Renvoie une matrice K x p (une ligne par classe)
compute_barycenters <- function(X, y) {
  classes <- levels(y)
  
  G <- do.call(rbind, lapply(classes, function(k) {
    colMeans(X[y == k, , drop = FALSE])
  }))
  
  rownames(G) <- classes
  G
}
# Effectifs et probabilités a priori des classes
# priors : NULL (proportions observées) ou un vecteur fourni par l'utilisateur
compute_priors <- function(y, priors = NULL) {
  n_k <- as.vector(table(y))
  names(n_k) <- levels(y)
  
  if (is.null(priors)) {
    pi_k <- n_k / sum(n_k)
  } else {
    if (!is.null(names(priors))) {
      priors <- priors[levels(y)]
    }
    if (length(priors) != nlevels(y) || anyNA(priors) ||
        any(priors <= 0) || abs(sum(priors) - 1) > 1e-8) {
      stop("'priors' must contain one positive value per class and sum to 1.")
    }
    pi_k <- as.vector(priors)
  }
  
  names(pi_k) <- levels(y)
  list(n_k = n_k, pi_k = pi_k)
}