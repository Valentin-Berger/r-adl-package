# Sélection de variables par méthode forward (F partiel du Lambda de Wilks)
# Utilise les fonctions des fichiers: (adl_stats.R), (adl_lambda.R) et (adl_coefficients.R)

#' Check the arguments of the variable selection
#' @param X numeric matrix (n x p) with column names.
#' @param y factor of length n giving the classes.
#' @param alpha significance level, strictly between 0 and 1.
#' @return list(X, y) with X as a matrix and y as a factor without unused levels.
check_selection_inputs <- function(X, y, alpha) {
  X <- as.matrix(X)
  y <- droplevels(as.factor(y))                      # on retire les classes sans individu
  
  if (is.null(colnames(X))) stop("X must have column names.", call. = FALSE)
  if (length(y) != nrow(X)) {
    stop("X and y must have the same number of observations.", call. = FALSE)
  }
  if (nlevels(y) < 2) stop("y must have at least 2 classes.", call. = FALSE)
  if (!is.numeric(alpha) || length(alpha) != 1 || is.na(alpha) || alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be a number between 0 and 1.", call. = FALSE)
  }
  if (!all(is.finite(X))) stop("X contains missing or infinite values.", call. = FALSE)
  
  list(X = X, y = y)
}

#' Wilks' Lambda of a subset of variables
#' @param E_all p x p within-class SSCP matrix of all variables.
#' @param T_all p x p total SSCP matrix of all variables.
#' @param idx column positions of the variables to keep.
#' @return Lambda, or NA if the subset is singular (constant or collinear variables).
compute_subset_lambda <- function(E_all, T_all, idx) {
  tryCatch(
    compute_wilks_lambda(E_all[idx, idx, drop = FALSE], T_all[idx, idx, drop = FALSE]),
    error = function(e) NA_real_                     # variable inutilisable : on l'écarte sans planter
  )
}

#' Partial F test for adding one variable
#' @param lambda_without Wilks' Lambda of the model without the candidate (1 if no variable).
#' @param lambda_with Wilks' Lambda of the model with the candidate.
#' @param n number of observations.
#' @param K number of classes.
#' @param p number of variables in the model WITH the candidate.
#' @return list(statistic, df1, df2, p_value); NA if there are too few observations.
compute_partial_f <- function(lambda_without, lambda_with, n, K, p) {
  df1 <- K - 1
  df2 <- n - K - p + 1
  if (df2 <= 0) {                                    # trop peu d'observations : test impossible
    return(list(statistic = NA_real_, df1 = df1, df2 = df2, p_value = NA_real_))
  }
  statistic <- df2 / df1 * (lambda_without / lambda_with - 1)   # formule du livre
  list(statistic = statistic,
       df1 = df1,
       df2 = df2,
       p_value = stats::pf(statistic, df1, df2, lower.tail = FALSE))
}

#' Find the best variable to add to the current selection
#' @param variables names of all the variables.
#' @param selected names of the variables already retained.
#' @param E_all p x p within-class SSCP matrix of all variables.
#' @param T_all p x p total SSCP matrix of all variables.
#' @return list(variable, lambda) for the candidate with the smallest Lambda,
#'   or NULL if no candidate can be added.
find_best_candidate <- function(variables, selected, E_all, T_all) {
  candidates <- setdiff(variables, selected)         # variables pas encore retenues
  if (length(candidates) == 0) return(NULL)
  
  lambdas <- vapply(candidates, function(v) {        # Lambda obtenu en ajoutant chaque candidat
    compute_subset_lambda(E_all, T_all, match(c(selected, v), variables))
  }, numeric(1))
  if (all(is.na(lambdas))) return(NULL)
  
  best <- which.min(lambdas)                         # plus petit Lambda = plus grand F
  list(variable = candidates[best], lambda = lambdas[[best]])
}

#' One row of the selection steps table
#' @param step step number.
#' @param variable name of the variable entered at this step.
#' @param lambda Wilks' Lambda after entering the variable.
#' @param test result of compute_partial_f().
#' @return a one-row data.frame.
make_step_row <- function(step, variable, lambda, test) {
  data.frame(step = step, variable = variable, lambda = lambda,
             statistic = test$statistic, df1 = test$df1, df2 = test$df2,
             p_value = test$p_value)
}

#' Forward variable selection with the partial F test of Wilks' Lambda
#' @param X numeric matrix (n x p) with column names.
#' @param y factor of length n giving the classes.
#' @param alpha significance level to enter a variable, 0.01 by default.
#' @return list(selected, lambda, steps): retained variables in order of entry,
#'   final Wilks' Lambda, and one row per step.
forward_selection <- function(X, y, alpha = 0.01) {
  checked <- check_selection_inputs(X, y, alpha)
  X <- checked$X
  y <- checked$y
  n <- nrow(X); K <- nlevels(y)
  
  # Matrices calculées une seule fois, puis réutilisées pour chaque sous-ensemble
  G <- compute_barycenters(X, y)                     # ticket #3
  W <- compute_pooled_cov(X, y, G)                   # ticket #8
  T_all <- compute_total_sscp(X)                     # ticket #4
  E_all <- compute_within_sscp(W, n, K)              # ticket #4
  
  selected <- character(0)                           # variables retenues, dans l'ordre d'entrée
  lambda_current <- 1                                # sans variable, Lambda = 1
  steps <- list()
  
  repeat {
    best <- find_best_candidate(colnames(X), selected, E_all, T_all)
    if (is.null(best)) break                         # plus aucun candidat utilisable
    
    test <- compute_partial_f(lambda_current, best$lambda, n, K,
                              p = length(selected) + 1)
    if (is.na(test$p_value) || test$p_value >= alpha) break   # la variable n'apporte rien : arrêt
    
    selected <- c(selected, best$variable)
    lambda_current <- best$lambda
    steps[[length(steps) + 1]] <- make_step_row(length(selected), best$variable,
                                                lambda_current, test)
  }
  
  steps_table <- if (length(steps) > 0) {
    do.call(rbind, steps)
  } else {                                           # aucune variable retenue : tableau vide
    make_step_row(integer(0), character(0), numeric(0),
                  list(statistic = numeric(0), df1 = numeric(0),
                       df2 = numeric(0), p_value = numeric(0)))
  }
  list(selected = selected, lambda = lambda_current, steps = steps_table)
}