# Méthodes de sélection complémentaires (backward, stepwise) et contribution des variables
# Utilise les fonctions de adl_selection.R, adl_lambda.R, adl_stats.R et adl_coefficients.R

#' Check a significance level
#' @param alpha value to check.
#' @param name name of the argument, used in the error message.
#' @return invisible TRUE; an error if alpha is not a number strictly between 0 and 1.
check_alpha_value <- function(alpha, name) {
  if (!is.numeric(alpha) || length(alpha) != 1 || is.na(alpha) || alpha <= 0 || alpha >= 1) {
    stop("'", name, "' must be a number between 0 and 1.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Prepare the matrices shared by the selection methods
#' @param X numeric matrix (n x p) with column names.
#' @param y factor of length n giving the classes.
#' @return list(variables, n, K, T_all, E_all), computed once for all subsets of variables.
prepare_selection_data <- function(X, y) {
  checked <- check_selection_inputs(X, y, alpha = 0.5)   # alpha factice : seuls X et y sont vérifiés ici
  X <- checked$X
  y <- checked$y
  n <- nrow(X); K <- nlevels(y)
  G <- compute_barycenters(X, y)                         # ticket #3
  W <- compute_pooled_cov(X, y, G)                       # ticket #8
  list(variables = colnames(X), n = n, K = K,
       T_all = compute_total_sscp(X),                    # ticket #4
       E_all = compute_within_sscp(W, n, K))             # ticket #4
}

#' One row of the steps table of backward and stepwise selection
#' @param step step number.
#' @param action "enter" or "remove".
#' @param variable name of the variable concerned.
#' @param lambda Wilks' Lambda of the model after the step.
#' @param test list(statistic, df1, df2, p_value).
#' @return a one-row data.frame.
make_action_row <- function(step, action, variable, lambda, test) {
  data.frame(step = step, action = action, variable = variable, lambda = lambda,
             statistic = test$statistic, df1 = test$df1, df2 = test$df2,
             p_value = test$p_value, stringsAsFactors = FALSE)
}

#' Empty steps table (no step performed)
#' @return a zero-row data.frame with the columns of make_action_row().
empty_steps_table <- function() {
  make_action_row(integer(0), character(0), character(0), numeric(0),
                  list(statistic = numeric(0), df1 = numeric(0),
                       df2 = numeric(0), p_value = numeric(0)))
}

#' Partial F test of REMOVAL of each variable from a model
#' @param selected names of the variables of the model.
#' @param variables names of all the variables (order of the columns of E_all and T_all).
#' @param E_all p x p within-class SSCP matrix of all variables.
#' @param T_all p x p total SSCP matrix of all variables.
#' @param n number of observations.
#' @param K number of classes.
#' @return data.frame(variable, lambda_without, statistic, df1, df2, p_value), one row per variable.
compute_removal_tests <- function(selected, variables, E_all, T_all, n, K) {
  p <- length(selected)                                  # taille du modèle AVEC la variable
  lambda_full <- compute_subset_lambda(E_all, T_all, match(selected, variables))
  rows <- lapply(selected, function(v) {
    idx <- match(setdiff(selected, v), variables)        # modèle sans la variable v
    lambda_without <- if (length(idx) == 0) 1 else compute_subset_lambda(E_all, T_all, idx)
    test <- compute_partial_f(lambda_without, lambda_full, n, K, p)
    data.frame(variable = v, lambda_without = lambda_without,
               statistic = test$statistic, df1 = test$df1, df2 = test$df2,
               p_value = test$p_value, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

#' Contribution of each variable to a discriminant model
#'
#' For each variable, tests what is lost when it is removed from the model that
#' contains all the other ones (partial F test of Wilks' Lambda).
#' @param X numeric matrix (n x p) with column names.
#' @param y factor of length n giving the classes.
#' @param variables names of the variables of the model; all the columns of X by default.
#' @return data.frame(variable, lambda_without, statistic, df1, df2, p_value),
#'   sorted from the most useful variable (largest F) to the least useful one.
variable_contribution <- function(X, y, variables = NULL) {
  d <- prepare_selection_data(X, y)
  if (is.null(variables)) variables <- d$variables       # par défaut : toutes les variables
  if (length(variables) == 0 || !all(variables %in% d$variables)) {
    stop("'variables' must be column names of X.", call. = FALSE)
  }
  res <- compute_removal_tests(variables, d$variables, d$E_all, d$T_all, d$n, d$K)
  res <- res[order(res$statistic, decreasing = TRUE), , drop = FALSE]   # la plus utile en premier
  rownames(res) <- NULL
  res
}

#' Backward variable selection with the partial F test of Wilks' Lambda
#'
#' Starts with all the variables and removes, one at a time, the least useful one
#' while its p-value is not below \code{alpha_stay}.
#' @param X numeric matrix (n x p) with column names.
#' @param y factor of length n giving the classes.
#' @param alpha_stay significance level to keep a variable, 0.05 by default.
#' @return list(selected, lambda, steps): retained variables, final Wilks' Lambda,
#'   and one row per removal.
backward_selection <- function(X, y, alpha_stay = 0.05) {
  check_alpha_value(alpha_stay, "alpha_stay")
  d <- prepare_selection_data(X, y)
  selected <- d$variables                                # on part de toutes les variables
  lambda_current <- compute_subset_lambda(d$E_all, d$T_all, seq_along(selected))
  steps <- list()
  
  while (length(selected) > 0) {
    tests <- compute_removal_tests(selected, d$variables, d$E_all, d$T_all, d$n, d$K)
    worst <- which.max(tests$p_value)                    # variable la moins utile ; ignore les NA
    if (length(worst) == 0) {                            # aucun test possible
      if (length(steps) == 0) {
        stop("Backward selection needs the model with all the variables to be estimable ",
             "(n - K >= p, no collinear variable). Try forward_selection().", call. = FALSE)
      }
      break
    }
    if (tests$p_value[worst] < alpha_stay) break         # toutes les variables sont utiles : arrêt
    
    removed <- tests$variable[worst]
    lambda_current <- tests$lambda_without[worst]
    selected <- setdiff(selected, removed)
    steps[[length(steps) + 1]] <- make_action_row(
      length(steps) + 1, "remove", removed, lambda_current,
      list(statistic = tests$statistic[worst], df1 = tests$df1[worst],
           df2 = tests$df2[worst], p_value = tests$p_value[worst]))
  }
  
  steps_table <- if (length(steps) > 0) do.call(rbind, steps) else empty_steps_table()
  list(selected = selected, lambda = lambda_current, steps = steps_table)
}

#' Stepwise variable selection with the partial F test of Wilks' Lambda
#'
#' Forward selection where, after each entry, the variables already retained are
#' tested again and the least useful one is removed if its p-value is not below
#' \code{alpha_stay}.
#' @param X numeric matrix (n x p) with column names.
#' @param y factor of length n giving the classes.
#' @param alpha_enter significance level to enter a variable, 0.01 by default.
#' @param alpha_stay significance level to keep a variable, 0.05 by default
#'   (must not be smaller than \code{alpha_enter}).
#' @return list(selected, lambda, steps): retained variables, final Wilks' Lambda,
#'   and one row per entry or removal.
stepwise_selection <- function(X, y, alpha_enter = 0.01, alpha_stay = 0.05) {
  check_alpha_value(alpha_enter, "alpha_enter")
  check_alpha_value(alpha_stay, "alpha_stay")
  if (alpha_enter > alpha_stay) {                        # sinon une variable pourrait entrer et sortir sans fin
    stop("'alpha_enter' must not be greater than 'alpha_stay'.", call. = FALSE)
  }
  d <- prepare_selection_data(X, y)
  selected <- character(0)
  lambda_current <- 1
  steps <- list()
  max_actions <- 4 * length(d$variables)                 # garde-fou contre une boucle infinie
  
  repeat {
    changed <- FALSE
    
    # 1) tentative d'entrée de la meilleure variable restante
    best <- find_best_candidate(d$variables, selected, d$E_all, d$T_all)
    if (!is.null(best)) {
      test <- compute_partial_f(lambda_current, best$lambda, d$n, d$K,
                                p = length(selected) + 1)
      if (!is.na(test$p_value) && test$p_value < alpha_enter) {
        selected <- c(selected, best$variable)
        lambda_current <- best$lambda
        steps[[length(steps) + 1]] <- make_action_row(length(steps) + 1, "enter",
                                                      best$variable, lambda_current, test)
        changed <- TRUE
      }
    }
    
    # 2) tentative de sortie de la variable devenue la moins utile
    if (length(selected) >= 2) {
      tests <- compute_removal_tests(selected, d$variables, d$E_all, d$T_all, d$n, d$K)
      worst <- which.max(tests$p_value)
      if (length(worst) > 0 && tests$p_value[worst] >= alpha_stay) {
        removed <- tests$variable[worst]
        lambda_current <- tests$lambda_without[worst]
        selected <- setdiff(selected, removed)
        steps[[length(steps) + 1]] <- make_action_row(
          length(steps) + 1, "remove", removed, lambda_current,
          list(statistic = tests$statistic[worst], df1 = tests$df1[worst],
               df2 = tests$df2[worst], p_value = tests$p_value[worst]))
        changed <- TRUE
      }
    }
    
    if (!changed) break                                  # plus rien à ajouter ni à retirer
    if (length(steps) >= max_actions) {
      warning("Stepwise selection stopped after ", max_actions, " actions.", call. = FALSE)
      break
    }
  }
  
  steps_table <- if (length(steps) > 0) do.call(rbind, steps) else empty_steps_table()
  list(selected = selected, lambda = lambda_current, steps = steps_table)
}