# Fonction de calcul de de matrice de Covariance Totale biaisée en réutilisant compute_total_sscp(X)
compute_Vb <- function(X){
  Vb <- compute_total_sscp(X) / nrow(X)
  return(Vb)
}

# Fonction de calcul de la mtrice de covariance intra-classe biaisée en réutilisant compute_within_sscp()
compute_Wb <- function(X, y, W){
  Wb <- compute_within_sscp(W, nrow(X), nlevels(y)) / nrow(X)
  return(Wb)
}

# Fonction de calcul de la significativité des variables en recalculant lambda de Wilks après avoir rétiré les variables
get_variable_significance <- function(X, y, W, lambda) {
  
  n <- nrow(X)
  K <- nlevels(y)
  p <- ncol(X)
  
  Vb <- compute_Vb(X)
  Wb <- compute_Wb(X, y, W)
  
  results <- data.frame(
    variable = colnames(X),
    lambda_without = NA_real_,
    f_statistic = NA_real_,
    p_value = NA_real_
  )
  
  for (j in 1:p) {
    
    # Retirer la variable j
    Vb_reduced <- Vb[-j, -j, drop = FALSE]
    Wb_reduced <- Wb[-j, -j, drop = FALSE]
    
    # Lambda sans la variable j
    lambda_without <- exp(
      compute_log_wilks(Wb_reduced, Vb_reduced)
    )
    
    # Statistique de Fisher
    f_statistic <- (n - K - p + 1) / (K - 1) *
      (lambda_without / lambda - 1)
    
    # p-value
    p_value <- pf(
      f_statistic,
      df1 = K - 1,
      df2 = n - K - p + 1,
      lower.tail = FALSE
    )
    
    results$lambda_without[j] <- lambda_without
    results$f_statistic[j] <- f_statistic
    results$p_value[j] <- p_value
  }
  
  return(results)
}
