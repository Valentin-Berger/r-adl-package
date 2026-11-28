# Calcule les scores des individus à partir des paramètres des fonctions de classement (calculés dans compute_coefficients)
compute_score <- function(X ,coefficients, constants){
  scores <- as.matrix(X) %*% coefficients
  scores <- sweep(scores, 2, as.numeric(constants), "+")
  return(scores)
}

# Calcule les probabilités à  partir des scores transformé par un softmax
compute_probas<- function(scores){
  # Limitation de la de la taille du score (peut produire des Nan si on dépasse 709.78)
  scores <- scores - apply(scores, 1, max)
  probas <- exp(scores)
  probas <- probas/rowSums(probas)
  return(probas)
}

# Retourne le nom de la classe prédite pour chaque individu en prenant le score maximum pour chaque individu
predict_class <- function(scores, classes){
  predicted <- apply(scores, 1, which.max)
  return(factor(classes[predicted], levels = classes))
}