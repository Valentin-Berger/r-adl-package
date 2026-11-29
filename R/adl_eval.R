get_confusion_matrix <- function(y_pred, y_test){
  classes <- union(levels(factor(y_test)), levels(factor(y_pred)))
  y_test <- factor(y_test, levels = classes)
  y_pred <- factor(y_pred, levels = classes)
  conf_matrix <- table(Actual = y_test, Predicted = y_pred)
  return(conf_matrix)
}

get_accuracy <- function(conf_matrix){
  accuracy <- sum(diag(conf_matrix))/sum(conf_matrix)
  return(accuracy)
}

get_error_rate <- function(conf_matrix){
  accuracy <- sum(diag(conf_matrix))/sum(conf_matrix)
  return(1 - accuracy)
}

classification_report <- function(conf_matrix){
  # Calcul des indicateurs par classes
  tp <- diag(conf_matrix)
  precision <- tp / colSums(conf_matrix)
  support <- rowSums(conf_matrix)
  recall <- tp / support
  f1_score <- (2 * precision * recall)/(precision + recall)
  
  # Gestion des cas de division apr 0
  precision[!is.finite(precision)] <- 0
  recall[!is.finite(recall)] <- 0
  f1_score[!is.finite(f1_score)] <- 0
  
  # Moyennes macro
  macro_avg <- c(
    precision = mean(precision),
    recall = mean(recall),
    f1_score = mean(f1_score),
    support = sum(support)
  )
  
  # Moyennes pondérées
  weighted_avg <- c(
    precision = stats::weighted.mean(precision, support),
    recall = stats::weighted.mean(recall, support),
    f1_score = stats::weighted.mean(f1_score, support),
    support = sum(support)
  )
  
  # Accuracy globale
  accuracy <- sum(tp) / sum(conf_matrix)
  
  # Nom des classes
  classes <- rownames(conf_matrix)
  
  # Création du rapport
  report <- rbind(
    data.frame(
      precision = precision,
      recall = recall,
      f1_score = f1_score,
      support = support
    ),
    data.frame(
      precision = NA,
      recall = NA,
      f1_score = accuracy,
      support = sum(support),
      row.names = "accuracy"
    ),
    as.data.frame(t(macro_avg)),
    as.data.frame(t(weighted_avg))
  )
  
  rownames(report)[(length(tp) + 2):(length(tp) + 3)] <-
    c("macro avg", "weighted avg")
  
  return(round(report, 2))
}
