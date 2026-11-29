test_that("la fonction get_confusion_matrix() fonctionne",{
  adl <- ADL$new()
  adl$fit(eaux_train[, -1], eaux_train$TYPE)
  y_pred <- adl$predict(eaux_test[,-1])
  y_test <- eaux_test$TYPE
  matrice <- get_confusion_matrix(y_pred, y_test)
  
  # Vérification de la structure
  expect_true(is.matrix(matrice) || is.table(matrice))
  expect_equal(nrow(matrice), length(adl$classes))
  expect_equal(ncol(matrice), length(adl$classes))
  
  # Les lignes et colonnes doivent correspondre aux classes du modèle
  expect_equal(rownames(matrice), adl$classes)
  expect_equal(colnames(matrice), adl$classes)
  
  # Toutes les observations de test doivent être prises en compte
  expect_equal(sum(matrice), length(y_test))
  
  # Les effectifs doivent être positifs ou nuls
  expect_true(all(matrice >= 0))
})

test_that("la matrice de confusion conserve les classes non prédites", {
  
  # Données fictives
  y_test <- factor(
    c("A", "A", "B", "B", "C", "C"),
    levels = c("A", "B", "C")
  )
  
  y_pred <- factor(
    c("A", "B", "B", "A", "A", "B"),
    levels = c("A", "B", "C")
  )
  
  conf_matrix <- get_confusion_matrix(y_pred, y_test)
  
  # Vérification de la structure
  expect_equal(dim(conf_matrix), c(3, 3))
  expect_equal(rownames(conf_matrix), c("A", "B", "C"))
  expect_equal(colnames(conf_matrix), c("A", "B", "C"))
  
  # Vérification des valeurs
  expected <- matrix(
    c(1, 1, 1,
      1, 1, 1,
      0, 0, 0),
    nrow = 3,
    dimnames = list(
      Actual = c("A", "B", "C"),
      Predicted = c("A", "B", "C")
    )
  )
  
  expect_equal(unclass(conf_matrix), expected)
  
  # La classe C n'a jamais été prédite
  expect_equal(sum(conf_matrix[, "C"]), 0)
  
  # Toutes les observations sont conservées
  expect_equal(sum(conf_matrix), length(y_test))
})

test_that("la fonction classification_report() fonctionne correctement",{
  adl <- ADL$new()
  adl$fit(eaux_train[, -1], eaux_train$TYPE)
  y_pred <- adl$predict(eaux_test[,-1])
  y_test <- eaux_test$TYPE
  matrice <- get_confusion_matrix(y_pred, y_test)
  report <- classification_report(matrice)
  # Vérification de la structure
  expect_equal(
    rownames(report),
    c(adl$classes, "accuracy", "macro avg", "weighted avg")
  )
  expect_named(
    report,
    c("precision", "recall", "f1_score", "support")
  )
  
  
  # Les métriques doivent être comprises entre 0 et 1
  # on ne prends pas en compte les supports ainsi que la ligne avec la somme des support et l'accuracy moyenne
  metrics <- c("precision", "recall", "f1_score")
  expect_true(all(as.matrix(report[1:3, metrics]) >= 0))
  expect_true(all(as.matrix(report[1:3, metrics]) <= 1))
  expect_true(all(as.matrix(report[5:6, metrics]) >= 0))
  expect_true(all(as.matrix(report[5:6, metrics]) <= 1))
  
  # Accuracy entre 0 et 1
  accuracy <- report["accuracy", "f1_score"]
  expect_true(accuracy >= 0 && accuracy <= 1)
  
  # Vérification des supports
  total_support <- sum(matrice)
  
  expect_equal(
    sum(report[adl$classes, "support"]),
    total_support
  )
  
  expect_equal(
    report["macro avg", "support"],
    total_support
  )
  
  expect_equal(
    report["weighted avg", "support"],
    total_support
  )
  
  
  # Vérification de l'accuracy
  expect_equal(
    accuracy,
    sum(diag(matrice)) / total_support,
    tolerance = 0.01
  )
  
  # Vérification du rappel pondéré
  expect_equal(
    report["weighted avg", "recall"],
    accuracy,
    tolerance = 0.01
  )
})
