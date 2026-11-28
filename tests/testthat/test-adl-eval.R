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
