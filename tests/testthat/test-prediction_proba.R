# Initiation des coefficients et constantes
constants <- data.frame(-30.037843, -2.844955, -18.663308)

classes <- c("setosa", "versicolor", "virginica")
Sepal.Length <- c(5.156132, -1.121278, -4.034854)
Sepal.Width <- c(5.233692, -1.893392, -3.340300)
Petal.Length <-c(-29.519901, 7.642020, 21.877881)
Petal.Width <- c(-16.804740, 2.343844, 14.460897)

coefficients <- data.frame(Sepal.Length, Sepal.Width, Petal.Length, Petal.Width)
coefficients <- t(coefficients)

colnames(coefficients) <- classes
colnames(constants) <- classes

# données de test
data(iris)
X_test <- as.matrix(rbind(
  iris[1:9, 1:4]
))

y_test <- factor(
  c(
    rep("setosa", 9)
  ),
  levels = classes
)

# tests unitaires des 3 fonctions

test_that("compute_score retourne bien un. objet du bon type et de la bonne longueur", {
  scores <- compute_score(X_test, coefficients, constants)
  expect_type(scores, "double")
  expect_length(scores, 3*9)
})

test_that("compute_probas retourne bien un objet du bon type et de la bonne longueur",{
  scores <- compute_score(X_test, coefficients, constants)
  probas <- compute_probas(scores)
  expect_type(probas, "double")
  expect_length(probas, 3*9)
})

test_that("predict_class retourne bien un objet du bon type et de bonne longueur",{
  scores <- compute_score(X_test, coefficients, constants)
  class <- predict_class(scores, classes)
  expect_s3_class(class, "factor")
  expect_length(class, 9)
})

