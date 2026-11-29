test_that("constructor stores settings and checks them", {
  m <- ADL$new()
  expect_equal(m$standardize, FALSE)
  expect_equal(m$na_action, "omit")
  expect_false(m$fitted)
  
  expect_error(ADL$new(standardize = "yes"), "standardize")
  expect_error(ADL$new(na_action = "omitt"))
})

test_that("fit reproduces the book classification functions (DATA 2 TRAIN)", {
  m <- ADL$new()$fit(eaux_train[, -1], eaux_train$TYPE)
  
  expected <- cbind(
    KIRSCH = c(0.003428, 0.006390, -0.063681, -0.000883,
               0.023082, 0.037494, 0.001971, 0.066184),
    MIRAB  = c(0.029028, 0.016413, 0.405390, 0.071352,
               0.029763, -0.128942, -0.005413, -0.226424),
    POIRE  = c(0.033390, 0.007513, 0.318047, 0.114993,
               -0.008486, 0.061780, -0.008318, -0.130332)
  )
  rownames(expected) <- c("MEOH", "ACET", "BU1", "BU2",
                          "ISOP", "MEPR", "PRO1", "ACAL")
  
  expect_equal(round(m$coefficients, 6), expected)
  expect_equal(round(m$constants, 6),
               c(KIRSCH = -5.016453, MIRAB = -18.840685, POIRE = -24.764879))
})

test_that("model is not marked as fitted when fit fails", {
  Xd <- eaux_train[, -1]
  Xd$MEOH2 <- 2 * Xd$MEOH
  m <- ADL$new()
  
  expect_false(m$fitted)
  expect_error(m$fit(Xd, eaux_train$TYPE), "positive definite")
  expect_false(m$fitted)
})

test_that("fit checks that X and y have the same length", {
  expect_error(ADL$new()$fit(eaux_train[1:10, -1], eaux_train$TYPE),
               "same number of observations")
})

test_that("fit handles mixed data with missing values (penguins)", {
  skip_if_not_installed("palmerpenguins")
  peng <- as.data.frame(palmerpenguins::penguins)
  
  expect_warning(
    mp <- ADL$new()$fit(peng[, -c(1, 8)], peng$species),
    "11 observation"
  )
  expect_equal(mp$n_removed, 11)
  expect_equal(dim(mp$coefficients), c(7, 3))
  expect_equal(colnames(mp$coefficients), c("Adelie", "Chinstrap", "Gentoo"))
})

test_that("print and summary display the model", {
  expect_output(ADL$new()$print(), "not fitted")
  
  m <- ADL$new()$fit(eaux_train[, -1], eaux_train$TYPE)
  expect_output(print(m), "KIRSCH, MIRAB, POIRE")
  expect_output(m$summary(), "Classification functions")
})
test_that("standardization changes the coefficients but not the classification", {
  scores <- function(m, X) {
    Xn <- prepare_new(X, m$prep)
    sweep(Xn %*% m$coefficients, 2, m$constants, "+")
  }
  
  m_raw <- ADL$new()$fit(eaux_train[, -1], eaux_train$TYPE)
  m_std <- ADL$new(standardize = TRUE)$fit(eaux_train[, -1], eaux_train$TYPE)
  
  s_raw <- scores(m_raw, eaux_test)
  s_std <- scores(m_std, eaux_test)
  
  expect_false(isTRUE(all.equal(m_raw$coefficients, m_std$coefficients)))
  expect_equal(apply(s_raw, 1, which.max), apply(s_std, 1, which.max))
  expect_equal(s_raw - rowMeans(s_raw), s_std - rowMeans(s_std))
})

test_that("predict method is working correctly",{
  adl <- ADL$new()
  adl$fit(eaux_train[, -1], eaux_train$TYPE)
  y_pred <- adl$predict(eaux_test[,-1])
  expect_s3_class(y_pred, "factor")
})

test_that("predict_proba method is working correctly ", {
  adl <- ADL$new()
  adl$fit(eaux_train[, -1], eaux_train$TYPE)
  
  probas <- adl$predict_proba(eaux_test[, -1])
  
  expect_type(probas, "double")
  expect_true(is.matrix(probas))
})

test_that("predict requires a fitted model",{
  adl <- ADL$new()
  expect_error(
    adl$predict(eaux_test[, -1]),
    "model must be fitted"
  )
})

test_that("predict_proba requires a fitted model",{
  adl <- ADL$new()
  expect_error(
    adl$predict_proba(eaux_test[, -1]),
    "model must be fitted"
  )
})

test_that("evaluate_model requires a fitted model",{
  adl <- ADL$new()
  expect_error(
    adl$evaluate_model(eaux_test[, -1], eaux_test[,1]),
    "model must be fitted"
  )
})

test_that("evaluate_model() évalue correctement le modèle", {
  adl <- ADL$new()
  adl$fit(eaux_train[, -1], eaux_train$TYPE)
  
  results <- adl$evaluate_model(eaux_test[, -1], eaux_test$TYPE)
  
  # Vérification de la structure du résultat
  expect_type(results, "list")
  expect_named(results, c("confusion_matrix", "classification_report"))
  
  # Vérification des dimensions de la matrice
  expect_equal(
    dim(results$confusion_matrix),
    c(length(adl$classes), length(adl$classes))
  )
  
  # Toutes les observations de test doivent être prises en compte
  expect_equal(sum(results$confusion_matrix), nrow(eaux_test))
  
  # Vérification de la structure du rapport
  expect_named(
    results$classification_report,
    c("precision", "recall", "f1_score", "support")
  )
  expect_equal(
    rownames(results$classification_report),
    c(adl$classes, "accuracy", "macro avg", "weighted avg")
  )
})

test_that("evaluate_model() retourne les mêmes résultats que les fonctions individuelles", {
  adl <- ADL$new()
  adl$fit(eaux_train[, -1], eaux_train$TYPE)
  
  results <- adl$evaluate_model(eaux_test[, -1], eaux_test$TYPE)
  
  y_pred <- adl$predict(eaux_test[, -1])
  conf_matrix <- get_confusion_matrix(y_pred, eaux_test$TYPE)
  report <- classification_report(conf_matrix)
  
  expect_equal(results$confusion_matrix, conf_matrix)
  expect_equal(results$classification_report, report)
})

test_that("evaluate_model() fonctionne avec une sélection de variables", {
  adl <- ADL$new(selection = "forward")
  adl$fit(eaux_train[, -1], eaux_train$TYPE)
  
  results <- adl$evaluate_model(eaux_test[, -1], eaux_test$TYPE)
  
  expect_equal(sum(results$confusion_matrix), nrow(eaux_test))
  expect_equal(
    nrow(results$confusion_matrix),
    length(adl$classes)
  )
})

# Données eaux-de-vie séparées en X (variables) et y (classes) pour fit(X, y)
X_eau <- eaux_train[, setdiff(names(eaux_train), "TYPE")]
y_eau <- eaux_train$TYPE
X_test_eau <- eaux_test[, setdiff(names(eaux_test), "TYPE")]

test_that("ADL forward : garde MEOH, BU1, MEPR et prédit", {
  model <- ADL$new(selection = "forward", alpha = 0.01)
  model$fit(X_eau, y_eau)
  expect_setequal(model$selected_vars, c("MEOH", "BU1", "MEPR"))
  proba <- model$predict_proba(X_test_eau)
  expect_equal(unname(rowSums(proba)), rep(1, nrow(proba)))   # chaque ligne somme à 1
  expect_length(model$predict(X_test_eau), nrow(X_test_eau))
})

test_that("ADL sans sélection : garde les 8 variables", {
  model <- ADL$new(selection = "none")
  model$fit(X_eau, y_eau)
  expect_length(model$selected_vars, 8)
  expect_null(model$selection_steps)
})

test_that("ADL : aucune variable retenue -> erreur claire, modèle non entraîné", {
  set.seed(1)
  X_noise <- as.data.frame(matrix(rnorm(40 * 3), nrow = 40,
                                  dimnames = list(NULL, c("a", "b", "c"))))
  y_noise <- factor(rep(c("u", "v"), 20))
  model <- ADL$new(selection = "forward", alpha = 1e-10)
  expect_error(model$fit(X_noise, y_noise), "No variable selected")
  expect_false(model$fitted)
})

test_that("ADL backward et stepwise : même résultat que les fonctions de sélection", {
  res <- prepare_train(eaux_train, "TYPE")
  mb <- ADL$new(selection = "backward", alpha_stay = 0.05)
  mb$fit(X_eau, y_eau)
  expect_equal(mb$selected_vars,
               backward_selection(res$X, res$y, alpha_stay = 0.05)$selected)
  ms <- ADL$new(selection = "stepwise", alpha = 0.01, alpha_stay = 0.05)
  ms$fit(X_eau, y_eau)
  expect_equal(ms$selected_vars,
               stepwise_selection(res$X, res$y, 0.01, 0.05)$selected)
})

test_that("ADL : la contribution porte sur les variables retenues", {
  model <- ADL$new(selection = "forward", alpha = 0.01)
  model$fit(X_eau, y_eau)
  expect_setequal(model$contribution$variable, model$selected_vars)
})

test_that("ADL : réglages invalides refusés", {
  expect_error(ADL$new(selection = "inconnue"))
  expect_error(ADL$new(alpha = 2), "alpha")
  expect_error(ADL$new(alpha_stay = 2), "alpha_stay")
})

test_that("fit stores the Wilks Lambda and its tests (book values, DATA 2 TRAIN)", {
  m <- ADL$new()$fit(eaux_train[, -1], eaux_train$TYPE)
  
  expect_s3_class(m$wilks, "data.frame")
  expect_equal(m$wilks$test, c("Wilks' Lambda", "Bartlett", "Rao"))
  expect_equal(round(m$wilks$statistic, 4), c(0.0667, 123.1845, 15.0761))
  expect_equal(m$wilks$df1[2:3], c(16, 16))
  expect_equal(m$wilks$df2[3], 84)
})

test_that("Wilks Lambda is computed on the selected variables (forward)", {
  m <- ADL$new(selection = "forward")$fit(eaux_train[, -1], eaux_train$TYPE)
  
  expect_equal(round(m$wilks$statistic[1], 4), 0.1478)
  expect_equal(m$wilks$df1[2], 6)
})

test_that("Wilks Lambda does not depend on standardization", {
  m_raw <- ADL$new()$fit(eaux_train[, -1], eaux_train$TYPE)
  m_std <- ADL$new(standardize = TRUE)$fit(eaux_train[, -1], eaux_train$TYPE)
  
  expect_equal(m_raw$wilks$statistic, m_std$wilks$statistic)
})

test_that("summary displays the global significance", {
  m <- ADL$new()$fit(eaux_train[, -1], eaux_train$TYPE)
  
  expect_output(m$summary(), "Wilks' Lambda")
  expect_output(m$summary(), "H0 rejected")
})

test_that("an unfitted model has no Wilks table", {
  expect_null(ADL$new()$wilks)
})
