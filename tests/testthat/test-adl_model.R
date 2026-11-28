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