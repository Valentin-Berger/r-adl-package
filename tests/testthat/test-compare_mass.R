test_that("predictions and probabilities match MASS::lda (brandy data)", {
  skip_if_not_installed("MASS")
  m <- ADL$new()$fit(eaux_train[, -1], eaux_train$TYPE)
  ref <- MASS::lda(eaux_train[, -1], grouping = eaux_train$TYPE)
  pred_ref <- predict(ref, eaux_test[, -1])
  
  expect_equal(as.character(m$predict(eaux_test[, -1])),
               as.character(pred_ref$class))
  expect_equal(unname(m$predict_proba(eaux_test[, -1])),
               unname(pred_ref$posterior), tolerance = 1e-6)
})

test_that("equal priors give the same probabilities as MASS::lda", {
  skip_if_not_installed("MASS")
  pri <- c(1, 1, 1) / 3
  m <- ADL$new(priors = pri)$fit(eaux_train[, -1], eaux_train$TYPE)
  ref <- MASS::lda(eaux_train[, -1], grouping = eaux_train$TYPE, prior = pri)
  
  expect_equal(unname(m$predict_proba(eaux_test[, -1])),
               unname(predict(ref, eaux_test[, -1])$posterior),
               tolerance = 1e-6)
})

test_that("results match MASS::lda on penguins (4 measurements)", {
  skip_if_not_installed("MASS")
  skip_if_not_installed("palmerpenguins")
  peng <- as.data.frame(palmerpenguins::penguins)
  peng <- peng[stats::complete.cases(peng[, 3:6]), ]
  X <- peng[, 3:6]
  y <- peng$species
  
  m <- ADL$new()$fit(X, y)
  ref <- MASS::lda(X, grouping = y)
  
  expect_equal(as.character(m$predict(X)), as.character(predict(ref, X)$class))
  expect_equal(unname(m$predict_proba(X)), unname(predict(ref, X)$posterior),
               tolerance = 1e-6)
})