load("data/eaux_train.rda")
test_that("significativité des variables fonctionne sur eaux-de-vie", {
  
  res_eaux <- prepare_train(eaux_train, "TYPE")
  
  X <- res_eaux$X
  y <- res_eaux$y
  
  G <- compute_barycenters(X, y)
  W <- compute_pooled_cov(X, y, G)

  lambda <- compute_wilks_lambda(
    compute_within_sscp(W, nrow(X), nlevels(y)),
    compute_total_sscp(X)
  )
  
  results <- get_variable_significance(X, y, W, lambda)
  
  # Vérification de la structure
  expect_s3_class(results, "data.frame")
  expect_equal(nrow(results), ncol(X))
  expect_named(
    results,
    c("variable", "lambda_without", "f_statistic", "p_value")
  )
  
  # Vérification des variables
  expect_equal(results$variable, colnames(X))
  
  # Vérification des résultats numériques
  expect_true(all(is.finite(results$lambda_without)))
  expect_true(all(is.finite(results$f_statistic)))
  expect_true(all(is.finite(results$p_value)))
  
  expect_true(all(results$lambda_without >= 0))
  expect_true(all(results$lambda_without <= 1))
  expect_true(all(results$p_value >= 0 & results$p_value <= 1))
})
