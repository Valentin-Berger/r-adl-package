test_that("compute_priors reproduces the book (DATA 2 TRAIN)", {
  prep <- prepare_train(eaux_train, "TYPE")
  pr <- compute_priors(prep$y)
  
  expect_equal(pr$n_k, c(KIRSCH = 17, MIRAB = 15, POIRE = 20))
  expect_equal(unname(pr$pi_k), c(0.3269231, 0.2884615, 0.3846154),
               tolerance = 1e-6)
})

test_that("compute_priors rejects invalid priors", {
  prep <- prepare_train(eaux_train, "TYPE")
  expect_error(compute_priors(prep$y, priors = c(0.5, 0.5)), "priors")
})

test_that("compute_barycenters reproduces the book (DATA 2 TRAIN)", {
  prep <- prepare_train(eaux_train, "TYPE")
  G <- compute_barycenters(prep$X, prep$y)
  
  expected <- rbind(
    KIRSCH = c(371.6765, 203.0176,  1.20, 21.01765,  81.58824, 28.89412, 790.7706, 12.01176),
    MIRAB  = c(934.2000, 235.0667, 20.20, 13.56667,  90.93333, 29.40000, 195.2667, 12.35333),
    POIRE  = c(1084.350, 185.2500, 21.33, 49.38000, 118.05000, 50.00000, 317.4000, 14.49500)
  )
  colnames(expected) <- c("MEOH", "ACET", "BU1", "BU2", "ISOP", "MEPR", "PRO1", "ACAL")
  
  expect_equal(G, expected, tolerance = 1e-6)
})