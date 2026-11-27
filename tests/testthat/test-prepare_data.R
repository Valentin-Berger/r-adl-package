test_that("encode_categorical ignores levels without observations", {
  X <- data.frame(col = factor(c("a", "b", "a"), levels = c("a", "b", "c")))
  enc <- encode_categorical(X, "col")
  
  expect_equal(names(enc$X), "col_b")
  expect_equal(enc$levels$col, c("a", "b"))
})

test_that("an empty first level does not become the reference", {
  X <- data.frame(col = factor(c("b", "c", "b"), levels = c("a", "b", "c")))
  enc <- encode_categorical(X, "col")
  
  expect_equal(enc$levels$col, c("b", "c"))
  expect_equal(enc$X$col_c, c(0, 1, 0))
})

test_that("fit works on a subset with an empty level (penguins without Torgersen)", {
  skip_if_not_installed("palmerpenguins")
  peng <- as.data.frame(palmerpenguins::penguins)
  sub <- peng[peng$island != "Torgersen", ]
  
  expect_warning(
    m <- ADL$new()$fit(sub[, -c(1, 8)], sub$species),
    "6 observation"
  )
  expect_true(m$fitted)
  expect_false("island_Torgersen" %in% rownames(m$coefficients))
})
test_that("split_xy separates the target from the explanatory variables", {
  res <- split_xy(eaux_train, "TYPE")
  
  expect_equal(dim(res$X), c(52, 8))
  expect_false("TYPE" %in% names(res$X))
  expect_s3_class(res$y, "factor")
  expect_equal(levels(res$y), c("KIRSCH", "MIRAB", "POIRE"))
})

test_that("split_xy converts the target to a factor and drops empty classes", {
  df <- data.frame(x = 1:4,
                   cl = factor(c("a", "b", "a", "b"), levels = c("a", "b", "c")))
  expect_equal(levels(split_xy(df, "cl")$y), c("a", "b"))
  
  df2 <- data.frame(x = 1:3, cl = c("u", "v", "u"))
  expect_s3_class(split_xy(df2, "cl")$y, "factor")
})

test_that("split_xy keeps X as a data frame with a single variable", {
  df <- data.frame(x = 1:4, cl = c("a", "b", "a", "b"))
  res <- split_xy(df, "cl")
  
  expect_s3_class(res$X, "data.frame")
  expect_equal(names(res$X), "x")
})

test_that("split_xy rejects a missing target or a single class", {
  expect_error(split_xy(eaux_train, "CLASSE"), "not found")
  
  df <- data.frame(x = 1:3, cl = c("a", "a", "a"))
  expect_error(split_xy(df, "cl"), "at least 2 classes")
})
test_that("detect_var_types classifies each supported type", {
  X <- data.frame(a = c(1.5, 2), b = 1:2, c = c("u", "v"),
                  d = factor(c("p", "q")), e = c(TRUE, FALSE))
  types <- detect_var_types(X)
  
  expect_equal(types$numeric, c("a", "b"))
  expect_equal(types$categorical, c("c", "d", "e"))
})

test_that("detect_var_types rejects unsupported types", {
  X <- data.frame(a = 1:2, d = Sys.Date() + 0:1)
  expect_error(detect_var_types(X), "Unsupported variable type for: d")
})

test_that("handle_missing removes incomplete rows and keeps X and y aligned", {
  X <- data.frame(a = c(1, NA, 3, 4), b = c("u", "v", NA, "v"))
  y <- factor(c("k", "k", "l", "l"))
  
  expect_warning(res <- handle_missing(X, y), "2 observation")
  expect_equal(res$n_removed, 2)
  expect_equal(res$X$a, c(1, 4))
  expect_equal(as.character(res$y), c("k", "l"))
})

test_that("handle_missing also removes rows with a missing class", {
  X <- data.frame(a = 1:3)
  y <- factor(c("k", NA, "l"))
  
  expect_warning(res <- handle_missing(X, y), "1 observation")
  expect_equal(res$X$a, c(1, 3))
})

test_that("handle_missing drops a class that loses all its observations", {
  X <- data.frame(a = c(1, 2, NA))
  y <- factor(c("k", "k", "l"))
  
  expect_warning(res <- handle_missing(X, y))
  expect_equal(levels(res$y), "k")
})

test_that("handle_missing leaves complete data unchanged and can fail", {
  X <- data.frame(a = 1:3)
  y <- factor(c("k", "l", "k"))
  
  expect_no_warning(res <- handle_missing(X, y))
  expect_equal(res$n_removed, 0)
  
  X_na <- data.frame(a = c(1, NA, 3))
  expect_error(handle_missing(X_na, y, na_action = "fail"), "missing values")
})
test_that("prepare_train requires 2 classes after removing missing values", {
  df <- data.frame(a = c(1, 2, NA, 4, 5), cl = c("k", "k", "l", "k", "k"))
  
  expect_error(suppressWarnings(prepare_train(df, "cl")), "At least 2 classes")
  expect_error(suppressWarnings(ADL$new()$fit(df["a"], df$cl)), "At least 2 classes")
})
test_that("encode_categorical creates K-1 indicators, first level as reference", {
  X <- data.frame(n = 1:4, col = c("b", "a", "c", "a"))
  enc <- encode_categorical(X, "col")
  
  expect_equal(names(enc$X), c("n", "col_b", "col_c"))
  expect_equal(enc$X$col_b, c(1, 0, 0, 0))
  expect_equal(enc$X$col_c, c(0, 0, 1, 0))
  expect_equal(enc$levels$col, c("a", "b", "c"))
})

test_that("encode_categorical uses the given levels (prediction mode)", {
  X <- data.frame(col = c("a", "a"))
  enc <- encode_categorical(X, "col", levels_list = list(col = c("a", "b", "c")))
  
  expect_equal(names(enc$X), c("col_b", "col_c"))
  expect_equal(enc$X$col_b, c(0, 0))
})

test_that("encode_categorical leaves data without categorical variables unchanged", {
  X <- data.frame(a = 1:3)
  expect_equal(encode_categorical(X, character(0))$X, X)
})

test_that("scale_numeric centers and scales numeric variables only", {
  X <- data.frame(a = c(2, 4, 6), d = c(0, 1, 0))
  sc <- scale_numeric(X, "a")
  
  expect_equal(sc$X$a, c(-1, 0, 1))
  expect_equal(sc$X$d, c(0, 1, 0))
  expect_equal(unname(sc$center), 4)
  expect_equal(unname(sc$scale), 2)
})

test_that("scale_numeric reuses the given center and scale (prediction mode)", {
  new <- data.frame(a = c(4, 8))
  sc <- scale_numeric(new, "a", center = c(a = 4), scale = c(a = 2))
  
  expect_equal(sc$X$a, c(0, 2))
})

test_that("scale_numeric rejects constant variables", {
  X <- data.frame(a = c(1, 2, 3), b = c(5, 5, 5))
  expect_error(scale_numeric(X, c("a", "b")), "cannot be standardized: b")
})
test_that("prepare_new returns the training columns in the training order", {
  tr <- prepare_train(eaux_train, "TYPE")
  new <- eaux_test[, rev(names(eaux_test))]
  Xn <- prepare_new(new, tr$prep)
  
  expect_true(is.matrix(Xn))
  expect_equal(colnames(Xn), colnames(tr$X))
  expect_equal(nrow(Xn), 50)
})

test_that("prepare_new reproduces the training matrix, standardization included", {
  tr <- prepare_train(eaux_train, "TYPE", standardize = TRUE)
  Xn <- prepare_new(eaux_train, tr$prep)
  
  expect_equal(unname(Xn), unname(tr$X))
})

test_that("prepare_new encodes categories with the training levels", {
  skip_if_not_installed("palmerpenguins")
  peng <- as.data.frame(palmerpenguins::penguins)
  tr <- suppressWarnings(prepare_train(peng[, -8], "species"))
  
  new <- peng[peng$island == "Dream" & !is.na(peng$sex), ][1:3, ]
  Xn <- prepare_new(new, tr$prep)
  
  expect_equal(colnames(Xn), colnames(tr$X))
  expect_equal(unname(Xn[, "island_Dream"]), c(1, 1, 1))
  expect_equal(unname(Xn[, "island_Torgersen"]), c(0, 0, 0))
})

test_that("prepare_new rejects incompatible new data", {
  tr <- prepare_train(eaux_train, "TYPE")
  
  expect_error(prepare_new(eaux_test[, -2], tr$prep), "in new data: MEOH")
  
  bad_type <- eaux_test
  bad_type$MEOH <- as.character(bad_type$MEOH)
  expect_error(prepare_new(bad_type, tr$prep), "should be numeric: MEOH")
  
  bad_na <- eaux_test
  bad_na$ACET[1] <- NA
  expect_error(prepare_new(bad_na, tr$prep), "missing values")
})

test_that("prepare_new rejects unknown levels", {
  skip_if_not_installed("palmerpenguins")
  peng <- as.data.frame(palmerpenguins::penguins)
  tr <- suppressWarnings(prepare_train(peng[, -8], "species"))
  
  new <- peng[1, ]
  new$island <- factor("Paris")
  expect_error(prepare_new(new, tr$prep), "Unknown level")
})