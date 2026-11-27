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