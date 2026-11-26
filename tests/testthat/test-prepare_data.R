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