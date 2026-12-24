context("hier_rename()")

mk <- function() {
  h <- hier_create(root = "t", nodes = "a")
  hier_add(h, root = "a", nodes = "a1")
}

# missing values must fail at the input boundary
test_that("hier_rename() rejects missing values in the named vector", {
  h <- mk()

  # a missing new name used to rename the node to a real NA
  expect_error(hier_rename(h, nodes = c("a1" = NA_character_)))
  # a missing old name cannot be renamed
  expect_error(hier_rename(h, nodes = setNames("x", NA_character_)))
})

# the literal string "NA" is an ordinary new name
test_that("hier_rename() accepts the string NA as a new name", {
  h <- mk()

  h2 <- hier_rename(h, nodes = c("a1" = "NA"))

  expect_true("NA" %in% h2$leaf)
  expect_false(anyNA(h2$leaf))
  expect_false(anyNA(hier_codes(h2)))
})
