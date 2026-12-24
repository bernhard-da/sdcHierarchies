context("hier_add()")

# missing values must fail at the input boundary
test_that("hier_add() rejects missing values in nodes", {
  h <- hier_create(root = "T", nodes = "A")

  expect_error(hier_add(h, root = "A", nodes = NA_character_))
  expect_error(hier_add(h, root = "A", nodes = c("x", NA)))
  # a missing root fails as well (via the existence check)
  expect_error(hier_add(h, root = NA_character_, nodes = "x"))
})

# the literal string "NA" is an ordinary node name
test_that("hier_add() accepts the string NA as a node name", {
  h <- hier_create(root = "T", nodes = "A")

  h2 <- hier_add(h, root = "A", nodes = "NA")

  expect_setequal(h2$leaf, c("T", "A", "NA"))
  expect_false(anyNA(h2$leaf))
  expect_false(anyNA(hier_codes(h2)))
})
