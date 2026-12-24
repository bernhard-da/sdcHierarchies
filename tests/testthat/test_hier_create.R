context("hier_create()")

# missing values must fail at the input boundary
test_that("hier_create() rejects missing values in root and nodes", {
  expect_error(hier_create(root = NA_character_))
  expect_error(hier_create(root = "t", nodes = NA_character_))
  expect_error(hier_create(root = "t", nodes = c("a", NA)))
})

# the literal string "NA" is an ordinary node name
test_that("hier_create() accepts the string NA as a node name", {
  h <- hier_create(root = "t", nodes = c("NA", "a"))

  expect_setequal(h$leaf, c("t", "NA", "a"))
  expect_false(anyNA(h$leaf))
  expect_false(anyNA(hier_codes(h)))
  info <- hier_info(h)
  expect_type(info, "list")
  expect_false(anyNA(unlist(info)))
})

# root must be a scalar character
test_that("hier_create() requires a single character root", {
  expect_error(hier_create(root = c("a", "b")))
  expect_error(hier_create(root = 5))
  expect_error(hier_create(root = NULL))
  expect_error(hier_create(root = character(0)))
})

# .is_valid() guards all mutators
test_that(".is_valid() rejects trees without a single connected rootnode", {
  h <- hier_create(root = "t", nodes = "a")
  expect_true(.is_valid(h))

  orphan <- .add_class(
    rbind(h, data.table::data.table(root = "ghost", leaf = "x", level = 2L))
  )
  expect_error(.is_valid(orphan), "parent")

  two_roots <- .add_class(
    rbind(h, data.table::data.table(root = "z", leaf = "z", level = 1L))
  )
  expect_error(.is_valid(two_roots), "rootnode")
})
