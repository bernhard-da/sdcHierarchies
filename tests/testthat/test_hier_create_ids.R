context("hier_create_ids()")

h1 <- hier_create("Total", nodes = LETTERS[1:3])
h2 <- hier_create("Total", letters[1:2])

# the same column must not serve as two dimensions
test_that("hier_create_ids() rejects duplicated dimension names", {
  md <- data.table::data.table(T = c("B", "b"))

  expect_error(
    hier_create_ids(md, dims = list(T = h1, T = h2)),
    "uplicate"
  )

  # one hierarchy per dimension name keeps working
  md2 <- data.table::data.table(T = "B", U = "a")
  expect_identical(hier_create_ids(md2, dims = list(T = h1, U = h2)), 2L)
})

# every dimension must be a hierarchy
test_that("hier_create_ids() requires sdc_hierarchy objects in dims", {
  md <- data.table::data.table(T = "B")

  expect_error(
    hier_create_ids(md, dims = list(T = 5)),
    "sdc_hierarchy"
  )
  expect_error(
    hier_create_ids(md, dims = list(T = NULL)),
    "sdc_hierarchy"
  )
})

# an empty dims list must say so explicitly
test_that("hier_create_ids() reports empty dims explicitly", {
  md <- data.table::data.table(T = "B")

  expect_error(
    hier_create_ids(md, dims = list()),
    "at least one"
  )
})
