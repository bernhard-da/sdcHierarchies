context("hier_import()")

# a row whose parent level is missing must fail loudly
test_that("hier_import() rejects rows without a parent one level above", {
  d <- data.frame(level = c("@", "@@@@", "@@@@"), name = c("T", "m", "f"))

  expect_error(hier_import(d, from = "df"), "No parent node")
  expect_error(
    hier_import(d, from = "df", keep_order = TRUE),
    "No parent node"
  )
})

# more root rows must not be silently truncated
test_that("hier_import() rejects more than one rootnode row", {
  d <- data.frame(level = c("@", "@"), name = c("a", "b"))

  expect_error(hier_import(d, from = "df"), "rootnode")

  # the first row must be the rootnode at all
  d2 <- data.frame(level = c("@@@", "@"), name = c("x", "T"))
  expect_error(hier_import(d2, from = "df"), "first row")
})

# imported trees must pass .is_valid() before they are returned
test_that("hier_import() rejects trees with non-unique leaves", {
  d <- data.frame(level = c("@", "@@", "@@"), name = c("T", "x", "x"))

  expect_error(hier_import(d, from = "df"), "non-unique leaf")
})

# the parent of a node is the last node one level above it
test_that("hier_import() attaches nodes to the last node one level above", {
  df <- data.frame(
    level = c("@", "@@", "@@"),
    name = c("T", "m", "f")
  )

  h <- hier_import(df, from = "df")

  expect_setequal(h$leaf, c("T", "m", "f"))
  expect_identical(h$root[h$leaf == "m"], "T")
  expect_identical(h$root[h$leaf == "f"], "T")

  # regardless of names: a third-level node after f hangs below f, not m
  df2 <- data.frame(
    level = c("@", "@@", "@@", "@@@"),
    name = c("T", "m", "f", "m2")
  )

  h2 <- hier_import(df2, from = "df")

  expect_identical(h2$root[h2$leaf == "m2"], "f")
})

# pin the real keep_order behaviour
test_that("hier_import() does not sort nodes alphabetically", {
  df <- data.frame(
    level = c("@", "@@", "@@", "@@"),
    name = c("T", "c", "a", "b")
  )

  h1 <- hier_import(df, from = "df")
  h2 <- hier_import(df, from = "df", keep_order = TRUE)

  expect_identical(h1$leaf, c("T", "c", "a", "b"))
  expect_identical(h2$leaf, c("T", "c", "a", "b"))
})

# importing must not modify the input object of the user
test_that("hier_import() does not modify the input data.table", {
  dt0 <- data.table::data.table(l1 = c("@", "@@"), n = c("T", "A"))

  h <- hier_import(dt0, from = "dt")

  expect_identical(names(dt0), c("l1", "n"))
  expect_setequal(h$leaf, c("T", "A"))
  expect_identical(h$root[h$leaf == "A"], "T")
})

# helper for hand-rolled shinyTree-style json rows
js_row <- function(id, parent, text = id) {
  paste0(
    '{"id":"',
    id,
    '","parent":"',
    parent,
    '","text":"',
    text,
    '","state":{"opened":true,"disabled":false,"selected":false}}'
  )
}

# a missing parent must fail and name the parent
test_that("hier_import(from = 'json') rejects dangling parents", {
  js <- paste0("[", js_row("x", "#"), ",", js_row("y", "ghost"), "]")
  attr(js, "totlev") <- "T"

  # the import must name the missing parent
  expect_error(hier_import(js, from = "json"), "ghost")
})

# the import is order independent
test_that("hier_import(from = 'json') accepts nodes in any order", {
  js <- paste0("[", js_row("y", "x"), ",", js_row("x", "#"), "]")
  attr(js, "totlev") <- "T"

  h <- hier_import(js, from = "json")

  expect_setequal(h$leaf, c("T", "x", "y"))
  expect_identical(h$root[h$leaf == "x"], "T")
  expect_identical(h$root[h$leaf == "y"], "x")
})

# every from format rejects a payload it was not given
test_that("hier_import() rejects payloads that do not match the from format", {
  # from = "dt" needs a data.table with exactly two columns of @ levels
  expect_error(
    hier_import(data.frame(l1 = "@", n = "T"), from = "dt"),
    "data.table"
  )
  expect_error(
    hier_import(
      data.table::data.table(a = "@", b = "T", c = "x"),
      from = "dt"
    ),
    "two columns"
  )
  expect_error(
    hier_import(
      data.table::data.table(l1 = c("@", "a"), n = c("T", "x")),
      from = "dt"
    ),
    "@"
  )

  # from = "argus", "code" and "sdc" need objects made by hier_convert()
  expect_error(
    hier_import(data.frame(l1 = "@", n = "T"), from = "argus"),
    "hier_convert"
  )
  expect_error(hier_import("hier_create()", from = "code"), "hier_convert")
  expect_error(hier_import(list(), from = "sdc"), "hier_convert")

  # from = "hrc" needs a file that can be read; a directory exists but
  # cannot be read line by line (readLines warns before it fails)
  expect_error(
    suppressWarnings(hier_import(tempdir(), from = "hrc")),
    "could not be read"
  )
})

# the generic arguments are validated before the format is dispatched
test_that("hier_import() validates its arguments before dispatching", {
  expect_error(
    hier_import("[]", from = "json", keep_order = "yes"),
    "keep_order"
  )
  expect_error(hier_import("[]", from = "xml"), "one of")
  expect_error(
    hier_import("[]", from = "json", root = c("a", "b")),
    "root"
  )
})
