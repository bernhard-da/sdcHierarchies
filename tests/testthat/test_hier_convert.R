context("hier_convert(as = 'sdc')")

# a bogus code that has children of its own
test_that("children of a bogus internal code get valid codes", {
  h <- hier_create("d1", "d1_1")
  h <- hier_add(h, "d1_1", c("d1_1_1", "d1_1_2"))

  sdc <- hier_convert(h, as = "sdc")

  # the bogus code itself is not part of the codes, its children are
  expect_setequal(sdc$codes$orig, c("d1", "d1_1_1", "d1_1_2"))
  # every code is present, the children hang below d1
  expect_identical(sdc$codes$default, c("00", "01", "02"))
  # levels are those of the tree without the bogus code
  expect_identical(sdc$codes$level, c(1, 2, 2))
  expect_identical(sdc$structure, c(1, 1))
  # d1 remains the subtotal of both children
  expect_identical(names(sdc$dims[[1]]), c("d1", "d1_1_1", "d1_1_2"))
  expect_identical(as.character(sdc$dims[[1]]), c("00", "01", "02"))
  # the bogus information is unchanged
  expect_identical(sdc$bogus$bogus_codes, "d1_1")
  expect_identical(sdc$bogus$bogus_parents, "d1")
})

test_that("a chain of bogus codes above branching leaves collapses onto the rootnode", {
  h <- hier_create("Total", "A")
  h <- hier_add(h, "A", "B")
  h <- hier_add(h, "B", c("b1", "b2"))

  sdc <- hier_convert(h, as = "sdc")

  expect_setequal(sdc$codes$orig, c("Total", "b1", "b2"))
  expect_identical(sdc$codes$default, c("00", "01", "02"))
  expect_identical(sdc$codes$level, c(1, 2, 2))
  expect_identical(names(sdc$dims[[1]]), c("Total", "b1", "b2"))
  expect_identical(sdc$bogus$bogus_codes, c("A", "B"))
  expect_identical(sdc$bogus$bogus_parents, c("Total", "A"))
})

# a bogus code below a non-bogus ancestor: every bogus ancestor counts
test_that("levels shift for all bogus ancestors above a node", {
  # R -> m -> p (the single child of m, hence bogus) -> {P, K}, P -> {n12, n}
  h <- hier_create("R", nodes = c("m", "n16", "J"))
  h <- hier_add(h, "m", nodes = "p")
  h <- hier_add(h, "p", nodes = c("P", "K"))
  h <- hier_add(h, "P", nodes = c("n12", "n"))

  sdc <- hier_convert(h, as = "sdc")

  # p is removed, P and K hang below m (level 3), n12 and n below P (level 4)
  idx <- match(c("R", "m", "P", "n12", "n", "K", "n16", "J"), sdc$codes$orig)
  expect_identical(
    sdc$codes$default[idx],
    c("0000", "0100", "0110", "0111", "0112", "0120", "0200", "0300")
  )
  expect_identical(sdc$codes$level[idx], c(1, 2, 3, 4, 4, 3, 2, 2))
  expect_identical(sdc$structure, rep(1, 4))
})

test_that("no default code is NA when bogus codes are removed", {
  h1 <- hier_create("d1", "d1_1")
  h1 <- hier_add(h1, "d1_1", c("d1_1_1", "d1_1_2"))

  h2 <- hier_create("Total", "A")
  h2 <- hier_add(h2, "A", "B")
  h2 <- hier_add(h2, "B", c("b1", "b2"))

  # a bogus leaf below a branch
  h3 <- hier_create("Total", c("A", "B"))
  h3 <- hier_add(h3, "A", "a1")

  # two bogus chains side by side
  h4 <- hier_create("Total", c("A", "B"))
  h4 <- hier_add(h4, "A", "a1")
  h4 <- hier_add(h4, "a1", c("a11", "a12"))
  h4 <- hier_add(h4, "B", "b1")
  h4 <- hier_add(h4, "b1", "b11")

  for (h in list(h1, h2, h3, h4)) {
    sdc <- hier_convert(h, as = "sdc")
    expect_false(anyNA(sdc$codes$default))
    expect_setequal(
      sdc$codes$orig,
      setdiff(h$leaf, sdc$bogus$bogus_codes)
    )
  }
})

# the re-anchoring must not change trees whose bogus codes are leaves
test_that("round trip through the sdc format keeps a tree with a bogus leaf", {
  h <- hier_create("Total", c("A", "B"))
  h <- hier_add(h, "A", "a1")

  sdc <- hier_convert(h, as = "sdc")
  h2 <- hier_import(sdc, from = "sdc")

  expect_equal(.bogus_codes(h2)$bogus, "a1")
  expect_equal(hier_convert(h2, as = "df"), hier_convert(h, as = "df"))
})

test_that("the sdc round trip keeps the descendants below a re-anchored node", {
  # p is bogus and re-anchored to m; n12/n below P must survive
  h <- hier_create("R", nodes = c("m", "n16", "J"))
  h <- hier_add(h, "m", nodes = "p")
  h <- hier_add(h, "p", nodes = c("P", "K"))
  h <- hier_add(h, "P", nodes = c("n12", "n"))

  sdc <- hier_convert(h, as = "sdc")
  h2 <- hier_import(sdc, from = "sdc")

  # no node is lost; p returns as a plain sibling of P and K (accepted caveat)
  expect_setequal(h2$leaf, h$leaf)
})

# the wire format for ordinary names must not change
test_that("hier_convert(as = 'json') keeps the wire format for ordinary names", {
  h <- hier_create("Gesamt", nodes = c("A", "B"))
  h <- hier_add(h, "A", c("a1", "a2"))

  js <- hier_convert(h, as = "json")

  expect_identical(
    as.character(js),
    paste0(
      '[{"id":"A","parent":"#","text":"A","state":{"opened":true,',
      '"disabled":false,"selected":false}},{"id":"B","parent":"#","text":"B",',
      '"state":{"opened":true,"disabled":false,"selected":false}},',
      '{"id":"a1","parent":"A","text":"a1","state":{"opened":true,',
      '"disabled":false,"selected":false}},{"id":"a2","parent":"A","text":"a2",',
      '"state":{"opened":true,"disabled":false,"selected":false}}]'
    )
  )
  expect_identical(attributes(js)$totlev, "Gesamt")
})

# quotes, backslashes and control characters must be escaped
test_that("hier_convert(as = 'json') escapes codes safely", {
  h <- hier_create("root", nodes = c('a"b', "back\\slash", "ctrl\x01x"))

  js <- hier_convert(h, as = "json")

  # the export is now valid json and every code survives the round trip
  expect_equal(fromJSON(js)$id, c('a"b', "back\\slash", "ctrl\x01x"))
  rt <- hier_import(js, from = "json")
  expect_setequal(rt$leaf, c("root", 'a"b', "back\\slash", "ctrl\x01x"))
})

# the root row need not be the first row
test_that("hier_convert(as = 'json') selects the root row by content", {
  h <- hier_create("Gesamt", nodes = c("A", "B"))
  h <- hier_add(h, "A", c("a1", "a2"))
  # move the root row (root == leaf) to the end
  h2 <- h[c(nrow(h):2, 1), ]

  js <- hier_convert(h2, as = "json")

  expect_identical(attributes(js)$totlev, "Gesamt")
  tab <- fromJSON(js)
  expect_setequal(tab$id, c("A", "B", "a1", "a2"))
  expect_identical(tab$parent[tab$id == "a1"], "A")
})
