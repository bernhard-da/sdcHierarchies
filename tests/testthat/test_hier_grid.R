context("hier_grid")

h1 <- hier_create("Total", nodes = LETTERS[1:3])
h1 <- hier_add(h1, root = "A", node = "a1")
h1 <- hier_add(h1, root = "a1", node = "aa1")

h2 <- hier_create("Total", letters[1:5])
h2 <- hier_add(h2, root = "b", node = "b1")
h2 <- hier_add(h2, root = "d", node = "d1")

# check inputs
expect_error(hier_grid())
expect_error(hier_grid(h1, h2, add_dups = 5))
expect_error(hier_grid(h1, h2, add_levs = 5))
expect_error(hier_grid(h1, 5, add_levs = TRUE))


# with all codes, also "bogus" codes
r1 <- hier_grid(h1, h2)
expect_identical(nrow(r1), 48L)
expect_identical(ncol(r1), 4L)
expect_identical(r1[.N, v1], "C")

# only the required codes to build the complete hierarchy (no bogus codes)
r2 <- hier_grid(h1, h2, add_dups = FALSE)
expect_identical(nrow(r2), 24L)
expect_identical(ncol(r2), 4L)
expect_identical(r2[.N, v1], "C")

# also contain columns specifying the hierarchy level
r3 <- hier_grid(h1, h2, add_dups = FALSE, add_levs = TRUE)
expect_identical(nrow(r3), 24L)
expect_identical(ncol(r3), 6L)
expect_identical(r3[.N, v2], "e")
expect_identical(r3[.N, levs_v1], 2L)
expect_identical(r3[.N, levs_v2], 2L)

# check default codes
r4 <- hier_grid(
  h1,
  h2,
  add_dups = FALSE,
  add_levs = TRUE,
  add_default_codes = TRUE
)
expect_identical(nrow(r4), 24L)
expect_identical(ncol(r4), 8L)
expect_identical(r4[1, v1], "Total")
expect_identical(r4[1, v2], "Total")
expect_identical(r4[1, levs_v1], 1L)
expect_identical(r4[1, levs_v2], 1L)
expect_identical(r4[1, default_v1], "00")
expect_identical(r4[1, default_v2], "00")
expect_identical(r4[.N, v1], "C")
expect_identical(r4[.N, v2], "e")
expect_identical(r4[.N, levs_v1], 2L)
expect_identical(r4[.N, levs_v2], 2L)
expect_identical(r4[.N, default_v1], "03")
expect_identical(r4[.N, default_v2], "05")

test_that("hier_grid contributing cells and leaf_ids work correctly", {
  # r5: Full grid with contributing cells
  r5 <- hier_grid(h1, h2, add_contributing_cells = TRUE)

  # Check structure
  expect_true("leaf_id" %in% names(r5))
  expect_true("contributing_leaf_ids" %in% names(r5))

  # Check "Total_Total" cell
  total_cell <- r5[v1 == "Total" & v2 == "Total"]
  expect_true(is.na(total_cell$leaf_id))
  expect_identical(length(total_cell$contributing_leaf_ids[[1]]), 15L)
  expect_identical(sort(total_cell$contributing_leaf_ids[[1]]), 1:15)

  # Check a specific terminal leaf cell (aa1 is a leaf, a is a leaf)
  leaf_cell <- r5[v1 == "aa1" & v2 == "a"]
  expect_false(is.na(leaf_cell$leaf_id))
  expect_identical(leaf_cell$leaf_id, leaf_cell$contributing_leaf_ids[[1]])

  # Check bogus filtering impact on leaf_id
  # In r2 (add_dups = FALSE), a1 and aa1 are gone, A remains.
  r2_ext <- hier_grid(h1, h2, add_dups = FALSE, add_contributing_cells = TRUE)

  # the chain row A_a stands in for the leaf aa1
  chain_row <- r2_ext[v1 == "A" & v2 == "a"]
  expect_identical(chain_row$leaf_id, 3L)
  expect_identical(chain_row$contributing_leaf_ids[[1]], 3L)

  # Total_Total should still have 15 contributing leaves
  # even if bogus codes are removed from grid
  expect_identical(
    length(r2_ext[v1 == "Total" & v2 == "Total"]$contributing_leaf_ids[[1]]),
    15L
  )

  # the ids within a cell are not sorted: they follow the leaves in the order of
  # the breadth-first search below each code, expanded such that the leaves of
  # the first dimension vary the fastest
  expect_identical(
    r5[v1 == "Total" & v2 == "Total", contributing_leaf_ids[[1]]],
    c(1:3, 7:9, 13:15, 4:6, 10:12)
  )
  expect_identical(
    r2_ext[v1 == "A" & v2 == "Total", contributing_leaf_ids[[1]]],
    c(3L, 9L, 15L, 6L, 12L)
  )
  # a cell whose code is a bogus chain holds the one leaf it stands for
  expect_identical(r5[v1 == "A" & v2 == "b", contributing_leaf_ids[[1]]], 6L)
  # and the cell of two terminal codes is that terminal leaf
  expect_identical(
    r2_ext[v1 == "C" & v2 == "e", contributing_leaf_ids[[1]]],
    14L
  )

  # everything the column holds, as an aggregate over both grids
  expect_identical(sum(lengths(r5$contributing_leaf_ids)), 96L)
  expect_identical(sum(unlist(r5$contributing_leaf_ids)), 792L)
  expect_identical(sum(lengths(r2_ext$contributing_leaf_ids)), 60L)
  expect_identical(sum(unlist(r2_ext$contributing_leaf_ids)), 480L)
})

test_that("hier_create_ids matches grid logic", {
  # Microdata
  micro <- data.table(
    V1 = c("aa1", "B", "C"),
    V2 = c("a", "b1", "c")
  )

  ids <- hier_create_ids(micro, list("V1" = h1, "V2" = h2))
  expect_identical(ids, c(3L, 4L, 8L))

  # Verify these IDs exist in the grid's contributing list for Total
  r_final <- hier_grid(h1, h2, add_contributing_cells = TRUE)
  total_contribs <- r_final[
    v1 == "Total" & v2 == "Total",
    contributing_leaf_ids[[1]]
  ]
  expect_true(all(ids %in% total_contribs))
})

test_that("hier_grid(add_dups = FALSE) drops the bogus codes of hier_info()", {
  h <- hier_create("A", c("a1", "a2"))
  h <- hier_add(h, "a1", "a10")

  expect_setequal(hier_grid(h, add_dups = FALSE)$v1, c("A", "a1", "a2"))
})

test_that("a stand-in code carries the leaf id of the leaf it replaces", {
  h <- hier_create("A", c("a1", "a2"))
  h <- hier_add(h, "a1", "a10")

  grid <- hier_grid(h, add_dups = FALSE, add_contributing_cells = TRUE)
  # a10 is dropped, a1 stands in for it; a2 is a terminal leaf on its own
  expect_identical(grid[v1 == "a1", leaf_id], 1L)
  expect_identical(grid[v1 == "a2", leaf_id], 2L)
  # every contributing id resolves to a row of the grid
  expect_setequal(
    unique(unlist(grid$contributing_leaf_ids)),
    grid$leaf_id[!is.na(grid$leaf_id)]
  )
})

test_that("stand-ins work for chains of several dropped levels", {
  h <- hier_create("A", c("a1", "a2"))
  h <- hier_add(h, "a1", "b1")
  h <- hier_add(h, "b1", "c1")

  grid <- hier_grid(h, add_dups = FALSE, add_contributing_cells = TRUE)
  # b1/c1 dropped, a1 stands in for c1
  expect_setequal(grid$v1, c("A", "a1", "a2"))
  expect_identical(grid[v1 == "a1", leaf_id], 2L)
  expect_identical(grid[v1 == "a2", leaf_id], 1L)
  expect_setequal(
    unique(unlist(grid$contributing_leaf_ids)),
    grid$leaf_id[!is.na(grid$leaf_id)]
  )
})

test_that("the rootnode stands in for the single leaf of a pure chain", {
  h <- hier_create("Total", "A")
  h <- hier_add(h, "A", "B")

  for (dr in c("bogus", "parents")) {
    grid <- hier_grid(
      h,
      add_dups = FALSE,
      drop = dr,
      add_contributing_cells = TRUE
    )
    # the whole chain A -> B collapses into the rootnode
    expect_setequal(grid$v1, "Total")
    # the rootnode carries the leaf id of B, the only leaf below it
    expect_identical(grid$leaf_id, 1L)
    expect_identical(grid$contributing_leaf_ids[[1]], 1L)
  }
})

test_that("every contributing id of an add_dups = FALSE grid has a row", {
  trees <- list(
    hier_add(hier_create("A", c("a1", "a2")), "a1", "a10"),
    hier_add(hier_create("Total", nodes = "A"), "A", c("a1", "a2")),
    hier_create("Total", nodes = LETTERS[1:3])
  )

  for (h in trees) {
    for (dr in c("bogus", "parents")) {
      grid <- hier_grid(
        h,
        add_dups = FALSE,
        drop = dr,
        add_contributing_cells = TRUE
      )
      expect_setequal(
        unique(unlist(grid$contributing_leaf_ids)),
        grid$leaf_id[!is.na(grid$leaf_id)]
      )
    }
  }
})

test_that("hier_grid(add_dups = FALSE, drop = 'parents') keeps the most granular leaves", {
  h <- hier_create("A", c("a1", "a2"))
  h <- hier_add(h, "a1", "a10")

  expect_setequal(
    hier_grid(h, add_dups = FALSE, drop = "parents")$v1,
    c("A", "a10", "a2")
  )
})

test_that("the rootnode is never removed, also if it has a single child", {
  h <- hier_create("Total", nodes = "A")
  h <- hier_add(h, "A", c("a1", "a2"))

  expect_setequal(hier_grid(h, add_dups = FALSE)$v1, c("Total", "a1", "a2"))
  expect_setequal(
    hier_grid(h, add_dups = FALSE, drop = "parents")$v1,
    c("Total", "a1", "a2")
  )
})

test_that("drop = 'parents' collapses single-child chains below the root", {
  h <- hier_create("Total", nodes = "A")
  h <- hier_add(h, "A", "B")
  h <- hier_add(h, "B", c("b1", "b2"))

  expect_setequal(
    hier_grid(h, add_dups = FALSE, drop = "parents")$v1,
    c("Total", "b1", "b2")
  )
})

test_that("the codes of the grid match hier_info() and hier_convert(as = 'sdc')", {
  h_chain <- hier_create("Total", nodes = LETTERS[1:3])
  h_chain <- hier_add(h_chain, "A", "a1")
  h_chain <- hier_add(h_chain, "a1", "aa1")

  trees <- list(
    hier_add(hier_create("A", c("a1", "a2")), "a1", "a10"),
    hier_add(hier_create("Total", nodes = "A"), "A", c("a1", "a2")),
    h_chain
  )

  for (h in trees) {
    info <- hier_info(h)
    bogus <- names(info)[vapply(info, function(x) x$is_bogus, logical(1))]
    grid <- hier_grid(
      h,
      add_dups = FALSE,
      add_default_codes = TRUE,
      add_levs = TRUE
    )
    sdc_codes <- hier_convert(h, as = "sdc")$codes
    expect_setequal(grid$v1, setdiff(h$leaf, bogus))
    expect_setequal(grid$v1, sdc_codes$orig)
    # codes and levels refer to the tree without the dropped codes
    idx <- match(sdc_codes$orig, grid$v1)
    expect_identical(grid$default_v1[idx], sdc_codes$default)
    expect_identical(grid$levs_v1[idx], as.integer(sdc_codes$level))
  }
})

test_that("the default codes of the grid number the tree without the bogus codes", {
  # a10 is the only child of a1, so it is bogus
  h <- hier_create("A", nodes = paste0("a", 1:2))
  h <- hier_add(h, "a1", nodes = "a10")

  grid <- hier_grid(
    h,
    add_dups = FALSE,
    add_default_codes = TRUE,
    add_levs = TRUE
  )
  sdc_codes <- hier_convert(h, as = "sdc")$codes

  expect_identical(grid$default_v1, c("00", "01", "02"))
  expect_identical(grid$levs_v1, c(1L, 2L, 2L))
  idx <- match(sdc_codes$orig, grid$v1)
  expect_identical(grid$default_v1[idx], sdc_codes$default)
  expect_identical(grid$levs_v1[idx], as.integer(sdc_codes$level))

  # in two dimensions the cell_id matches sdcTable's str_id
  g2 <- hier_grid(h, h, add_dups = FALSE, add_default_codes = TRUE)
  expect_identical(g2[v1 == "a1" & v2 == "a1", cell_id], "0101")
})

test_that("codes below a removed bogus internal code are renumbered", {
  # the grid used to give the surviving codes level 3
  h <- hier_create("d1", "d1_1")
  h <- hier_add(h, "d1_1", c("d1_1_1", "d1_1_2"))

  grid <- hier_grid(
    h,
    add_dups = FALSE,
    add_default_codes = TRUE,
    add_levs = TRUE
  )
  sdc_codes <- hier_convert(h, as = "sdc")$codes

  expect_identical(grid$default_v1, c("00", "01", "02"))
  expect_identical(grid$levs_v1, c(1L, 2L, 2L))
  idx <- match(sdc_codes$orig, grid$v1)
  expect_identical(grid$default_v1[idx], sdc_codes$default)
  expect_identical(grid$levs_v1[idx], as.integer(sdc_codes$level))
})

test_that("descendants below a re-anchored node are numbered on the collapsed tree", {
  # p is removed; n12/n used to keep their pre-drop level
  h <- hier_create("R", nodes = c("m", "n16", "J"))
  h <- hier_add(h, "m", nodes = "p")
  h <- hier_add(h, "p", nodes = c("P", "K"))
  h <- hier_add(h, "P", nodes = c("n12", "n"))

  grid <- hier_grid(
    h,
    add_dups = FALSE,
    add_default_codes = TRUE,
    add_levs = TRUE
  )
  idx <- match(c("R", "m", "P", "n12", "n", "K", "n16", "J"), grid$v1)

  expect_identical(
    grid$default_v1[idx],
    c("0000", "0100", "0110", "0111", "0112", "0120", "0200", "0300")
  )
  expect_identical(grid$levs_v1[idx], c(1L, 2L, 3L, 4L, 4L, 3L, 2L, 2L))

  # the grid stays aligned with hier_convert(as = "sdc")
  sdc_codes <- hier_convert(h, as = "sdc")$codes
  idx <- match(sdc_codes$orig, grid$v1)
  expect_identical(grid$default_v1[idx], sdc_codes$default)
  expect_identical(grid$levs_v1[idx], as.integer(sdc_codes$level))
})

test_that("a chain that collapses to the rootnode numbers on the rootnode alone", {
  # A and a1 are both bogus
  h <- hier_create("Total")
  h <- hier_add(h, "Total", "A")
  h <- hier_add(h, "A", "a1")

  grid <- hier_grid(
    h,
    add_dups = FALSE,
    add_default_codes = TRUE,
    add_levs = TRUE
  )
  sdc_codes <- hier_convert(h, as = "sdc")$codes

  expect_identical(grid$v1, "Total")
  expect_identical(grid$default_v1, "0")
  expect_identical(grid$levs_v1, 1L)
  expect_identical(grid$default_v1, sdc_codes$default)
})

test_that("hier_grid leaves trees without bogus codes untouched", {
  # no bogus codes: the numbering must not change
  h <- hier_create("T", nodes = c("x", "y"))
  h <- hier_add(h, "x", nodes = c("x1", "x2"))

  grid <- hier_grid(
    h,
    add_dups = FALSE,
    add_default_codes = TRUE,
    add_levs = TRUE
  )
  expect_identical(grid$default_v1, c("000", "010", "011", "012", "020"))
  expect_identical(grid$levs_v1, c(1L, 2L, 3L, 3L, 2L))
  sdc_codes <- hier_convert(h, as = "sdc")$codes
  idx <- match(sdc_codes$orig, grid$v1)
  expect_identical(grid$default_v1[idx], sdc_codes$default)
})

test_that("drop = 'parents' keeps numbering on the full tree", {
  # the parents mode continues the released 0.24.0 behaviour
  h <- hier_create("A", nodes = paste0("a", 1:2))
  h <- hier_add(h, "a1", nodes = "a10")

  grid <- hier_grid(
    h,
    add_dups = FALSE,
    drop = "parents",
    add_default_codes = TRUE,
    add_levs = TRUE
  )
  expect_identical(grid$v1, c("A", "a10", "a2"))
  expect_identical(grid$default_v1, c("000", "011", "020"))
  expect_identical(grid$levs_v1, c(1L, 3L, 2L))
})

test_that("hier_grid validates drop", {
  h <- hier_create("Total", nodes = letters[1:2])
  expect_error(hier_grid(h, add_dups = FALSE, drop = "codes"))
  expect_error(hier_grid(h, add_dups = FALSE, drop = c("bogus", "parents")))
  expect_error(hier_grid(h, add_dups = FALSE, drop = NA_character_))
  # drop is ignored when add_dups = TRUE, so it is not validated then
  expect_no_error(hier_grid(h, add_dups = TRUE, drop = "codes"))
})

test_that("the leaves below a node come in the order of a breadth-first search", {
  # both hier_grid(add_contributing_cells = TRUE) and hier_create_ids() build
  # on this order
  leaves <- rcpp_get_leaves_list(h1)
  expect_identical(names(leaves), h1$leaf)
  expect_identical(leaves[["Total"]], c("B", "C", "aa1"))
  expect_identical(leaves[["A"]], "aa1")
  expect_identical(leaves[["B"]], "B")
})
