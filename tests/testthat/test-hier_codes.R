context("Test default-codes")

# check valid input
expect_error(hier_codes(list()))

h <- hier_create(root = "tot", nodes = c("B", "A", "C"))
h <- hier_add(h, root = "A", nodes = paste0("a", 1:10))
h <- hier_add(h, root = "a5", nodes = paste0("a5-", 1:10))

cc <- hier_codes(h)
expect_identical(names(cc), hier_nodenames(h))
expect_equal(as.character(cc[1]), "000000")
expect_equal(as.character(cc[length(cc)]), "030000")

# the children of a parent are numbered in the order in which they were added and
# not in the order of their names, and the codes come back in the order of
# themselves
h <- hier_create(root = "total", nodes = c("C", "B"))
h <- hier_add(h, root = "B", nodes = c("b3", "b1", "b2"))

expect_identical(names(hier_codes(h)), c("total", "C", "B", "b3", "b1", "b2"))
expect_identical(
  as.character(hier_codes(h)),
  c("000", "010", "020", "021", "022", "023")
)

# a level is as wide as the widest number of children a parent of that level has
h <- hier_create(root = "T", nodes = paste0("k", 1:10))
expect_identical(.required_digits(h), c(1, 2))
expect_identical(as.character(hier_codes(h)[[11]]), "010")

h <- hier_create(root = "T", nodes = paste0("k", 1:105))
expect_identical(.required_digits(h), c(1, 3))
expect_identical(as.character(hier_codes(h)[[106]]), "0105")

# a chain needs one digit per level, and the code of a node is that of its parent
# with the digit of its own level filled in
h <- hier_create(root = "n0", nodes = "n1")
for (i in 1:4) {
  h <- hier_add(h, root = paste0("n", i), nodes = paste0("n", i + 1L))
}
expect_identical(.required_digits(h), rep(1, 6))
expect_identical(
  as.character(hier_codes(h)),
  c("000000", "010000", "011000", "011100", "011110", "011111")
)

# a tree of a single rootnode
h <- hier_create(root = "nur", nodes = character(0))
expect_identical(.required_digits(h), 1)
expect_identical(hier_codes(h), c(nur = "0"))

# levels of different widths below each other: b1 has seven children, so its own
# children tiefer1 and tiefer2 are the sixth and the seventh of them, and only the
# level of t1 to t12 needs two digits
h <- hier_create(root = "PTOTAL", nodes = paste0("b", 1:4))
k <- 0L
for (i in 1:4) {
  h <- hier_add(h, root = paste0("b", i), nodes = paste0("r", (1:5) + k))
  k <- k + 5L
}
h <- hier_add(h, root = "b1", nodes = c("tiefer1", "tiefer2"))
h <- hier_add(h, root = "tiefer2", nodes = paste0("t", 1:12))

expect_identical(.required_digits(h), c(1, 1, 1, 2))
expect_identical(
  hier_codes(h)[c("tiefer1", "tiefer2", "t1", "t12")],
  c(tiefer1 = "01600", tiefer2 = "01700", t1 = "01701", t12 = "01712")
)

# names whose byte order differs from the order they were added in, showing that
# the order of the output follows the codes and not the names
h <- hier_create(root = "Gesamt", nodes = c("Ärzte", "Büro", "anzahl"))
h <- hier_add(h, root = "Büro", nodes = c("b2", "b1", "B3"))
cc <- hier_codes(h)

expect_identical(.required_digits(h), c(1, 1, 1))
expect_identical(
  names(cc),
  c("Gesamt", "Ärzte", "Büro", "b2", "b1", "B3", "anzahl")
)
expect_identical(
  as.character(cc),
  c("000", "010", "020", "021", "022", "023", "030")
)

