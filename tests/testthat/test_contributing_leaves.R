h <- hier_create(
  root = "total", nodes <- c("A", "B")
)
h <- hier_add(h, "A", "A1")
h <- hier_add(h, "B", c("B1", "B2"))

ii <- hier_info(h)

expect_error(rcpp_contributing_leaves(h, "non-ex"), "invalid leaf detected")
expect_equal(ii$total$contributing_codes, c("A", "B1", "B2"))
expect_equal(ii$A$contributing_codes, "A")
expect_equal(ii$B$contributing_codes, c("B1", "B2"))

# a bogus leaf is contributed by itself and its bogus parent is the first code
# above it that is not a bogus code itself
expect_equal(ii$A1$is_bogus, TRUE)
expect_identical(ii$A1$contributing_codes, "A1")
expect_identical(ii$A1$parent_bogus, "A")

# the codes are reported in the order of their bytes and not in the order of the
# tree, where b2 is above b1 and a is above A
h <- hier_create(root = "Gesamt", nodes = c("Büro", "anzahl", "Ärzte"))
h <- hier_add(h, "Büro", c("b2", "b1"))
h <- hier_add(h, "Ärzte", c("a", "A", "ä"))

ii <- hier_info(h)
expect_identical(ii[["Gesamt"]]$contributing_codes, c("A", "a", "anzahl", "b1", "b2", "ä"))
expect_identical(ii[["Ärzte"]]$contributing_codes, c("A", "a", "ä"))
expect_identical(ii[["Büro"]]$contributing_codes, c("b1", "b2"))
