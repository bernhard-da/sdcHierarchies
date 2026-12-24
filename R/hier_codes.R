#' Default-Codes
#'
#' [hier_codes()] returns the standardized codes for the nodes of a tree.
#'
#' @inheritParams hier_add
#'
#' @return a named character vector with names being the node-names and the
#' values the standardized codes. The codes are computed on the tree as
#' given: bogus codes keep a code of their own, and the rootnode is
#' numbered as any other node. [hier_match()] and
#' [hier_convert()] with `as = "sdc"` number the tree with the bogus
#' codes collapsed instead, so the same node can carry different
#' standardized codes in the two views.
#' @export
#' @md
#' @examples
#' h <- hier_create(root = "Total", nodes = LETTERS[1:3])
#' h <- hier_add(h, root = "A", nodes = c("a1", "a5"))
#' hier_codes(h)
hier_codes <- function(tree) {
  .is_valid(tree = tree)

  req_digits <- .required_digits(tree = tree)
  leaf <- tree$leaf
  root <- tree$root
  level <- tree$level

  # every node starts with as many zeros as the codes of the tree are wide; the
  # code of a node is that of its parent with the digits of its own level
  # replaced by its number among the children of that parent
  codes <- rep(strrep("0", sum(req_digits)), length(leaf))

  if (length(leaf) > 1L) {
    # the row of the parent of every node, of which the rootnode is its own; a
    # node whose parent is not part of the tree gets an NA code, which is also
    # what the version before made of a parent it could not look up
    parent <- match(root, leaf)
    ends <- as.integer(cumsum(req_digits))
    starts <- c(1L, ends[seq_len(length(ends) - 1L)] + 1L)

    # one pass per level, from the top down, so that the code of a parent is
    # finished before its children are numbered
    for (lev in seq.int(2L, max(level))) {
      ind <- which(level == lev)
      # the children of one parent are numbered in the order of the tree, which
      # is the order in which they were added
      nr <- data.table::rowid(root[ind])
      own <- codes[parent[ind]]
      substr(own, starts[[lev]], ends[[lev]]) <- sprintf(
        glue::glue("%0{req_digits[[lev]]}d"),
        nr
      )
      codes[ind] <- own
    }
  }

  # the codes are sorted by their bytes, as data.table sorts them
  out <- data.table::data.table(leaf = leaf, codes_default = codes)
  data.table::setorderv(x = out, cols = "codes_default")
  codes <- out$codes_default
  names(codes) <- out$leaf
  return(codes)
}

# tree <- hier_create(root = "total", nodes = LETTERS[1:10])
# tree <- hier_add(tree, root = "B", nodes = c("b2", "b3", "b1"))
# tree <- hier_add(tree, root = "C", nodes = c("c3", "c2", "c1"))
# tree <- hier_add(tree, root = "A", nodes = c("a1"))
# tree <- hier_add(tree, root = "a1", nodes = c("a1a"))
# tree <- hier_add(tree, root = "J", nodes = c("j1"))
# tree <- hier_add(tree, root = "j1", nodes = c("j1a"))
# tree <- hier_add(tree, root = "j1a", nodes = c("j1a-x"))
# hier_codes(tree)
