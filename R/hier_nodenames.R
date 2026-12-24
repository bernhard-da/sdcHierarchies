#' Extract name of nodes (levels)
#'
#' This function allows to extract the all the names of the
#' nodes including all (sub)-nodes and leaves in the given
#' hierarchy.
#'
#' @inherit hier_add
#' @param root (character) name of start node from which all lower
#' level-names should be returned. The names are returned in depth-first
#' pre-order: a node is followed by its entire subtree before the next
#' sibling, with or without `root`.
#' @export
#' @md
#' @examples
#' h <- hier_create(root = "Total",  nodes = LETTERS[1:3])
#' h <- hier_add(h, root = "A", nodes = c("a1", "a5"))
#' hier_nodenames(h)
hier_nodenames <- function(tree, root = NULL) {
  .is_valid(tree = tree)
  if (is.null(root)) {
    return(.all_nodes(tree = tree))
  }

  if (!is_scalar_character(x = root)) {
    cli::cli_abort("Argument {.arg root} must be a single character string.")
  }
  if (!.exists(tree = tree, leaf = root)) {
    cli::cli_abort(
      "The given root {.val {root}} is not a node in the hierarchy!"
    )
  }

  # depth-first pre-order, matching .all_nodes()
  todo <- root
  res <- c()
  while (length(todo) > 0) {
    cc <- todo[1]
    todo <- todo[-1]
    res <- c(res, cc)
    kids <- .children(tree = tree, leaf = cc)
    if (length(kids) > 0) {
      todo <- c(kids, todo)
    }
  }
  res
}
