#' Rename nodes in an existing hierarchy
#'
#' This function allows to rename one or more node(s) (levels)
#' in an existing nested hierarchy.
#'
#' @inheritParams hier_add
#' @param nodes (character) new names of nodes/levels that should be changed as
#' a named vector: names refer to old, existing names, the values to the
#' new labels
#' @export
#' @md
#' @examples
#' h <- hier_create(root = "Total",  nodes = LETTERS[1:3])
#' h <- hier_add(h, root = "A", nodes = c("a1", "a5"))
#' hier_display(h)
#'
#' h <- hier_rename(h, nodes = c("a1" = "x1", "A" = "X"))
#' hier_display(h)
hier_rename <- function(tree, nodes) {
  .is_valid(tree = tree)
  if (!is.character(nodes)) {
    cli::cli_abort("Argument {.arg nodes} must be a named character vector.")
  }
  if (!is_named(x = nodes)) {
    cli::cli_abort(
      "Argument {.arg nodes} must be named: the names are the old, the values the new node names."
    )
  }
  # anyNA() also covers missing names of the vector
  if (anyNA(nodes)) {
    cli::cli_abort("Argument {.arg nodes} must not contain missing values.")
  }

  old <- names(nodes)
  new <- as.character(nodes)

  if (any(duplicated(new))) {
    cli::cli_abort(
      "duplicated values for new leaf names are not allowed!"
    )
  }

  if (sum(new %in% .all_nodes(tree = tree)) > 0) {
    cli::cli_abort(
      "It is not possible to rename nodes to names that already exist in the tree: {.val {new[new %in% .all_nodes(tree)]}}."
    )
  }

  ex <- sapply(old, function(x) {
    .exists(tree = tree, leaf = x)
  })
  if (!all(ex)) {
    cli::cli_abort(
      "Some nodes you want to rename do not exist: {.val {old[!ex]}}."
    )
  }

  for (i in seq_along(old)) {
    tree$root[tree$root == old[i]] <- new[i]
    tree$leaf[tree$leaf == old[i]] <- new[i]
  }
  tree <- .add_class(tree = tree)
  .is_valid(tree = tree)
  tree
}
