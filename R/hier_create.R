#' Create a hierarchy
#'
#' This functions allows to generate a hierarchical
#' data structure that can be used in other packages such
#' as [`cellKey`](https://github.com/sdcTools/cellKey)
#' or [`sdcTable`](https://github.com/sdcTools/sdcTable).
#'
#' @param root (character) name of the overall total
#' @param nodes (character) name of leaves (nodes) in the hierarchy
#' @return a (nested) sdc hierarchy tree
#' @seealso hier_add hier_delete hier_rename hier_export
#' hier_convert hier_app hier_info
#' @export
#' @md
#' @examples
#' # without nodes
#' h <- hier_create(root = "tot")
#' hier_display(h)
#'
#' # with nodes
#' h <- hier_create(root = "tot", nodes = LETTERS[1:5])
#' hier_display(h)
hier_create <- function(root = "Total", nodes = NULL) {
  if (!is_scalar_character(x = root)) {
    cli::cli_abort("Argument {.arg root} must be a single character string.")
  }
  if (anyNA(root)) {
    cli::cli_abort("Argument {.arg root} must not be {.code NA}.")
  }
  if (!is.null(nodes) && anyNA(nodes)) {
    cli::cli_abort("Argument {.arg nodes} must not contain missing values.")
  }
  tree <- .init(rootnode = root)
  if (!is.null(nodes)) {
    tree <- .add_nodes(
      tree = tree,
      new = data.table(
        root = root,
        leaf = nodes,
        level = 2
      )
    )
  }
  tree <- .add_class(tree = tree)
  .is_valid(tree = tree)
  tree
}
