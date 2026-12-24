#' Displays the hierarchy
#'
#' This function shows the entire hierarchy in a nice way.
#'
#' @param x a hierarchy object, either directly generated and modified using
#' [hier_create()], [hier_add()], [hier_delete()] and/or [hier_rename()] or
#' objects converted using [hier_convert()]
#' @param root `NULL` if the entire tree should be printed or a name of
#' a node which is used as temporary root-node for printing
#' @return `NULL`; the tree is printed to the prompt
#' @export
#' @md
#' @examples
#' h <- hier_create(root = "Total", nodes = LETTERS[1:2])
#' h <- hier_add(h, root = "A", nodes = c("a1", "a2"))
#'
#' # display the entire tree
#' hier_display(h)
#'
#' # display only a subtree
#' hier_display(h, root = "A")
hier_display <- function(x, root = NULL) {
  if (isTRUE(attributes(x)$hier_convert)) {
    x <- hier_import(inp = x, from = attributes(x)$hier_format)
  }

  .is_valid(tree = x)
  if (is.null(root)) {
    from <- .rootnode(tree = x)
  } else {
    if (!is_scalar_character(x = root)) {
      cli::cli_abort("Argument {.arg root} must be a single character string.")
    }
    if (!.exists(tree = x, leaf = root)) {
      cli::cli_abort("The node {.val {root}} does not exist in the tree.")
    }
    from <- root
  }

  df <- data.frame(
    nodes = .all_nodes(tree = x),
    stringsAsFactors = FALSE
  )
  df$children <- lapply(.all_nodes(tree = x), function(y) {
    setdiff(x$leaf[x$root == y], y)
  })
  print(cli::tree(data = df, root = from))
  return(invisible(NULL))
}
