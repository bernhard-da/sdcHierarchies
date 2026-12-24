#' Information about hierarchy-codes
#'
#' [hier_info()] computes various information about hierarchy codes
#' or the (nested) hierarchy.
#'
#' @inherit hier_add
#' @export
#' @return a `list` with information about the required nodes.
#' If `nodes` is `NULL` (the default), the information is
#' computed for all available nodes of the hierarchy. The following
#' properties are computed:
#' - `name`: (character) node name
#' - `is_rootnode`: (logical) is the node the overall root of the tree?
#' - `level`: (numeric) what is the level of the node
#' - `is_leaf`: (logical) is the node a leaf?
#' - `siblings`: (character) what are siblings of this node?
#' - `contributing_codes`: (character) which codes are contributing
#' to this node? For a leaf this is the leaf itself
#' - `children`: (character) the names of the children of the node.
#' If it has none (it is a leaf), an empty character vector is returned
#' - `parent`: (character) the name of the parent node
#' - `is_bogus`: (logical) is it the only child of its parent? Such
#' codes are "bogus": they carry no information of their own and are
#' collapsed by `hier_convert(as = "sdc")` and `hier_grid()`
#' - `parent_bogus`: (character) for a node that is not bogus, the
#' same as `parent`; for a bogus node, the nearest ancestor that is
#' not bogus
#' @md
#' @examples
#' h <- hier_create(root = "Total",  nodes = LETTERS[1:3])
#' h <- hier_add(h, root = "A", nodes = c("a1", "a5"))
#' hier_display(h)
#'
#' # about a specific node
#' hier_info(h, nodes = "a1")
#'
#' # about all nodes
#' hier_info(h)
hier_info <- function(tree, nodes = NULL) {
  nn <- .all_nodes(tree = tree)
  if (is.null(nodes)) {
    nodes <- nn
  } else {
    if (!is.character(nodes)) {
      cli::cli_abort("Argument {.arg nodes} must be a character vector.")
    }
    if (!all(nodes %in% nn)) {
      cli::cli_abort(
        "not all codes provided in {.arg nodes} are available in the hierarchy: {.val {nodes[!nodes %in% nn]}}."
      )
    }
    if (sum(duplicated(nodes)) > 0) {
      cli::cli_abort(
        "Argument {.arg nodes} must not contain duplicates: {.val {unique(nodes[duplicated(nodes)])}}."
      )
    }
  }

  # all required information is computed within one pass over the tree
  res <- rcpp_info_batch(tree = tree, nodes = nodes)
  if (length(nodes) == 1) {
    return(res[[1]])
  }
  res
}
