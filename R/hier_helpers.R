# add the class attribute to the tree
.add_class <- function(tree) {
  class(tree) <- unique(c("sdc_hierarchy", class(tree)))
  tree
}

# initializes an empty tree
.init <- function(rootnode) {
  tree <- data.table(
    root = rootnode,
    leaf = rootnode,
    level = 1
  )
  class(tree) <- unique(c("sdc_hierarchy", class(tree)))
  tree
}

# checks if the given tree is valid
.is_valid <- function(tree) {
  if (!inherits(tree, "sdc_hierarchy")) {
    cli::cli_abort(
      "The provided input {.arg tree} is not a {.cls sdc_hierarchy} object."
    )
  }

  # check only one rootnode
  if (nrow(tree) > 0 && anyDuplicated(tree$leaf)) {
    cli::cli_abort("non-unique leaf nodes detected!")
  }

  # the rootnode refers to itself and there is exactly one of them
  if (nrow(tree) > 0) {
    if (sum(tree$root == tree$leaf) != 1) {
      cli::cli_abort("Exactly one rootnode is required.")
    }
    if (!all(tree$root %in% tree$leaf)) {
      cli::cli_abort("Nodes without an existing parent node detected.")
    }
  }
  TRUE
}

# returns the names of all nodes in the correct order
.all_nodes <- function(tree) {
  .is_valid(tree = tree)
  if (.is_sorted(tree = tree)) {
    return(tree$leaf)
  }
  # if not sorted, we can now use the fast rcpp function
  idx <- rcpp_get_sort_order(tree = tree)
  return(tree$leaf[idx])
}

# returns the name of the rootnode
.rootnode <- function(tree) {
  rcpp_rootnode(tree = tree)
}

# adds multiple rows to an existing tree
.add_nodes <- function(tree, new) {
  tree <- rbind(tree, new)
  tree <- .add_class(tree = tree)
  tree
}

# all direct children of a given leaf in the tree
.children <- function(tree, leaf) {
  if (!rlang::is_scalar_character(x = leaf)) {
    cli::cli_abort("Argument {.arg leaf} must be a single character string.")
  }
  rcpp_children(tree = tree, leaf = leaf)
}

# returns TRUE, if a given leaf exists in the tree
.exists <- function(tree, leaf) {
  if (!rlang::is_scalar_character(x = leaf)) {
    cli::cli_abort("Argument {.arg leaf} must be a single character string.")
  }
  rcpp_exists(tree = tree, leaf = leaf)
}

# all levels (numeric of the given tree)
.levels <- function(tree) {
  rcpp_levels(tree = tree)
}

# number of levels
.nr_levels <- function(tree) {
  rcpp_nr_levels(tree = tree)
}

# returns all bogus_codes
.bogus_codes <- function(tree) {
  rcpp_bogus_codes(tree = tree)
}

# the bogus-code context shared by .to_sdc() and hier_grid()
.bogus_context <- function(tree) {
  info <- hier_info(tree = tree, nodes = NULL)
  bogus <- unique(as.character(.bogus_codes(tree = tree)$bogus))
  if (length(bogus) == 0) {
    return(list(
      info = info,
      bogus = bogus,
      parents = character(),
      children = NULL
    ))
  }
  kids <- lapply(bogus, function(x) info[[x]]$children)
  names(kids) <- bogus
  list(
    info = info,
    bogus = bogus,
    parents = as.character(sapply(bogus, function(x) info[[x]]$parent)),
    children = kids
  )
}

# sort the tree, top to bottom
.sort <- function(tree) {
  # if tree is already sorted -> nothing todo
  if (.is_sorted(tree = tree)) {
    return(tree)
  }

  # if we only have a root-node, everything is easy
  if (nrow(tree) <= 1) {
    attr(tree, "is_sorted") <- TRUE
    return(tree)
  }

  # get order of indices using c++
  idx <- rcpp_get_sort_order(tree = tree)

  # reorder tree
  newtree <- tree[idx]

  # set metadata and return
  newtree <- .add_class(tree = newtree)
  attr(newtree, "is_sorted") <- TRUE
  return(newtree)
}

# is the tree sorted?
.is_sorted <- function(tree) {
  x <- attr(tree, "is_sorted")
  if (is.null(x)) {
    return(FALSE)
  }
  x == TRUE
}

# compute the number of required digits for each level of the tree
.required_digits <- function(tree) {
  level <- NULL

  nr_levels <- .nr_levels(tree = tree)

  # only rootnode
  if (nr_levels == 1L) {
    return(c(1))
  }

  # a level is as wide as the widest number of children a parent of that level
  # has, which is counted within one pass over the tree
  children <- tree[level > 1L, list(nr = .N), by = c("root", "level")]
  widest <- tapply(children$nr, children$level, max)

  req_digits <- rep(1, nr_levels)
  req_digits[as.integer(names(widest))] <- nchar(as.integer(widest))
  req_digits
}

# returns TRUE if the code is a minimal code (eg. is required to build the hierarchy)
.is_minimal_code <- function(tree) {
  rcpp_is_minimal_code(tree = tree)
}

# returns names of subtotals
.subtotals <- function(tree) {
  rcpp_subtotals(tree = tree)
}

# remove a leaf and all sub-leaves from a tree
.prune <- function(tree, leaf) {
  if (!rlang::is_scalar_character(x = leaf)) {
    cli::cli_abort("Argument {.arg leaf} must be a single character string.")
  }
  tree <- rcpp_prune(tree = tree, leaf = leaf)
  tree <- data.table::setalloccol(DT = tree)
  return(tree)
}

# removes the bogus codes and re-attaches their children to the nearest
# remaining ancestor
.drop_bogus <- function(tree, info, bogus) {
  keep <- setdiff(tree$leaf, bogus)
  eff_parent <- character(length(keep))
  n_bogus <- integer(length(keep))

  for (k in seq_along(keep)) {
    # count every bogus ancestor up to the rootnode; the effective
    # parent stays the nearest non-bogus ancestor
    p <- info[[keep[k]]]$parent
    nb <- 0L
    nearest <- NA_character_
    steps <- 0L
    while (!is.na(p) && p != "" && steps <= nrow(tree)) {
      if (p %in% bogus) {
        nb <- nb + 1L
      } else if (is.na(nearest)) {
        nearest <- p
      }
      if (identical(info[[p]]$parent, p)) {
        break
      }
      p <- info[[p]]$parent
      steps <- steps + 1L
    }
    eff_parent[k] <- if (is.na(nearest)) keep[k] else nearest
    n_bogus[k] <- nb
  }

  # every bogus ancestor above a node shortens its path to the rootnode by one
  level <- tree$level[match(keep, tree$leaf)] - n_bogus

  out <- data.table::data.table(
    root = eff_parent,
    leaf = keep,
    level = level
  )
  .add_class(tree = out)
}
