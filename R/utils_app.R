# number of filled level fields; NULL and NA both count as empty
.app_filled <- function(vals) {
  filled <- vapply(vals, function(v) length(v) == 1 && !is.na(v), logical(1))
  if (any(!filled)) min(which(!filled)) - 1L else length(vals)
}

# which level fields are visible and whether an entered value must be
# adjusted; returns list(k, show, clamp, warning)
.app_field_state <- function(vals, n_max, method) {
  k <- .app_filled(vals = vals)

  show <- as.integer(min(k + 1L, n_max))
  clamp <- NULL
  warning <- NULL

  if (k > 0) {
    v <- as.numeric(vals[seq_len(k)])
    if (identical(method, "len")) {
      stat <- sum(v)
    } else {
      stat <- tail(v, 1)
      if (is.unsorted(v, strictly = TRUE)) {
        warning <- "End positions must be strictly increasing."
      }
    }
    if (stat == n_max) {
      show <- k
    } else if (stat > n_max) {
      if (identical(method, "len")) {
        remaining <- n_max - sum(v[-k])
      } else {
        remaining <- n_max
      }
      if (remaining >= 1) {
        clamp <- list(field = k, value = as.numeric(remaining))
        warning <- glue::glue("Adjusted to the remaining width ({remaining}).")
      } else {
        warning <- glue::glue(
          "The level fields must add up to {n_max} (the longest code); the earlier fields leave no room."
        )
      }
      show <- k
    }
  }
  list(k = k, show = show, clamp = clamp, warning = warning)
}

# is the entered spec exact enough for hier_compute()?
.app_spec_ok <- function(spec, n_max, method) {
  if (is.null(spec) || n_max < 1) {
    return(FALSE)
  }
  if (identical(method, "len")) {
    return(sum(spec) == n_max)
  }
  if (identical(method, "endpos")) {
    return(!is.unsorted(spec, strictly = TRUE) && tail(spec, 1) == n_max)
  }
  FALSE
}

# can hier_compute() run given the root settings?
.app_root_ok <- function(tot_is_included, tot_level) {
  if (identical(tot_is_included, "yes")) {
    return(TRUE)
  }
  if (is.null(tot_level)) {
    return(FALSE)
  }
  nzchar(tot_level)
}

# plain-text message of an error condition (cli messages carry ansi codes)
.app_error_message <- function(err) {
  cli::ansi_strip(conditionMessage(err))
}

# R string literal with single quotes on every platform; shQuote()
# returns double quotes under Windows, which made the generated code
# fail the tests there (win-builder)
.app_r_literal <- function(x) {
  encodeString(x = x, quote = "'")
}

# wrap codes into indented lines of at most `width` characters; every
# line but the last ends in a comma so the c(...) call parses
.wrap_codes <- function(codes, width = 72L, indent = "  ") {
  quoted <- .app_r_literal(x = as.character(codes))
  lines <- character(0)
  current <- ""
  for (q in quoted) {
    candidate <- if (nzchar(current)) glue::glue("{current}, {q}") else q
    # reserve one character for the closing comma
    if (nzchar(current) && nchar(indent) + nchar(candidate) + 1L > width) {
      lines <- c(lines, glue::glue("{indent}{current},"))
      current <- q
    } else {
      current <- candidate
    }
  }
  if (nzchar(current)) {
    lines <- c(lines, glue::glue("{indent}{current}"))
  }
  lines
}

# build the R code that rebuilds the hierarchy computed in the app
.app_code <- function(codes, spec, root, method) {
  code <- c("library(sdcHierarchies)")
  code <- c(code, "## impute hierarchy from vector")
  code <- c(code, "inp <- c(")
  code <- c(code, .wrap_codes(codes = codes))
  code <- c(code, ")")
  code <- c(code, "d <- hier_compute(")
  code <- c(code, "  inp = inp,")
  code <- c(
    code,
    glue::glue("  dim_spec = c({glue::glue_collapse(x = spec, sep = ', ')}),")
  )
  root_txt <- if (is.null(root)) "NULL" else .app_r_literal(x = root)
  code <- c(code, glue::glue("  root = {root_txt},"))
  method_txt <- .app_r_literal(x = method)
  code <- c(code, glue::glue("  method = {method_txt},"))
  code <- c(code, "  as = 'network'")
  code <- c(code, ")")
  code
}

# converts the nested list of a shinyTree input into a hierarchy; node
# names may contain any character (including "/")
.shinytree_to_tree <- function(tree, root = "Total") {
  if (!is.list(tree)) {
    cli::cli_abort("Argument {.arg tree} must be a list.")
  }
  if (!is_scalar_character(x = root)) {
    cli::cli_abort("Argument {.arg root} must be a single character string.")
  }

  # (parent, child, depth) triples in DFS order
  .pairs <- function(l, parent, depth = 2L) {
    out <- NULL
    for (n in names(l)) {
      out <- rbind(out, data.table(root = parent, leaf = n, depth = depth))
      child <- l[[n]]
      if (is.list(child) && length(child) > 0) {
        out <- rbind(out, .pairs(l = child, parent = n, depth = depth + 1L))
      }
    }
    out
  }

  if (length(tree) == 0) {
    return(hier_create(root = root))
  }

  pairs <- .pairs(l = tree, parent = root)
  # stable sort by level, then order of first appearance; depth is
  # declared for data.table NSE (R CMD check)
  depth <- NULL
  pairs <- pairs[order(depth, seq_len(nrow(pairs)))]
  h <- hier_create(root = root)
  for (i in seq_len(nrow(pairs))) {
    if (pairs$leaf[i] %in% h$leaf) {
      next
    }
    h <- .add_nodes(
      tree = h,
      new = data.table(
        root = pairs$root[i],
        leaf = pairs$leaf[i],
        level = h$level[h$leaf == pairs$root[i]] + 1
      )
    )
  }
  h
}

# wrap the app's json into the tree widget's input: the root node
# prepended; open carries the name paths of the expanded nodes
.widget_wrap <- function(json, root = "Total", open = NULL) {
  if (!is_scalar_character(x = json)) {
    cli::cli_abort("Argument {.arg json} must be a single character string.")
  }
  if (!is_scalar_character(x = root)) {
    cli::cli_abort("Argument {.arg root} must be a single character string.")
  }
  # the json carries the root name as an attribute; fall back to root
  attr_root <- attributes(json)$totlev
  if (is.null(attr_root)) {
    attr_root <- root
  }
  # a missing root row (empty tree "[]") leaves nodes empty
  nodes <- jsonlite::fromJSON(txt = json, simplifyVector = FALSE)
  root_node <- list(
    id = attr_root,
    parent = "#",
    text = attr_root,
    # opened is corrected below when open carries the remembered state
    state = list(opened = TRUE, disabled = FALSE, selected = FALSE)
  )
  for (i in seq_along(nodes)) {
    if (identical(nodes[[i]]$parent, "#")) {
      nodes[[i]]$parent <- attr_root
    }
  }
  if (!is.null(open)) {
    # the root follows its remembered open state too
    root_node$state$opened <- any(
      vapply(open, identical, logical(1), y = attr_root)
    )
    # a node is expanded when its path of names was expanded on screen
    ids <- vapply(nodes, function(n) n$id, "")
    path_of <- function(i) {
      chain <- character(0)
      cur <- i
      while (!is.na(cur)) {
        chain <- c(nodes[[cur]]$text, chain)
        parent <- nodes[[cur]]$parent
        cur <- if (identical(parent, "#")) NA_character_ else match(parent, ids)
      }
      # root first, like .widget_open_paths() records them
      c(attr_root, chain)
    }
    for (i in seq_along(nodes)) {
      nodes[[i]]$state$opened <- any(
        vapply(open, identical, logical(1), y = path_of(i = i))
      )
    }
  }
  jsonlite::toJSON(x = c(list(root_node), nodes), auto_unbox = TRUE)
}

# the name paths of the expanded nodes in a widget input; NULL when
# there is no tree on screen yet
.widget_open_paths <- function(tree) {
  if (is.null(tree) || length(tree) == 0) {
    return(NULL)
  }
  if (!is.list(tree)) {
    cli::cli_abort("Argument {.arg tree} must be a list.")
  }
  # everything below the top-level root node
  inner <- tree[[1L]]
  root <- names(tree)[[1L]]
  if (!is.list(inner) || length(inner) == 0) {
    # a childless root has no toggle; it counts as open
    return(list(root))
  }
  # the root's own open state
  out <- list()
  if (isTRUE(attr(inner, "stopened"))) {
    out <- list(root)
  }
  walk <- function(l, prefix) {
    out <- list()
    for (n in names(l)) {
      path <- c(prefix, n)
      child <- l[[n]]
      if (isTRUE(attr(child, "stopened"))) {
        out <- c(out, list(path))
      }
      if (is.list(child) && length(child) > 0) {
        out <- c(out, walk(l = child, prefix = path))
      }
    }
    out
  }
  c(out, walk(l = inner, prefix = root))
}

# the root's name out of a widget-wrapped list; NULL if the shape does
# not match
.widget_root <- function(tree) {
  if (!is.list(tree)) {
    cli::cli_abort("Argument {.arg tree} must be a list.")
  }
  if (length(tree) != 1L) {
    return(NULL)
  }
  names(tree)[[1L]]
}

# converts a widget input back to the app's root-less json; NULL
# signals "no valid change"
.widget_to_json <- function(tree, root = NULL) {
  if (!is.list(tree)) {
    cli::cli_abort("Argument {.arg tree} must be a list.")
  }
  if (is.null(root)) {
    root <- .widget_root(tree = tree)
    if (is.null(root)) {
      return(NULL)
    }
  }
  if (!identical(root, .widget_root(tree = tree))) {
    return(NULL)
  }
  inner <- tree[[root]]
  # a root without children is reported as a bare 0; treat it as an
  # empty subtree
  if (!is.list(inner)) {
    inner <- list()
  }
  # drop widget-only attributes but keep the names
  inner_names <- names(inner)
  attributes(inner) <- NULL
  names(inner) <- inner_names
  hier_convert(
    tree = .shinytree_to_tree(tree = inner, root = root),
    as = "json"
  )
}

# converts an imported hierarchy for the app's R-object export path
.app_export_convert <- function(dd, format) {
  switch(
    format,
    df = hier_convert(tree = dd, as = "df"),
    argus = hier_convert(tree = dd, as = "argus"),
    code = hier_convert(tree = dd, as = "code"),
    json = hier_convert(tree = dd, as = "json"),
    sdc = hier_convert(tree = dd, as = "sdc"),
    dd
  )
}

# file extension for the app's file-export download, by export format
.app_export_ext <- function(ff) {
  ext <- c(
    df = ".csv",
    argus = ".hrc",
    code = ".R",
    json = ".json",
    node = ".rds",
    sdc = ".rds"
  )
  e <- unname(ext[ff])
  if (is.na(e)) NULL else e
}

# the export format choices: names are the labels, values the keys
.app_export_choices <- function() {
  c(
    "sdcHierarchy" = "node",
    "data.frame suitable for sdcTable" = "df",
    "hrc-file for tau-Argus" = "argus",
    "json-encoded string" = "json",
    "a list suitable for sdcTable" = "sdc"
  )
}

# the sentence of the export confirmation dialog
.app_export_return_text <- function(ff) {
  ch <- .app_export_choices()
  # lookup by value (the keys), not by name: the names are the labels
  lbl <- unname(names(ch)[ch == ff])
  if (length(lbl) != 1L || is.na(lbl)) {
    lbl <- ff
  }
  lbl <- sub("^(a|an) ", "", lbl)
  as.character(glue::glue(
    "The app closes and returns the {lbl} to the R call that started it."
  ))
}

# formats hier_info() output for the info pane
.app_node_info_text <- function(info) {
  fmt <- function(v) {
    if (is.logical(v) && length(v) == 1L && !is.na(v)) {
      return(if (v) "yes" else "no")
    }
    if (length(v) == 0) {
      return("(none)")
    }
    glue::glue_collapse(x = v, sep = ", ")
  }
  labels <- c(
    name = "Node",
    is_rootnode = "Root node",
    level = "Level",
    is_leaf = "Leaf",
    siblings = "Siblings",
    contributing_codes = "Contributing codes",
    children = "Children",
    parent = "Parent",
    is_bogus = "Bogus",
    parent_bogus = "Parent bogus"
  )
  vapply(
    names(info),
    function(k) {
      lbl <- if (k %in% names(labels)) labels[[k]] else k
      glue::glue("{lbl}: {fmt(info[[k]])}")
    },
    character(1)
  )
}
