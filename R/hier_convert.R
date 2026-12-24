#' Converts hierarchies into different formats
#'
#' This functions allows to convert nested hierarchies into
#' other data structures.
#'
#' @inherit hier_add
#' @param as (character) specifying the export format. Possible choices are:
#' - `"df"`: a `data.frame` with two columns. The first
#' columns contains a string containing as many `@` as the level of the
#' node in the string (the overall total is a single `@`; every level
#' below it adds one `@`, so the codes contributing to the overall
#' total carry two).
#' The second column contains the names of the levels.
#' - `"dt"`: like the `df`-version but this result is
#' converted to a `data.table`
#' - `"argus"`: used to create hrc-files suitable for tau-argus
#' - `"json"`: json format suitable e.g. as input for
#' the shinyTree package.
#' - `"code"`: code required to generate the hierarchy
#' - `"sdc"`: a `list` which is a suitable input for `sdcTable`; the
#' original children of bogus codes are recorded in `bogus$bogus_children`
#' so that [hier_import()] reconstructs the hierarchy exactly
#' @md
#' @export
#' @examples
#' h <- hier_create(root = "Total", nodes = LETTERS[1:2])
#' h <- hier_add(h, root = "A", nodes = c("a1", "a2"))
#' h <- hier_add(h, root = "B", nodes = c("b1", "b2"))
#' h <- hier_add(h, root = "b1", nodes = "b1a")
#' hier_display(h)
#'
#' # required code to build the hierarchy
#' hier_convert(h, as = "code")
#'
#' # data.frame
#' hier_convert(h, as = "df")
hier_convert <- function(tree, as = "df") {
  # returns a quoted vector of input codes
  .qvec <- function(codes) {
    q <- shQuote(codes)
    if (length(codes) == 1) {
      return(q)
    }
    glue::glue("c({glue::glue_collapse(q, sep = ', ')})")
  }

  # to data.frame
  .to_df <- function(tree, dt = TRUE) {
    leaf <- root <- NULL
    if (!inherits(tree, "sdc_hierarchy")) {
      cli::cli_abort("Argument {.arg tree} must be a hierarchy object.")
    }

    convert_to_dt <- dt

    curnode <- .rootnode(tree = tree)
    dt <- data.table(level = 1, name = curnode)
    pool <- setdiff(tree$leaf, curnode)
    finished <- length(pool) == 0
    while (!finished) {
      idx <- which(dt$name == curnode)
      tmpdt <- tree[root == curnode & leaf != curnode]
      if (nrow(tmpdt) > 0) {
        cc <- tmpdt$leaf
      } else {
        cc <- curnode
      }
      add_after <- idx < nrow(dt)
      if (add_after) {
        dt_after <- dt[(idx + 1):nrow(dt)]
      }
      tmp <- data.table(
        level = tmpdt$level[1],
        name = cc
      )
      dt <- rbind(dt[1:idx], tmp)
      if (add_after) {
        dt <- rbind(dt, dt_after)
      }

      pool <- setdiff(pool, cc)
      if (length(pool) == 0) {
        finished <- TRUE
      } else {
        curnode <- tree[leaf == pool[1], root]
      }
    }
    dt$level <- vapply(
      seq_len(nrow(dt)),
      function(x) {
        strrep("@", dt$level[x])
      },
      character(1)
    )
    if (isFALSE(convert_to_dt)) {
      dt <- as.data.frame(dt)
    }
    dt
  }

  # node to json
  .to_json <- function(tree) {
    .write_js_row <- function(
      id,
      parent,
      text,
      opened = TRUE,
      disabled = FALSE,
      selected = FALSE
    ) {
      if (!is_scalar_character(x = id)) {
        cli::cli_abort("Argument {.arg id} must be a single character string.")
      }
      if (!is_scalar_character(x = parent)) {
        cli::cli_abort(
          "Argument {.arg parent} must be a single character string."
        )
      }
      if (!is_scalar_character(x = text)) {
        cli::cli_abort(
          "Argument {.arg text} must be a single character string."
        )
      }
      # toJSON() escapes quotes, backslashes and control characters;
      # assembling a nested list is faster than a per-row string template
      toJSON(
        x = list(
          id = id,
          parent = parent,
          text = text,
          state = list(
            opened = opened,
            disabled = disabled,
            selected = selected
          )
        ),
        auto_unbox = TRUE
      )
    }

    # new
    rootnode <- .rootnode(tree = tree)
    if (nrow(tree) == 1) {
      js <- "[]"
      attr(js, "totlev") <- rootnode
      return(js)
    }
    tree <- as.data.frame(tree)
    # the root row is not an edge; select it by content
    tree <- tree[tree$root != tree$leaf, ]

    ind <- tree$root == rootnode
    tree$root[ind] <- "#"

    rows <- character(0)
    while (nrow(tree) > 0) {
      parent <- tree$root[1]
      ind <- which(tree$root == parent)
      codes <- tree$leaf[ind]

      for (code in codes) {
        rows <- c(
          rows,
          .write_js_row(
            id = code,
            parent = parent,
            text = code
          )
        )
      }
      tree <- tree[-c(ind), ]
    }
    js <- as.character(glue::glue("[{glue::glue_collapse(rows, sep = ',')}]"))
    attr(js, "totlev") <- rootnode
    return(js)
  }

  # node to code
  .to_code <- function(tree) {
    node_names <- .all_nodes(tree = tree)
    all_names <- node_names
    code <- "library(sdcHierarchies)"

    root <- .rootnode(tree = tree)
    t <- shQuote(root)
    code_tot <- glue::glue("tree <- hier_create(root = {t}")

    childs <- .children(tree = tree, leaf = root)
    if (length(childs) > 0) {
      code_tot <- glue::glue("{code_tot}, nodes = {.qvec(childs)})")
      all_names <- setdiff(all_names, c(root, childs))
    } else {
      code_tot <- glue::glue("{code_tot})")
      all_names <- setdiff(all_names, root)
    }
    code <- c(code, code_tot)

    if (length(all_names) > 0) {
      # the information about all nodes is computed once, the loop below only
      # works on that result
      all_info <- hier_info(tree = tree, nodes = node_names)
      s1 <- character(0)
      s2 <- character(0)
      while (length(all_names) > 0) {
        lev <- all_names[1]
        info <- all_info[[match(lev, node_names)]]
        nn <- setdiff(c(lev, info$siblings), NA)
        all_names <- setdiff(all_names, nn)

        s1 <- c(s1, .qvec(codes = info$parent))
        s2 <- c(s2, .qvec(codes = nn))
      }
      code <- c(
        code,
        glue::glue("tree <- hier_add(tree = tree, root = {s1}, nodes = {s2})")
      )
    }
    code <- c(code, "print(tree)")
    return(code)
  }

  # node to argus
  .to_argus <- function(tree) {
    dforig <- df <- hier_convert(tree = tree, as = "df")
    df <- df[-1, ]
    df$level <- substr(df$level, 3, nchar(df$level))
    sout <- df$name
    ind_levs <- df$level != ""

    if (sum(ind_levs) > 0) {
      m1 <- max(nchar(df$level[ind_levs]))
      slev <- sprintf(glue::glue("%-{m1}s"), df$level[ind_levs])

      m2 <- max(nchar(df$name[ind_levs]))
      sname <- sprintf(glue::glue("%{m2}s"), df$name[ind_levs])

      sout[ind_levs] <- as.character(glue::glue("{slev} {sname}"))
    }

    attr(dforig, "sout") <- sout
    return(dforig)
  }

  # to list-format suitable for sdcTable(2)
  .to_sdc <- function(tree) {
    ctx <- .bogus_context(tree = tree)
    all_info <- ctx$info

    ## compute and remove bogus-codes
    if (length(ctx$bogus) > 0) {
      bogus <- list(
        bogus_codes = ctx$bogus,
        bogus_parents = ctx$parents,
        # original children of each bogus code, for .from_sdc()
        # reconstruction
        bogus_children = ctx$children
      )

      # remove the bogus codes and re-attach their children to the
      # nearest remaining ancestor
      tree <- .drop_bogus(tree = tree, info = all_info, bogus = ctx$bogus)
      # compute information about nodes again after dups have been removed
      all_info <- hier_info(tree = tree, nodes = NULL)
    } else {
      bogus <- list(
        bogus_codes = NULL,
        bogus_parents = NULL,
        bogus_children = NULL
      )
    }

    # required digits for each level
    req_digits <- .required_digits(tree = tree)

    # compute codes_default
    codes_default <- hier_codes(tree = tree)

    ## which nodes are minimal (eg. no subtotals)
    ## these are those that are leaves in the tree
    codes_minimal <- .is_minimal_code(tree = tree)
    codes_minimal <- codes_minimal[match(
      names(codes_default),
      names(codes_minimal)
    )]

    # levels
    levels <- .levels(tree = tree)
    levels <- levels[match(names(codes_default), names(levels))]

    ## in sdcHierarchies, we do not add artificial categories
    ## only those specified will/can be used;
    ## this is a difference to sdcTable (old version)

    ## compute all dimensions (additivity!)
    sub_totals <- .subtotals(tree = tree)
    dims <- list()

    # only the case if we do not have a root-only tree
    if (length(sub_totals) > 0) {
      for (i in 1:length(sub_totals)) {
        ch <- all_info[[sub_totals[i]]]$children
        v_tot <- codes_default[sub_totals[i]]
        v_contr <- codes_default[ch]
        dims <- append(dims, list(c(v_tot, v_contr)))
      }
    }

    out <- list(
      codes = list(
        orig = names(codes_default),
        default = as.character(codes_default),
        minimal = as.logical(codes_minimal),
        level = as.numeric(levels)
      ),
      structure = req_digits,
      dims = dims,
      bogus = bogus
    )
    out
  }

  if (!is_scalar_character(x = as)) {
    cli::cli_abort("Argument {.arg as} must be a single character string.")
  }
  if (!(as %in% c("df", "dt", "json", "argus", "code", "sdc"))) {
    cli::cli_abort(
      'Argument {.arg as} must be one of {.val df}, {.val dt}, {.val json}, {.val argus}, {.val code} or {.val sdc}.'
    )
  }
  .is_valid(tree = tree)

  if (as %in% c("df", "dt")) {
    res <- .to_df(
      tree = tree,
      dt = ifelse(as == "dt", TRUE, FALSE)
    )
  } else {
    #if (!.is_sorted(tree)) {
    #  tree <- .sort(tree)
    #}
    if (as == "json") {
      res <- .to_json(tree = tree)
    }
    if (as == "code") {
      res <- .to_code(tree = tree)
    }
    if (as == "argus") {
      res <- .to_argus(tree = tree)
    }
    if (as == "sdc") {
      res <- .to_sdc(tree = tree)
    }
  }
  attr(res, "hier_convert") <- TRUE
  attr(res, "hier_format") <- as
  return(res)
}
