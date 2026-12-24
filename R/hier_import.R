# the example builds its "@" level strings with strrep(): roxygen2
# collapses "@@" into a single "@" when it writes the Rd
#' Imports a nested data structure
#'
#' This function creates a nested sdc hierarchy from various
#' input structures.
#'
#' @param inp an object that should be imported. Argument `from` specifies
#' the input format.
#' @param from (character) from which format should be imported.
#' Possible choices are:
#' - `"json"`: a json-encoded string as created using
#' [hier_convert()] with argument `as = "json")` or a file written by
#' [hier_export()] with argument `as = "json")` (both the bare
#' shinyTree array and the `embed_root = TRUE` wrapper are accepted)
#' - `"df"`: a `data.frame` in `@;level`-format or an input created
#' with [hier_convert()] with argument `as = "df")`
#' - `"dt"`: a `data.frame` in `@;level`-format or an input created
#' with [hier_convert()] with argument `as = "dt")`
#' - `"argus"`: a `data.frame` as created using
#' [hier_convert()] with argument `as = "argus")`
#' - `"code"`: a character vector of R code as created using
#' [hier_convert()] with argument `as = "code")`
#' - `"hrc"`: text-files in tau-argus hrc-format
#' - `"sdc"`: a `list` as created using
#' [hier_convert()] with argument `as = "sdc")`; if the list records
#' the original children of bogus codes (`bogus$bogus_children`), the
#' round trip reconstructs the hierarchy exactly
#' @param root optional name of overall total. It should be provided
#' when importing json that was read from a file written by
#' [hier_export()] without `embed_root = TRUE`: the root name is only
#' kept in an attribute of the in-memory json string and does not
#' survive being written to disk, so the root of such a hierarchy is
#' named `"rootnode"` without it. An explicit `root` also overrides a
#' root embedded in an `embed_root = TRUE` export. `root` is ignored
#' for all formats except `"json"` and `"hrc"`; for `"hrc"` it
#' defaults to `"Total"` when missing.
#' @param keep_order if `TRUE`, the order of the nodes of the imported
#' object is kept; if `FALSE` (the default), the nodes are reordered
#' depth-first: parents before children, children in the order of the
#' input. The nodes are not sorted alphabetically.
#' @return a (nested) hierarchy
#' @export
#' @seealso [hier_to_tree()]
#' @md
#' @examples
#' h <- hier_create(root = "Total", nodes = LETTERS[1:2])
#' h <- hier_add(h, root = "A", nodes = c("a1", "a2"))
#' h <- hier_add(h, root = "B", nodes = c("b1", "b2"))
#' h <- hier_add(h, root = "b1", nodes = "b1a")
#' hier_display(h)
#'
#' df <- hier_convert(h, as = "df")
#' hier_display(df)
#'
#' h2 <- hier_import(df, from = "df")
#' hier_display(h2)
#'
#' # import a data.frame in @-format: every node hangs below the last
#' # node one level above it
#' df <- data.frame(
#'   level = vapply(c(1, 2, 2), function(n) strrep("@", n), character(1)),
#'   name = c("T", "m", "f")
#' )
#' hier_display(hier_import(df, from = "df")) # T -> m + f
hier_import <- function(inp, from = "json", root = NULL, keep_order = FALSE) {
  .from_json <- function(json, root = NULL) {
    .lab_from_attr <- function(json, root) {
      if (!is.null(root)) {
        return(root)
      }
      root <- attributes(json)$totlev
      if (is.null(root) || root == "") {
        root <- "rootnode"
      }
      root
    }
    parsed <- fromJSON(txt = json)
    # hier_export(as = "json", embed_root = TRUE) writes a wrapper
    # object {"root": ..., "nodes": [...]}
    if (
      !is.data.frame(parsed) &&
        is.list(parsed) &&
        !is.null(parsed$root) &&
        !is.null(parsed$nodes)
    ) {
      if (is.null(root)) {
        root <- parsed$root
      }
      parsed <- parsed$nodes
    }
    tab <- parsed
    if (length(tab) == 0) {
      return(hier_create(root = .lab_from_attr(json = json, root = root)))
    }
    tab <- tab[, c(2, 1)]
    colnames(tab) <- c("from", "to")
    if (!is.null(root)) {
      tab$from[tab$from == "#"] <- root
    } else {
      tab$from[tab$from == "#"] <- .lab_from_attr(json = json, root = root)
    }

    tree <- hier_create(root = .lab_from_attr(json = json, root = root))
    # add nodes in waves: children may precede their parent in the
    # array, or sit under a missing one
    pending <- tab
    while (nrow(pending) > 0) {
      ready <- pending$from %in% tree$leaf
      if (!any(ready)) {
        break
      }
      for (v in unique(pending$from[ready])) {
        tree <- .add_nodes(
          tree = tree,
          new = data.table(
            root = v,
            leaf = pending$to[pending$from == v],
            level = tree$level[tree$leaf == v] + 1
          )
        )
      }
      pending <- pending[!(pending$to %in% tree$leaf), , drop = FALSE]
    }
    if (nrow(pending) > 0) {
      cli::cli_abort(c(
        "Cannot import the json hierarchy: parent node{?s} {.val {unique(pending$from)}} missing.",
        i = "Node{?s} without a parent in the json: {.val {unique(pending$to)}}."
      ))
    }
    tree
  }
  .from_dt <- function(dt, root = NULL) {
    index <- level <- NULL
    if (!is.data.table(x = dt)) {
      cli::cli_abort(
        "The imported data must be a {.cls data.table} with columns {.val levels} and {.val labs}."
      )
    }
    if (ncol(dt) != 2) {
      cli::cli_abort(
        "The imported data must have exactly two columns: {.val levels} and {.val labs}."
      )
    }
    # setnames() modifies by reference; keep the user's column names
    dt <- copy(x = dt)
    setnames(x = dt, new = c("levels", "labs"))
    rr <- unique(unlist(strsplit(dt$levels, "")))
    if (!(length(rr) == 1 && rr == "@")) {
      cli::cli_abort(
        "The {.val levels} column must only consist of {.code @} characters."
      )
    }
    if (nrow(dt) == 0) {
      cli::cli_abort("The imported data must have at least one row.")
    }
    if (!isTRUE(dt$levels[1] == "@")) {
      cli::cli_abort(c(
        "The first row of the input must be the rootnode.",
        i = "Its first column must be a single {.code @}, the rootnode level."
      ))
    }
    n_roots <- sum(dt$levels == "@")
    if (n_roots != 1) {
      cli::cli_abort(c(
        "Exactly one rootnode is required, but {.val {n_roots}} rows are at the root level.",
        i = "Only the first row can serve as the rootnode."
      ))
    }
    dt$labs <- as.character(dt$labs)

    tree <- hier_create(root = dt$labs[1])
    if (nrow(dt) == 1) {
      tree <- .add_class(tree = tree)
      return(tree)
    }
    dt$level <- nchar(dt$levels)
    dt$index <- 1:nrow(dt)

    dt$todo <- TRUE
    dt$todo[1] <- FALSE

    while (sum(dt$todo) > 0) {
      row <- which(dt$todo)[1]
      code <- dt$labs[row]
      tmp <- dt[1:(row - 1)]
      candidates <- tmp[level == dt$level[row] - 1, index]
      # a node hangs below the last node one level above it
      if (length(candidates) == 0) {
        lev <- dt$level[row]
        cli::cli_abort(c(
          "No parent node found for the node {.val {code}}.",
          x = "Row {row} is at level {lev} but no node at level {lev - 1} precedes it."
        ))
      }
      parent <- dt$labs[max(candidates)]
      tree <- .add_nodes(
        tree = tree,
        new = data.table(root = parent, leaf = code, level = dt$level[row])
      )
      dt$todo[row] <- FALSE
    }
    tree
  }
  .from_argus <- function(df, root = NULL) {
    if (!is.data.frame(df) || !identical(attributes(df)$hier_format, "argus")) {
      cli::cli_abort(c(
        "The {.arg inp} for {.code from = \"argus\"} must be a data.frame created by {.code hier_convert(as = \"argus\")}.",
        i = "Pass the object itself, not a copy that lost its {.code hier_format} attribute."
      ))
    }
    return(.from_dt(dt = data.table(df), root = root))
  }
  .from_code <- function(code, root = NULL) {
    tree <- NULL
    if (
      !is.character(code) ||
        !identical(attributes(code)$hier_convert, TRUE) ||
        !identical(attributes(code)$hier_format, "code")
    ) {
      cli::cli_abort(c(
        "The {.arg inp} for {.code from = \"code\"} must be created by {.code hier_convert(as = \"code\")}.",
        i = "Pass the object itself, not a copy that lost its {.code hier_format} attribute."
      ))
    }
    code <- glue::glue_collapse(x = code[-c(1, length(code))], sep = ";")
    eval(parse(text = code))
    return(tree)
  }
  .from_hrc <- function(hrc, root = NULL) {
    if (!file.exists(hrc)) {
      cli::cli_abort("The file {.path {hrc}} does not exist.")
    }
    txt <- tryCatch(readLines(hrc, warn = FALSE), error = function(e) e)
    if (inherits(txt, "error")) {
      cli::cli_abort("File {hrc} could not be read")
    }
    dt <- data.table(inp = txt)
    dt$inp <- as.character(glue::glue("@{dt$inp}"))

    # compute levels and names
    rr <- strsplit(dt$inp, "@")
    dt$level <- vapply(
      rr,
      function(x) {
        strrep("@", length(x))
      },
      character(1)
    )
    dt$names <- sapply(rr, function(x) {
      trimws(x = tail(x, 1), which = "both")
    })

    dt$inp <- NULL

    if (is.null(root)) {
      root <- "Total"
    }
    dt <- rbind(
      data.table(
        level = "@",
        names = root
      ),
      dt
    )
    return(.from_dt(dt = dt, root = NULL))
  }
  .from_sdc <- function(inp) {
    if (!is.list(inp) || !identical(attributes(inp)$hier_format, "sdc")) {
      cli::cli_abort(c(
        "The {.arg inp} for {.code from = \"sdc\"} must be created by {.code hier_convert(as = \"sdc\")}.",
        i = "Pass the object itself, not a copy that lost its {.code hier_format} attribute."
      ))
    }

    dt <- data.table(
      levels = inp$codes$level,
      labs = inp$codes$orig
    )
    dt$levels <- vapply(
      seq_len(nrow(dt)),
      function(x) {
        strrep("@", dt$levels[x])
      },
      character(1)
    )

    tree <- .from_dt(dt = dt)
    bogus <- inp$bogus
    if (!is.null(bogus$bogus_codes)) {
      for (i in seq_len(length(bogus$bogus_codes))) {
        tree <- .add_nodes(
          tree = tree,
          new = data.table(
            root = bogus$bogus_parents[i],
            leaf = bogus$bogus_codes[i],
            level = tree$level[tree$leaf == bogus$bogus_parents[i]] + 1
          )
        )
      }
      # if the object records the original children of the bogus codes
      # (bogus_children), move them back and recompute all levels
      if (!is.null(bogus$bogus_children)) {
        for (b in names(bogus$bogus_children)) {
          for (k in bogus$bogus_children[[b]]) {
            tree$root[tree$leaf == k] <- b
          }
        }
        # recompute the shifted levels top down
        lvl <- rep(NA_real_, nrow(tree))
        lvl[tree$root == tree$leaf] <- 1
        repeat {
          na <- which(is.na(lvl))
          if (length(na) == 0) {
            break
          }
          ready <- tree$root[na] %in% tree$leaf
          if (!any(ready)) {
            cli::cli_abort("Cannot recompute the levels of the sdc hierarchy.")
          }
          lvl[na[ready]] <- lvl[match(tree$root[na[ready]], tree$leaf)] + 1
        }
        tree$level <- lvl
      }
    }
    return(tree)
  }

  if (!is_scalar_logical(x = keep_order)) {
    cli::cli_abort("Argument {.arg keep_order} must be a single logical value.")
  }
  if (
    !is_scalar_character(x = from) ||
      !(from %in% c("json", "df", "dt", "argus", "hrc", "code", "sdc"))
  ) {
    cli::cli_abort(
      'Argument {.arg from} must be one of {.val json}, {.val df}, {.val dt}, {.val argus}, {.val hrc}, {.val code} or {.val sdc}.'
    )
  }
  if (!is.null(root) && !is_scalar_character(x = root)) {
    cli::cli_abort("Argument {.arg root} must be a single character string.")
  }

  if (from == "json") {
    tree <- .from_json(json = inp, root = root)
  }
  if (from %in% c("df", "dt")) {
    if (from == "df") {
      inp <- as.data.table(x = inp)
    }
    tree <- .from_dt(dt = inp)
  }
  if (from == "argus") {
    tree <- .from_argus(df = inp)
  }
  if (from == "code") {
    tree <- .from_code(code = inp)
  }
  if (from == "hrc") {
    tree <- .from_hrc(hrc = inp, root = root)
  }
  if (from == "sdc") {
    tree <- .from_sdc(inp = inp)
  }

  if (!keep_order) {
    tree <- .sort(tree = tree)
  }
  .is_valid(tree = tree)
  return(.add_class(tree = tree))
}
