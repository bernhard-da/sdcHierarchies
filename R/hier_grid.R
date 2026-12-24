#' Compute a grid given different hierarchies
#'
#' This function returns a `data.table` containing all possible combinations of
#' codes from one or more hierarchy objects. This is useful to compute *"complete"*
#' tables for SDC purposes.
#'
#' @param ... one or more hierarchy objects created with [hier_create()] or
#' [hier_compute()]
#' @param add_dups scalar logical defining if bogus codes (nodes that are the
#' only child of their parent) should be included. If `FALSE`, redundant codes
#' are removed; the argument `drop` defines which ones.
#' @param drop character scalar defining which codes are removed when
#' `add_dups = FALSE`. `"bogus"` (the default) removes the bogus codes
#' themselves, the codes that [hier_info()] flags as `is_bogus`; their parents
#' are kept and cover the same data. The default codes, levels and `cell_id`
#' are computed on the tree without the removed codes, so that they match the
#' codes of [hier_convert()] with `as = "sdc"`. `"parents"` removes the parents
#' of the bogus codes instead, so that the grid keeps the most granular leaves;
#' the rootnode is never removed, if it has a single child, the chain of single
#' children below it is removed instead. Its default codes, levels and
#' `cell_id` are computed on the full tree, they do not refer to a reduced
#' tree. Ignored if `add_dups = TRUE`.
#' @param add_levs scalar logical defining if numerical levels for each code should
#' be appended to the output.
#' @param add_default_codes scalar logical defining if standardized level codes
#' should be additionally returned.
#' @param add_contributing_cells logical: if `TRUE`, two columns are added:
#' `leaf_id` (a unique integer for terminal leaf combinations; a code that
#' stands in for a removed bogus code carries the `leaf_id` of the leaf it
#' stands in for) and `contributing_leaf_ids` (a list-column of integers
#' representing all terminal leaves contributing to that cell).
#'
#' @return a `data.table` featuring:
#' * `v{n}`: columns for each hierarchy object.
#' * `cell_id`: a unique string identifier created by concatenating default codes.
#' * `levs_v{n}`: (optional) numerical hierarchy levels.
#' * `default_v{n}`: (optional) standardized level codes.
#' * `leaf_id`: (optional) unique integer for base/terminal cells.
#' * `contributing_leaf_ids`: (optional) integer vectors for aggregation.
#'
#' With `add_dups = FALSE` and `drop = "bogus"`, `cell_id`, `levs_v{n}` and
#' `default_v{n}` refer to the tree without the removed codes, the same tree
#' [hier_convert()] computes the codes of `as = "sdc"` on; with
#' `drop = "parents"` they refer to the full tree.
#'
#' @md
#' @export
#' @examples
#' # Define hierarchies with some "bogus" codes
#' h1 <- hier_create("Total", nodes = LETTERS[1:3])
#' h1 <- hier_add(h1, root = "A", nodes = "a1")
#' h1 <- hier_add(h1, root = "a1", nodes = "aa1")
#'
#' h2 <- hier_create("Total", letters[1:5])
#' h2 <- hier_add(h2, root = "b", nodes = "b1")
#' h2 <- hier_add(h2, root = "d", nodes = "d1")
#'
#' # Standard grid with all codes
#' hier_grid(h1, h2)
#'
#' # Grid without bogus codes
#' # h1: `a1` and `aa1` (the only children of `A` and `a1`) are removed,
#' # their parent `A` stays in the grid and covers the same data
#' # h2: `b1` and `d1` are removed
#' hier_grid(h1, h2, add_dups = FALSE)
#'
#' # or remove the parents instead, keeping the most granular leaves:
#' # `A` is replaced by `aa1`, `b` and `d` by `b1` and `d1`
#' hier_grid(h1, h2, add_dups = FALSE, drop = "parents")
#'
#' # Advanced grid with contributing indices
#' # The 'cell_id' will be a concatenated string like '0000000'
#' # The 'contributing_leaf_ids' column allows for high-speed aggregation
#' # and/or matching with micro-data (for an example see `?hier_create_ids()`)
#' hier_grid(h1, h2,
#'   add_dups = FALSE,
#'   add_contributing_cells = TRUE
#' )
hier_grid <- function(
  ...,
  add_dups = TRUE,
  drop = "bogus",
  add_levs = FALSE,
  add_default_codes = FALSE,
  add_contributing_cells = FALSE
) {
  name <- NULL
  args <- list(...)

  # validate inputs
  if (length(args) == 0) {
    cli::cli_abort("No arguments were provided.")
  }

  logicals <- list(
    add_dups = add_dups,
    add_levs = add_levs,
    add_default_codes = add_default_codes,
    add_contributing_cells = add_contributing_cells
  )
  for (n in names(logicals)) {
    val <- logicals[[n]]
    if (!is.logical(val) || length(val) != 1 || is.na(val)) {
      cli::cli_abort("Argument {.arg {n}} must be a scalar logical.")
    }
  }

  # drop only matters when add_dups = FALSE
  if (!add_dups) {
    if (
      !is.character(drop) ||
        length(drop) != 1 ||
        is.na(drop) ||
        !(drop %in% c("bogus", "parents"))
    ) {
      cli::cli_abort(
        'Argument {.arg drop} must be one of "bogus" or "parents".'
      )
    }
  }

  is_hier <- vapply(
    args,
    inherits,
    what = "sdc_hierarchy",
    FUN.VALUE = logical(1)
  )
  if (!all(is_hier)) {
    cli::cli_abort("Arg {which(!is_hier)[[1]]} is not a hierarchy.")
  }

  # extract data and prepare req. objects
  leaf_maps <- list()
  rep_maps <- vector("list", length(args))
  code_maps <- list()
  dim_sizes <- integer(length(args))
  terminal_sets <- list()

  out <- lapply(seq_along(args), function(i) {
    x <- args[[i]]
    idx <- rcpp_get_sort_order(tree = x)
    code_maps[[i]] <<- hier_codes(tree = x)
    raw_leaves <- rcpp_get_leaves_list(tree = x)

    terminals <- sort(unique(unlist(raw_leaves)), method = "radix")
    terminal_sets[[i]] <<- terminals
    dim_sizes[i] <<- length(terminals)
    leaf_maps[[i]] <<- lapply(raw_leaves, function(l) match(l, terminals))

    dt <- data.table(
      name = x$leaf[idx],
      level = as.integer(x$level[idx])
    )

    if (!add_dups) {
      bctx <- .bogus_context(tree = x)
      if (drop == "bogus") {
        to_drop <- bctx$bogus
        if (length(to_drop) > 0) {
          # number the codes on the tree without the bogus codes,
          # matching hier_convert(as = "sdc")
          reduced <- .drop_bogus(tree = x, info = bctx$info, bogus = to_drop)
          code_maps[[i]] <<- hier_codes(tree = reduced)
          # level is a column, declared for data.table NSE (R CMD check)
          level <- NULL
          dt[, level := as.integer(reduced$level[match(name, reduced$leaf)])]
        }
      } else {
        to_drop <- .parents_to_drop(tree = x, parents = bctx$parents)
      }
      dt <- dt[!(name %in% to_drop)]

      # a code whose subtree is a single chain stands for its one raw
      # leaf; the stand-in takes its place in the leaf id space
      rep_maps[[i]] <<- vapply(
        raw_leaves,
        function(l) if (length(l) == 1L) l else NA_character_,
        character(1)
      )
    }
    dt
  })

  # create grid
  grid_list <- lapply(out, function(x) x$name)
  codes <- as.data.table(x = expand.grid(grid_list, stringsAsFactors = FALSE))
  setnames(x = codes, new = glue::glue("v{seq_along(args)}"))

  # pre-calculate cell_id (~strID for sdcTable)
  def_cols_list <- lapply(seq_along(args), function(i) {
    code_maps[[i]][codes[[glue::glue("v{i}")]]]
  })

  data.table::set(
    x = codes,
    j = "cell_id",
    value = do.call(paste, c(def_cols_list, sep = ""))
  )

  # add levels
  if (add_levs) {
    for (i in seq_along(out)) {
      # Use match to ensure levels correlate with potentially filtered names
      lev_vec <- out[[i]]$level[
        match(codes[[glue::glue("v{i}")]], out[[i]]$name)
      ]
      data.table::set(
        x = codes,
        j = glue::glue("levs_v{i}"),
        value = lev_vec
      )
    }
  }

  # add default_codes
  if (add_default_codes) {
    for (i in seq_along(args)) {
      data.table::set(
        x = codes,
        j = glue::glue("default_v{i}"),
        value = def_cols_list[[i]]
      )
    }
  }

  # assign leaf_id
  multipliers <- c(1, cumprod(dim_sizes[-length(dim_sizes)]))
  local_indices <- matrix(0L, nrow = nrow(codes), ncol = length(args))
  is_terminal_row <- matrix(FALSE, nrow = nrow(codes), ncol = length(args))

  for (i in seq_along(args)) {
    v_name <- codes[[glue::glue("v{i}")]]
    if (!is.null(rep_maps[[i]])) {
      # stand-ins for the dropped codes carry the id of the leaf they
      # stand for; all other codes map to NA
      v_name <- unname(rep_maps[[i]][v_name])
    }
    local_indices[, i] <- match(v_name, terminal_sets[[i]])
    is_terminal_row[, i] <- !is.na(local_indices[, i])
  }

  all_terminal <- rowSums(is_terminal_row) == length(args)
  leaf_ids <- rep(NA_integer_, nrow(codes))
  if (any(all_terminal)) {
    leaf_ids[all_terminal] <- as.integer(
      (local_indices[all_terminal, , drop = FALSE] - 1) %*% multipliers + 1
    )
  }
  data.table::set(
    x = codes,
    j = "leaf_id",
    value = leaf_ids
  )

  # add contributing leaf ids
  if (add_contributing_cells) {
    data.table::set(
      x = codes,
      j = "contributing_leaf_ids",
      value = .contributing_leaf_ids(
        grid_list = grid_list,
        leaf_maps = leaf_maps,
        multipliers = multipliers
      )
    )
  }
  return(codes)
}

# the codes to drop for drop = "parents": the parents of the bogus codes,
# but never the rootnode (its single-child chain is dropped instead)
.parents_to_drop <- function(tree, parents) {
  rn <- .rootnode(tree = tree)
  if (!rn %in% parents) {
    return(parents)
  }
  # root and leaf are columns, declared for data.table NSE (R CMD check)
  root <- leaf <- NULL
  edges <- tree[root != leaf]
  kids <- split(edges$leaf, edges$root)
  chain <- character()
  cur <- rn
  while (cur %in% names(kids) && length(kids[[cur]]) == 1L) {
    cur <- kids[[cur]]
    chain <- c(chain, cur)
  }
  unique(c(setdiff(parents, rn), chain))
}

# the ids of all leaves that contribute to every row of the grid
#
# a leaf id is 1 + sum over the dimensions of (position of the leaf within its
# own dimension - 1) * multiplier, so the ids contributing to one row are the
# sums of one vector of offsets per dimension. The column can therefore be
# built dimension by dimension - each pass multiplies the number of entries by
# the number of leaves below the code of that row - instead of row by row,
# where every row would have to set up its own expansion.
.contributing_leaf_ids <- function(grid_list, leaf_maps, multipliers) {
  nr_dims <- length(grid_list)
  nr_codes <- lengths(grid_list)
  nr_rows <- prod(as.numeric(nr_codes))

  # every row starts out with a single offset of zero, which is multiplied up
  # dimension by dimension
  offsets <- numeric(nr_rows)
  nr_per_row <- rep(1L, nr_rows)

  for (i in seq_len(nr_dims)) {
    # the leaves below the codes of this dimension, as offsets within the final
    # ids and in the order in which the codes appear in the grid; the offsets
    # stay doubles, as the ids are computed in doubles before being turned into
    # integers
    pos <- match(grid_list[[i]], names(leaf_maps[[i]]))
    if (anyNA(pos)) {
      cli::cli_abort(
        "Not all codes of the grid are available in the hierarchy."
      )
    }
    mult <- as.numeric(multipliers[[i]])
    offs <- lapply(leaf_maps[[i]][pos], function(p) (p - 1) * mult)
    nr_offs <- lengths(offs)
    start_offs <- cumsum(nr_offs) - nr_offs
    flat_offs <- unlist(offs, use.names = FALSE)

    # which code of this dimension a row holds: expand.grid() repeats the codes
    # of the first dimension the slowest and runs through the ones of the last
    # dimension the fastest
    code_of_row <- rep(
      seq_len(nr_codes[[i]]),
      each = as.integer(prod(nr_codes[seq_len(i - 1L)])),
      times = as.integer(prod(nr_codes[-seq_len(i)]))
    )
    nr_this <- nr_offs[code_of_row]

    # the offsets of this dimension, concatenated over the rows
    this <- flat_offs[
      sequence(nr_this) + rep(start_offs[code_of_row], times = nr_this)
    ]

    nr_next <- as.numeric(nr_per_row) * nr_this
    if (sum(nr_next) > .Machine$integer.max) {
      cli::cli_abort(
        "The grid has more contributing leaves than can be held in memory."
      )
    }
    nr_next <- as.integer(nr_next)

    # within a row, the offsets that are already there vary the fastest and the
    # ones of this dimension the slowest, which is the order expand.grid() uses;
    # that means the block of the row has to run through once per offset of this
    # dimension, while every offset of this dimension is repeated as many times
    # as the block of the row is long
    new <- rep(this, times = rep(nr_per_row, times = nr_this))
    if (any(nr_per_row > 1L)) {
      start <- cumsum(nr_per_row) - nr_per_row
      new <- new +
        offsets[
          rep(start, times = nr_next) +
            (sequence(nr_next) - 1L) %% rep(nr_per_row, times = nr_next) +
            1L
        ]
    } else {
      new <- new + rep(offsets, times = nr_this)
    }

    offsets <- new
    nr_per_row <- nr_next
  }

  offsets <- as.integer(offsets + 1)

  # into one vector per row of the grid: the entries of a row follow each other,
  # so its range is all that is needed to cut it out - splitting by a factor
  # instead would have to look up every entry again, which costs more than the
  # split itself
  ends <- cumsum(nr_per_row)
  starts <- c(1L, ends[seq_len(length(nr_per_row) - 1L)] + 1L)
  unname(Map(
    function(from, to) {
      if (to >= from) offsets[from:to] else integer(0)
    },
    starts,
    ends
  ))
}
