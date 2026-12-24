# sdcHierarchies 0.25.0

## Bugfixes

- Input validation of the exported functions now aborts with `cli` .
- `hier_import()` rejects objects without a `hier_format` attribute and
  fails informatively on `@`-format input that used to build trees with
  dropped or duplicated nodes.
- `hier_create()` requires a single `root` .
- `hier_create()`, `hier_add()` and `hier_rename()` reject `NA` in
  `root`/`nodes` (the string `"NA"` is valid, though).
- `hier_nodenames(root = ...)` returns the same pre-order as the no-root
  path; it used to walk the subtree breadth-first.
- `hier_match()` deduplicates `nodes` (duplicates used to fail) and
  reports the nodes it did not find.
- `hier_convert(as = "json")` escapes quotes, backslashes and control
  characters in node names and selects the root row by content;
  `hier_import(from = "json")` imports nodes in given order.
- `hier_grid(add_dups = FALSE)` removes exactly the bogus codes that
  `hier_info()` flags as `is_bogus` and numbers `default_v*`, `levs_v*`
  and `cell_id` on the simplified (collapsed) tree, so grid and sdc
  format agree. The `cell_id` values change for hierarchies with bogus
  codes; `drop = "parents"` keeps the old numbering.
- Round trips now reconstruct the hierarchy exactly:
  `hier_convert(as = "sdc")` re-attaches the children of a removed bogus
  code to its nearest remaining ancestor and records them in
  `bogus$bogus_children`, from which `hier_import(from = "sdc")`
  restores them. Objects without the new field keep the previous
  behaviour.
- `hier_import()` no longer renames the columns of a `data.table` passed
  with `from = "dt"`.
- `hier_compute()` reports the missing elements for empty `inp` vectors
  instead of a misleading "root must not be NA" error.
- `hier_create_ids()` rejects duplicated dimension names and
  non-hierarchy elements of `dims` with informative messages.
- `hier_vignette()` no longer crashes in sessions without a browser.

## Features

- `hier_grid()` gained the argument `drop`, which selects what
  `add_dups = FALSE` removes: the bogus codes themselves (`"bogus"`, the
  default) or their parents (`"parents"`).
- `hier_export(as = "json")` gained `embed_root = TRUE`, which writes
  the root name into the file as a wrapper object;
  `hier_import(from = "json")` accepts that wrapper as well as the bare
  array, so a file round trip keeps the root without the `root`
  argument. The default remains the bare array.

## App-Updates

- `hier_app()` was rewritten: it now uses `bslib` UI with sidebar
  layouts and a Help tab.
- The tree widget was improved:
  - it shows the whole hierarchy including the root
  - open/closed states survive updates
  - drag & drop is undoable
  - clicking a node no longer selects it
- New "Show Node Info" mode lists the `hier_info()` properties of a node
  picked in a sidebar selector.
- "Reset hierarchy" keeps the startup codes.
- A new "Start over" button drops codes and hierarchy.
- The Code tab gained a "Copy code" button and wraps long input vectors
  in the generated code.
- the Export tab required confirmation before it closes the app and
  names the returned object.
- the R-object export converts all promised formats now (the "df" format
  used to return the raw tree).
- Further fixes:
  - node names containing `/` survive drag & drop
  - resetting to an empty tree no longer crashes
  - `hier_app()` rejects an `x` that is neither a character vector nor a
    hierarchy.

## Documentation

- Roxygen corrections across `hier_import()`, `hier_compute()`,
  `hier_export()`, `hier_convert()`, `hier_info()`, `hier_codes()`,
  `hier_match()` and `hier_grid()`; the `hier_import()` example runs now
  instead of failing.

## Packaging

- `shiny`, `shinyjs`, `shinyTree` and `htmltools` moved from Imports to
  Suggests, so packages built on `sdcHierarchies` (e.g. `sdcTable`) no
  longer pull in the `shiny` stack
- `hier_app()` aborts with an installation hint when a required app
  package is missing. The unused `shinythemes` dependency was removed.

## Internal

- The single-node lookups that `rcpp_info_batch()` replaced are gone.
  `hier_info()` derives this information within one pass and the removed
  functions had no caller left.

# sdcHierarchies 0.24.0

- Performance: `hier_info()` computes the information about all nodes of
  a hierarchy within one pass over the tree instead of one pass per
  node, which was quadratic in the number of nodes. The leaves below
  each node, which `hier_grid()` with `add_contributing_cells = TRUE`
  and `hier_create_ids()` use, are derived within one pass too.
- Performance: `hier_grid()` with `add_contributing_cells = TRUE` builds
  the column of contributing leaf ids dimension by dimension instead of
  row by row, where every row set up its own expansion of the leaves
  that contribute to it.
- Performance: `hier_codes()` numbered the children of a parent by
  looking each of them up in the tree on its own, and
  `.required_digits()` measured the width of a level in the same way;
  both now do their work within one pass per level. `hier_grid()` uses
  them once per dimension and `hier_convert()` uses them for its `code`
  and `sdc` formats.
- Bugfix: `hier_convert(as = "sdc")` gave up with
  `invalid 'times' argument` for hierarchies in which removing the bogus
  codes empties a whole level, which a long chain of single-child
  parents below a node with several children does. It now returns the
  codes, with `NA` for those nodes whose parent was removed which is the
  same it already returned for the shapes that did not break.
- Internal: the information that is derived from a tree (parents,
  children, levels, bogus codes and contributing codes) is now computed
  once by a tree index in `src/tree-index.cpp`; `rcpp_info_batch()`,
  `rcpp_contributing_leaves()`, `rcpp_get_leaves_list()` and
  `rcpp_is_bogus()` in `src/info-functions.cpp` are written against it.
  `hier_info()` uses `rcpp_info_batch()`, and the internal
  `rcpp_info()`, `rcpp_leafinfo()` and `rcpp_tree_to_matrix()` are gone,
  which had derived the same information again for a single node or in a
  shape nothing used.

# sdcHierarchies 0.23.2

- Improvement: no warnings when reading hrc-Files that have no final
  EOL.

# sdcHierarchies 0.23.1

- Bugfix: Return correct contributing nodes within `hier_info()`

# sdcHierarchies 0.23.0

- Feature: `hier_create_ids()`: Added this new utility to map microdata
  to hierarchical grid levels using high-performance integer-based
  indexing.
- Feture: enhanced `hier_grid()`:
  - Added the `add_contributing_cells` argument to enable faster data
    aggregation.
  - Improved the handling of "bogus" structures; setting
    `add_dups = FALSE` now correctly prunes redundant parent nodes
    across multiple dimensions.
- Feature: Performance improvements:
  - Refactored core tree-traversal logic in `Rcpp` code for significant
    speed improvements
  - Added new internal `Rcpp` utility functions
    (`rcpp_get_sort_order()`, `rcpp_tree_to_matrix()`,
    `rcpp_get_leaves_list()`) to improve leaf-node identification and
    path encoding.
- Bugfix: `hier_app()`: Fixed a synchronization bug in the `shinyTree`
  interface that occurred when collapsing or interacting with nodes.
- Update: Extended unit tests for `hier_grid()` to ensure stability
  across different edge cases.
- Update: Improved and extended the package vignette to cover new
  features.

# sdcHierarchies 0.22.0

- Performance improvements in `hier_codes()`

# sdcHierarchies 0.21.0

- allow to keep original-order of nodes in `hier_import()` via argument
  `keep_order`

# sdcHierarchies 0.20.0

- massive performance improvement in `hier_convert()`

# sdcHierarchies 0.19.4

- really return `NULL` in `hier_display()`

# sdcHierarchies 0.19.3

- bugfix in computation of bogus-codes

# sdcHierarchies 0.19.2

- update tests to reflect changes in `cli`-package

# sdcHierarchies 0.19.1

- fix: use original order in `hier_display()` and `hier_convert()`
- feature: new function `hier_codes()` returning a named vector of
  node-named and its standardized codes
- fix: correctly computing hierarchies from nested lists

# sdcHierarchies 0.19.0

- major performance improvements by rewriting utility-functions in Rcpp
- bugfix in `hier_app()` when exporting;
- feature: `hier_grid()` got new argument `add_default_codes`; if
  `TRUE`, columns containing standardized codes are automatically added

# sdcHierarchies 0.18.3

- bugfix when converting hierarchies to sdc-objects.

# sdcHierarchies 0.18.2

- fix warning when converting hierarchies to argus
- improve documentation

# sdcHierarchies 0.18.1

### Bugfixes

- remove `data.tree` from shiny app;
- other small fixes in the shiny-app

# sdcHierarchies 0.18

### Features

- new function `hier_grid()` that returns all combinations of levels
  (and optionally levels) of some hierarchies

### Bugfixes

- fix references to `hier_app()` in vignette

# sdcHierarchies 0.17

### Features

- `hier_match()` returns a mapping between original and default codes,
  fixing [~~issue
  #9~~](https://github.com/bernhard-da/sdcHierarchies/issues/9)
- `hier_to_tree()` returns a hierarchy in default format for any object
  created for example with `hier_convert()`, fixing [~~issue
  #10~~](https://github.com/bernhard-da/sdcHierarchies/issues/10)

### Bugfixes

- correctly compute default codes, fixing [~~issue
  #7~~](https://github.com/bernhard-da/sdcHierarchies/issues/7)
- correctly convert to `R` code, fixing [~~issue
  #8~~](https://github.com/bernhard-da/sdcHierarchies/issues/8)

# sdcHierarchies 0.16

- do not rely on `data.tree`
- examples for all exported function
- new function `hier_display()`
- harmonize function arguments
- first CRAN version

# sdcHierarchies 0.15

- preps for CRAN

# sdcHierarchies 0.14

- rename functions/methods to `hier_xxx()`
- improve documentation
- rewrite import of hrc-files from tau-argus in `hier_import`
- improve test coverage

# sdcHierarchies 0.13.2

- code style improves

# sdcHierarchies 0.13.1

- various fixes and improvements;
- rewrote `h_min_contributing_codes()`
- started to add unit-tests

# sdcHierarchies 0.13.0

- in `sdcHier_info()`, the codes really contributing to a given node are
  computed and returned
- `sdcHier_convert()` allows to return a `data.table`
- `sdcHier_convert()` allows to return a list object suitable for
  `sdcTable` (`format = "sdc"`)
- `sdcHier_import()` allows to create a hierarchy from a list-input
  created from `sdcHier_convert(..., format = "sdc")`

# sdcHierarchies 0.12.0

- continuous integration using travis
- check code is linted correctly
- building docs using pkgdown, site is
  [**here**](https://bernhard-da.github.io/sdcHierarchies/)

# sdcHierarchies 0.11.0

- `sdcHier_convert()` can now convert a hierarchy to the format
  tau-argus understands using `format='argus'`
- `sdcHier_export()` writes hierarchies in specific formats to disk
- `sdcHier_import()` gained the ability to return sdc hierarchies from
  `hrc`-files in tau-argus format as well as from code and json
- `sdcHier_info()` now shows the children of a node (if existing)
- `sdcHier()` gained the feature to export hierarchies as json-encoded
  strings and hrc-files suitable as input for tau-argus
- started with vignette that can be started with `sdcHier_vignette()`

# sdcHierarchies 0.10.0

- implement *undo*-feature in `sdcHier()`

# sdcHierarchies 0.9.0

- combine `dynHier()` and `fixedHier()` to `sdcHier()`

# sdcHierarchies 0.8.0

- `sdcHier_convert()` gained an argument `path` to write the output to a
  file
- new function `sdcHier_compute_fromList()` to create a hierarchy from a
  named list
- invisibly return results to avoid duplicated printing
- start with tabbed interface for shiny-apps

# sdcHierarchies 0.7.0

- some bugfixes
- removed argument `full_names` froms `sdcHier_compute()`
- show code to generated hierarchies in `dynHier()` and `fixedHier()`

# sdcHierarchies 0.6.0

- fixes for shiny-Apps `dynHier()` and `fixedHier()`
- renamed `dim_by_position()` to `sdcHier_compute()`
- `sdcHier_convert()` can output the required code to compute the
  hierarchy

# sdcHierarchies 0.5.0

- `sdcHier_convert()` can output the json-code
- fixes to documentation and shinyApps `dynHier()` and `fixedHier()`

# sdcHierarchies 0.4.0

- Functions (`sdcHier_create()`, `sdcHier_add()`, `sdcHier_delete()`,
  `sdcHier_rename()`, `sdcHier_info()`, `sdcHier_nodenames()` and
  `sdcHier_convert()`) dealing with creation and updating of nested
  hierarchies and extracting information have been added