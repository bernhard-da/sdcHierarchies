context(".shinytree_to_tree()")

# the shinyTree input is a nested list

test_that(".shinytree_to_tree() builds the tree from the nested list", {
  input <- list(A = list(), B = list())
  h <- sdcHierarchies:::.shinytree_to_tree(input, root = "Total")

  expected <- hier_create(root = "Total", nodes = c("A", "B"))
  expect_equal(h, expected)
})

test_that(".shinytree_to_tree() keeps node names intact", {
  # names containing "/" must survive the conversion
  input <- list(`a/b` = list(), c = list(), d = list(`e/f` = list()))
  h <- sdcHierarchies:::.shinytree_to_tree(input, root = "Total")

  expected <- hier_create(root = "Total", nodes = c("a/b", "c", "d"))
  expected <- hier_add(expected, root = "d", nodes = "e/f")
  expect_equal(h, expected)
})

test_that(".shinytree_to_tree() handles nested trees", {
  input <- list(
    A = list(a1 = list(a1x = list()), a2 = list()),
    B = list()
  )
  h <- sdcHierarchies:::.shinytree_to_tree(input, root = "Total")

  expected <- hier_create(root = "Total", nodes = c("A", "B"))
  expected <- hier_add(expected, root = "A", nodes = c("a1", "a2"))
  expected <- hier_add(expected, root = "a1", nodes = "a1x")
  expect_equal(h, expected)
})

test_that(".shinytree_to_tree() returns a root-only tree for empty input", {
  h <- sdcHierarchies:::.shinytree_to_tree(list(), root = "Total")

  expect_equal(h, hier_create(root = "Total"))
})

test_that(".shinytree_to_tree() survives special characters in names", {
  input <- list(`a"b` = list(), `back\\slash` = list())
  h <- sdcHierarchies:::.shinytree_to_tree(input, root = "root")

  expect_setequal(h$leaf, c("root", 'a"b', "back\\slash"))
})

test_that(".shinytree_to_tree() keeps the first occurrence of duplicates", {
  # duplicated names: the first one wins
  input <- list(A = list(x = list()), B = list(x = list()))
  h <- sdcHierarchies:::.shinytree_to_tree(input, root = "Total")

  expect_identical(h$root[h$leaf == "x"], "A")
})

test_that(".shinytree_to_tree() accepts the shinyTree 1.0.0 input shape", {
  # the widget reports leaves as 0 with state attributes
  a1 <- 0
  attr(a1, "stselected") <- TRUE
  attr(a1, "stopened") <- FALSE
  attr(a1, "id") <- "j1_4"
  input <- list(A = list(a1 = a1, a2 = 0), B = 0)
  h <- sdcHierarchies:::.shinytree_to_tree(input, root = "Total")

  expected <- hier_create(root = "Total", nodes = c("A", "B"))
  expected <- hier_add(expected, root = "A", nodes = c("a1", "a2"))
  expect_equal(h, expected)
})

test_that(".shinytree_to_tree() output round trips through json", {
  input <- list(A = list(a1 = list()), B = list())
  h <- sdcHierarchies:::.shinytree_to_tree(input, root = "Total")

  imp <- hier_import(hier_convert(h, as = "json"), from = "json")
  # compare the structure, not rows or attributes
  expect_setequal(imp$leaf, h$leaf)
  expect_identical(imp$root[imp$leaf == "A"], "Total")
  expect_identical(imp$root[imp$leaf == "B"], "Total")
  expect_identical(imp$root[imp$leaf == "a1"], "A")
  expect_identical(imp$level[imp$leaf == "a1"], 3)
})

context("widget wrap/unwrap helpers")

# the tree widget shows the whole hierarchy including the root

test_that(".widget_wrap() prepends the root as the only top-level node", {
  h <- hier_create(root = "Tot", nodes = c("A", "B"))
  js <- hier_convert(h, as = "json")
  nodes <- jsonlite::fromJSON(
    sdcHierarchies:::.widget_wrap(js),
    simplifyVector = FALSE
  )

  expect_length(nodes, 3L)
  # first node is the root, the only one hanging off the widget root
  expect_identical(nodes[[1L]]$id, "Tot")
  expect_identical(nodes[[1L]]$parent, "#")
  expect_identical(nodes[[1L]]$text, "Tot")
  # the former top-level nodes are re-parented under the root
  expect_identical(
    vapply(nodes[-1L], function(n) n$parent, ""),
    c("Tot", "Tot")
  )
  # the root is opened, like every node of the app's json
  expect_true(nodes[[1L]]$state$opened)
})

test_that(".widget_wrap() uses the totlev attribute as the root name", {
  h <- hier_create(root = "Overall", nodes = "A")
  nodes <- jsonlite::fromJSON(
    sdcHierarchies:::.widget_wrap(hier_convert(h, as = "json")),
    simplifyVector = FALSE
  )
  expect_identical(nodes[[1L]]$id, "Overall")

  # without the attribute the root argument is used
  js <- hier_convert(h, as = "json")
  attributes(js)$totlev <- NULL
  nodes <- jsonlite::fromJSON(
    sdcHierarchies:::.widget_wrap(js, root = "Fallback"),
    simplifyVector = FALSE
  )
  expect_identical(nodes[[1L]]$id, "Fallback")
  expect_identical(nodes[[2L]]$parent, "Fallback")
})

test_that(".widget_wrap() handles an empty tree", {
  js <- hier_convert(hier_create(root = "Tot"), as = "json")
  nodes <- jsonlite::fromJSON(
    sdcHierarchies:::.widget_wrap(js),
    simplifyVector = FALSE
  )
  expect_length(nodes, 1L)
  expect_identical(nodes[[1L]]$id, "Tot")
})

test_that(".widget_to_json() round trips the widget input", {
  h <- hier_create(root = "Tot", nodes = c("A", "B"))
  h <- hier_add(h, root = "A", nodes = "a1")

  # the widget input is a nested list of the wrapped tree
  input <- list(Tot = list(A = list(a1 = 0), B = 0))
  expect_identical(
    sdcHierarchies:::.widget_to_json(input),
    hier_convert(h, as = "json")
  )
})

test_that(".widget_to_json() strips widget state attributes", {
  # widget state attributes must not leak into the json
  a1 <- 0
  attr(a1, "stselected") <- TRUE
  attr(a1, "id") <- "j1_3"
  input <- structure(
    list(
      Tot = structure(
        list(A = structure(list(a1 = a1), stopened = TRUE)),
        id = "1"
      )
    ),
    stopened = TRUE
  )

  h <- hier_create(root = "Tot", nodes = "A")
  h <- hier_add(h, root = "A", nodes = "a1")
  expect_identical(
    sdcHierarchies:::.widget_to_json(input),
    hier_convert(h, as = "json")
  )
})

test_that(".widget_to_json() rejects a renamed or moved root", {
  # root renamed
  expect_null(
    sdcHierarchies:::.widget_to_json(
      list(NotTot = list(A = 0)),
      root = "Tot"
    )
  )

  # a node dragged up: two top-level nodes
  moved <- list(Tot = list(A = 0), B = 0)
  expect_null(sdcHierarchies:::.widget_to_json(moved, root = "Tot"))
  # and without an expected root the shape alone rejects it
  expect_null(sdcHierarchies:::.widget_to_json(moved))
})

test_that(".widget_to_json() handles a childless root (reported as 0)", {
  # a root without children arrives as a bare 0
  js <- hier_convert(hier_create(root = "Tot"), as = "json")
  expect_identical(
    sdcHierarchies:::.widget_to_json(list(Tot = 0), root = "Tot"),
    js
  )
})

# keeping the user's expanded branches across updates

# only the remembered expanded paths stay open

test_that(".widget_open_paths() records the root's own open state", {
  # the root's stopened sits on its value
  open_root <- structure(list(`1.` = 0), stopened = TRUE)
  expect_identical(
    sdcHierarchies:::.widget_open_paths(list(Tot = open_root)),
    list("Tot")
  )

  # open root with open branches: root path first
  leaf <- 0
  attr(leaf, "stopened") <- TRUE
  branch <- structure(list(`1.1.` = leaf), stopened = TRUE)
  root <- structure(list(`1.` = branch), stopened = TRUE)
  expect_identical(
    sdcHierarchies:::.widget_open_paths(list(Tot = root)),
    list("Tot", c("Tot", "1."), c("Tot", "1.", "1.1."))
  )

  # collapsed root: its path is absent
  root2 <- structure(list(`1.` = branch))
  expect_identical(
    sdcHierarchies:::.widget_open_paths(list(Tot = root2)),
    list(c("Tot", "1."), c("Tot", "1.", "1.1."))
  )
})

test_that(".widget_open_paths() extracts the expanded node paths", {
  # nested widget input; expanded nodes carry stopened = TRUE
  open <- 0
  attr(open, "stopened") <- TRUE
  closed <- 0
  input <- list(
    Tot = list(
      `1.` = structure(list(`1.1.` = open), stopened = TRUE),
      `2.` = closed
    )
  )
  # "1." and "1.1." are both expanded: both paths are recorded
  expect_identical(
    sdcHierarchies:::.widget_open_paths(input),
    list(c("Tot", "1."), c("Tot", "1.", "1.1."))
  )

  # no tree on screen yet (placeholder): nothing to remember
  expect_null(sdcHierarchies:::.widget_open_paths(NULL))
  expect_null(sdcHierarchies:::.widget_open_paths(list()))
  # a tree, but fully collapsed: an empty set, not NULL
  expect_identical(
    sdcHierarchies:::.widget_open_paths(list(Tot = list(`1.` = 0))),
    list()
  )
  # a childless root is remembered open
  expect_identical(
    sdcHierarchies:::.widget_open_paths(list(Tot = 0)),
    list("Tot")
  )
})

test_that(".widget_wrap() opens only the remembered paths", {
  h <- hier_create(root = "Tot", nodes = c("A", "B"))
  h <- hier_add(h, root = "A", nodes = "a1")
  js <- hier_convert(h, as = "json")

  # no remembered state: everything opens (the first tree)
  nodes <- jsonlite::fromJSON(
    sdcHierarchies:::.widget_wrap(js),
    simplifyVector = FALSE
  )
  expect_true(all(vapply(nodes, function(n) n$state$opened, TRUE)))

  # the root and "Tot > A" remembered: they open, B and a1 stay closed
  nodes <- jsonlite::fromJSON(
    sdcHierarchies:::.widget_wrap(js, open = list("Tot", c("Tot", "A"))),
    simplifyVector = FALSE
  )
  opened <- vapply(nodes, function(n) n$state$opened, TRUE)
  expect_identical(
    vapply(nodes, function(n) n$id, ""),
    c("Tot", "A", "B", "a1")
  )
  expect_identical(opened, c(TRUE, TRUE, FALSE, FALSE))
})

test_that(".widget_wrap() keeps a collapsed root collapsed", {
  # a collapsed root stays collapsed across an update
  h <- hier_create(root = "Tot", nodes = c("A", "B"))
  js <- hier_convert(h, as = "json")

  # only "Tot > A" remembered: the root stays closed
  nodes <- jsonlite::fromJSON(
    sdcHierarchies:::.widget_wrap(js, open = list(c("Tot", "A"))),
    simplifyVector = FALSE
  )
  opened <- vapply(nodes, function(n) n$state$opened, TRUE)
  expect_identical(
    vapply(nodes, function(n) n$id, ""),
    c("Tot", "A", "B")
  )
  expect_identical(opened, c(FALSE, TRUE, FALSE))

  # fully collapsed: everything closed, the root included
  nodes <- jsonlite::fromJSON(
    sdcHierarchies:::.widget_wrap(js, open = list()),
    simplifyVector = FALSE
  )
  expect_false(all(vapply(nodes, function(n) n$state$opened, TRUE)))
})

test_that("open paths survive a wrap/extract round trip", {
  # simulate the widget
  h <- hier_create(root = "Tot", nodes = c("A", "B"))
  h <- hier_add(h, root = "A", nodes = "a1")
  js <- hier_convert(h, as = "json")
  open <- list(c("Tot", "A"), c("Tot", "A", "a1"))

  wrapped <- jsonlite::fromJSON(
    sdcHierarchies:::.widget_wrap(js, open = open),
    simplifyVector = FALSE
  )
  # flat json -> nested input
  in_open <- function(path) {
    any(vapply(open, identical, logical(1), y = path))
  }
  to_nested <- function(rows, parent, prefix) {
    kids <- Filter(function(n) identical(n$parent, parent), rows)
    if (length(kids) == 0) {
      return(0)
    }
    out <- lapply(kids, function(n) {
      to_nested(rows, n$id, c(prefix, n$id))
    })
    names(out) <- vapply(kids, function(n) n$id, "")
    for (i in seq_along(kids)) {
      if (in_open(c(prefix, kids[[i]]$id))) {
        attr(out[[i]], "stopened") <- TRUE
      }
    }
    out
  }
  input <- setNames(list(to_nested(wrapped, "Tot", "Tot")), "Tot")
  expect_identical(sdcHierarchies:::.widget_open_paths(input), open)

  # an open root survives the round trip
  input_root <- input
  attr(input_root[[1L]], "stopened") <- TRUE
  expect_identical(
    sdcHierarchies:::.widget_open_paths(input_root),
    c(list("Tot"), open)
  )
})

context(".app_field_state()")

# the create view shows level fields one at a time

test_that(".app_field_state() treats NA and NULL as empty fields", {
  st <- sdcHierarchies:::.app_field_state(
    list(NA, NA, NA),
    n_max = 6,
    method = "len"
  )
  expect_identical(st$k, 0L)
  expect_identical(st$show, 1L)
  expect_null(st$clamp)
  expect_null(st$warning)

  st <- sdcHierarchies:::.app_field_state(
    list(NULL, NULL),
    n_max = 6,
    method = "len"
  )
  expect_identical(st$k, 0L)
  expect_identical(st$show, 1L)
})

test_that(".app_field_state() shows one more field while below the target", {
  st <- sdcHierarchies:::.app_field_state(
    list(2, NULL, NULL),
    n_max = 6,
    method = "len"
  )
  expect_identical(st$k, 1L)
  expect_identical(st$show, 2L)

  # endpos follows the same rule via the last entered position
  st <- sdcHierarchies:::.app_field_state(
    list(2, NA),
    n_max = 6,
    method = "endpos"
  )
  expect_identical(st$k, 1L)
  expect_identical(st$show, 2L)
})

test_that(".app_field_state() stops adding fields at the exact sum", {
  st <- sdcHierarchies:::.app_field_state(
    list(2, 2, 2),
    n_max = 6,
    method = "len"
  )
  expect_identical(st$k, 3L)
  expect_identical(st$show, 3L)
  expect_null(st$clamp)
  expect_null(st$warning)
})

test_that(".app_field_state() clamps an overshooting last field", {
  st <- sdcHierarchies:::.app_field_state(
    list(2, 2, 3),
    n_max = 6,
    method = "len"
  )
  expect_identical(st$k, 3L)
  expect_identical(st$show, 3L)
  expect_identical(st$clamp, list(field = 3L, value = 2))
  expect_match(st$warning, "Adjusted")
})

test_that(".app_field_state() reports when earlier fields leave no room", {
  st <- sdcHierarchies:::.app_field_state(
    list(3, 3, 3),
    n_max = 6,
    method = "len"
  )
  expect_identical(st$clamp, NULL)
  expect_identical(st$show, 3L)
  expect_match(st$warning, "add up")
})

test_that(".app_field_state() enforces increasing end positions", {
  st <- sdcHierarchies:::.app_field_state(
    list(2, 4, 6),
    n_max = 6,
    method = "endpos"
  )
  expect_null(st$warning)
  expect_identical(st$show, 3L)

  st <- sdcHierarchies:::.app_field_state(
    list(2, 1),
    n_max = 6,
    method = "endpos"
  )
  expect_match(st$warning, "increasing")
})

test_that(".app_field_state() clamps an end position past the longest code", {
  st <- sdcHierarchies:::.app_field_state(
    list(2, 9),
    n_max = 6,
    method = "endpos"
  )
  expect_identical(st$clamp, list(field = 2L, value = 6))
})

context(".app_spec_ok()")

# the create button activates only for exact specs

test_that(".app_spec_ok() accepts an exact len spec", {
  expect_true(sdcHierarchies:::.app_spec_ok(c(2, 2, 2), 6, "len"))
  expect_false(sdcHierarchies:::.app_spec_ok(c(2, 2), 6, "len"))
  expect_false(sdcHierarchies:::.app_spec_ok(c(2, 2, 3), 6, "len"))
})

test_that(".app_spec_ok() accepts only ordered endpos ending at the max", {
  expect_true(sdcHierarchies:::.app_spec_ok(c(2, 4, 6), 6, "endpos"))
  expect_false(sdcHierarchies:::.app_spec_ok(c(2, 1, 6), 6, "endpos"))
  expect_false(sdcHierarchies:::.app_spec_ok(c(2, 4), 6, "endpos"))
})

test_that(".app_spec_ok() rejects missing specs and unknown methods", {
  expect_false(sdcHierarchies:::.app_spec_ok(NULL, 6, "len"))
  expect_false(sdcHierarchies:::.app_spec_ok(c(2, 4, 6), 6, NULL))
})

context(".app_root_ok() and .app_error_message()")

# the create button only activates when hier_compute() can run

test_that(".app_root_ok() requires a root name when the total is not in the codes", {
  # the total is part of the codes: no root name needed
  expect_true(sdcHierarchies:::.app_root_ok("yes", NULL))
  expect_true(sdcHierarchies:::.app_root_ok("yes", ""))
  # the total is not part of the codes: a root name is required
  expect_true(sdcHierarchies:::.app_root_ok("no", "Tot"))
  expect_false(sdcHierarchies:::.app_root_ok("no", ""))
  expect_false(sdcHierarchies:::.app_root_ok("no", NULL))
  # radio not answered yet: the root name decides
  expect_true(sdcHierarchies:::.app_root_ok(NULL, "Tot"))
  expect_false(sdcHierarchies:::.app_root_ok(NULL, NULL))
})

test_that(".app_error_message() strips ansi codes from error messages", {
  # the dialog must show plain text
  cond <- simpleCondition("Top-level in first \033[34m2\033[39m chars")
  expect_identical(
    sdcHierarchies:::.app_error_message(cond),
    "Top-level in first 2 chars"
  )
})

test_that(".app_error_message() handles a real hier_compute() error", {
  err <- tryCatch(
    hier_compute(
      inp = c("11", "12", "21"),
      dim_spec = c(1, 1),
      root = NULL,
      method = "len"
    ),
    error = function(e) e
  )
  expect_s3_class(err, "error")
  msg <- sdcHierarchies:::.app_error_message(err)
  expect_match(msg, "Top-level")
  expect_false(grepl("\033", msg, fixed = TRUE))
})

context(".wrap_codes() and .app_code()")

# the code tab offers the R code that rebuilds the hierarchy

test_that(".wrap_codes() packs codes into indented lines", {
  lines <- sdcHierarchies:::.wrap_codes(c("11", "12"))
  expect_identical(lines, "  '11', '12'")

  many <- as.character(1:30)
  lines <- sdcHierarchies:::.wrap_codes(many)
  expect_true(all(nchar(lines) <= 72))
  expect_true(all(grepl("^  ", lines)))
  # every code appears exactly once, in order
  joined <- paste(lines, collapse = " ")
  toks <- regmatches(joined, gregexpr("'[^']*'", joined))[[1]]
  expect_identical(toks, paste0("'", many, "'"))
})

test_that(".wrap_codes() keeps an over-long single code on its own line", {
  # a single code too long to share a line
  long_code <- strrep("x", 65)
  lines <- sdcHierarchies:::.wrap_codes(c("11", long_code))
  expect_length(lines, 2)
})

test_that(".app_code() generates code that rebuilds the hierarchy", {
  codes <- c("11", "12", "21", "22")
  code <- sdcHierarchies:::.app_code(
    codes,
    spec = c(1, 1),
    root = "Total",
    method = "len"
  )
  src <- paste(code, collapse = "\n")
  expect_match(src, "library\\(sdcHierarchies\\)")
  expect_match(src, "dim_spec = c\\(1, 1\\)")
  expect_match(src, "root = 'Total'")

  env <- new.env()
  eval(parse(text = src), envir = env)
  expected <- hier_compute(
    inp = codes,
    dim_spec = c(1, 1),
    root = "Total",
    method = "len"
  )
  expect_equal(env$d, expected)
})

test_that(".app_code() writes a NULL root as NULL", {
  code <- sdcHierarchies:::.app_code(c("11", "12", "21"), c(1, 1), NULL, "len")
  expect_match(paste(code, collapse = "\n"), "root = NULL,")
})

test_that(".app_code() escapes quotes and backslashes in codes and root", {
  codes <- c("11", "a'b", "c\\d")
  code <- sdcHierarchies:::.app_code(
    codes,
    spec = c(1, 2),
    root = "O'Neil",
    method = "len"
  )
  src <- paste(code, collapse = "\n")
  env <- new.env()
  eval(parse(text = src), envir = env)
  expect_equal(
    env$d,
    hier_compute(
      inp = codes,
      dim_spec = c(1, 2),
      root = "O'Neil",
      method = "len"
    )
  )
})

test_that(".app_code() wraps many codes into a valid multi-line call", {
  # wrapped lines must end in a comma for the c(...) call to parse
  codes <- sprintf("%04d", 1:40)
  code <- sdcHierarchies:::.app_code(
    codes,
    spec = c(2, 2),
    root = NULL,
    method = "len"
  )
  src <- paste(code, collapse = "\n")
  # the codes span more than one line
  expect_gt(sum(grepl("^  '", code)), 1L)
  env <- new.env()
  eval(parse(text = src), envir = env)
  expected <- hier_compute(
    inp = codes,
    dim_spec = c(2, 2),
    root = NULL,
    method = "len"
  )
  expect_equal(env$d, expected)
})

# export format mapping

# the df download used to compare against "data.frame"
test_that(".app_export_ext() maps the export formats to file extensions", {
  expect_identical(.app_export_ext("df"), ".csv")
  expect_identical(.app_export_ext("argus"), ".hrc")
  expect_identical(.app_export_ext("code"), ".R")
  expect_identical(.app_export_ext("json"), ".json")
  expect_identical(.app_export_ext("node"), ".rds")
  expect_identical(.app_export_ext("sdc"), ".rds")
  # unknown formats carry no extension (paste0() drops NULL silently)
  expect_null(.app_export_ext("nope"))
})

# the format choices and the dialog share their labels
test_that(".app_export_choices() pairs readable labels with format keys", {
  expect_identical(
    .app_export_choices(),
    c(
      "sdcHierarchy" = "node",
      "data.frame suitable for sdcTable" = "df",
      "hrc-file for tau-Argus" = "argus",
      "json-encoded string" = "json",
      "a list suitable for sdcTable" = "sdc"
    )
  )
})

test_that(".app_export_return_text() names what the app returns", {
  expect_identical(
    .app_export_return_text("node"),
    "The app closes and returns the sdcHierarchy to the R call that started it."
  )
  # the leading article of the label is dropped
  expect_identical(
    .app_export_return_text("sdc"),
    "The app closes and returns the list suitable for sdcTable to the R call that started it."
  )
  # unknown formats fall back to the key itself
  expect_identical(
    .app_export_return_text("nope"),
    "The app closes and returns the nope to the R call that started it."
  )
})

# node info display (mod_info)

test_that(".app_node_info_text() formats hier_info() for display", {
  h <- hier_create(root = "Tot")
  h <- hier_add(h, root = "Tot", nodes = c("1.", "2."))
  h <- hier_add(h, root = "1.", nodes = c("1.1.", "1.2."))
  txt <- sdcHierarchies:::.app_node_info_text(hier_info(h, nodes = "1.1."))
  expect_true(any(txt == "Node: 1.1."))
  expect_true(any(txt == "Parent: 1."))
  expect_true(any(txt == "Siblings: 1.2."))
  expect_true(any(txt == "Children: (none)"))
  expect_true(any(txt == "Leaf: yes"))
  expect_true(any(txt == "Root node: no"))
  expect_true(any(txt == "Level: 3"))
  # a root node reports itself
  txt_root <- sdcHierarchies:::.app_node_info_text(
    hier_info(h, nodes = "Tot")
  )
  expect_true(any(txt_root == "Root node: yes"))
  expect_true(any(txt_root == "Children: 1., 2."))
  # empty sibling lists render as (none)
  expect_true(any(txt_root == "Siblings: (none)"))
})

context("hier_app() entry points")

# the argument checks fire before the app is launched

test_that("hier_app() rejects arguments that are neither codes nor a hierarchy", {
  expect_error(hier_app(42), "character vector or a hierarchy object")
  expect_error(hier_app(list("11")), "character vector or a hierarchy object")
})

test_that("hier_app() rejects an empty character vector", {
  expect_error(hier_app(character(0)), "empty")
})

test_that("hier_app() without x starts with an empty hierarchy", {
  local_mock_run_app()
  expect_no_error(hier_app())
  # the app starts with an empty hierarchy
  expect_s3_class(shiny::getShinyOption(".data"), "sdc_hierarchy")
})

test_that("hier_app() passes codes and hierarchy objects through", {
  local_mock_run_app()
  codes <- c("11", "12", "21")
  expect_no_error(hier_app(codes))
  expect_identical(shiny::getShinyOption(".data"), codes)
  h <- hier_create(root = "Total", nodes = c("a", "b"))
  expect_no_error(hier_app(x = h))
  expect_identical(shiny::getShinyOption(".data"), h)
})

context("hier_app() create view (testServer)")

# end-to-end through the app server

test_that("the create view computes len specs and gates the button", {
  app_dir <- setup_app_test()
  shiny::testServer(app_dir, {
    session$setInputs(method = "len")
    session$setInputs(pos1 = 2)
    session$setInputs(pos2 = 2)
    session$setInputs(pos3 = 2)
    expect_identical(specs(), c(2, 2, 2))
    expect_true(sdcHierarchies:::.app_spec_ok(
      specs(),
      max_nchar(),
      input$method
    ))

    # an incomplete spec does not gate the button on
    session$setInputs(pos3 = NULL)
    expect_identical(specs(), c(2, 2))
    expect_false(sdcHierarchies:::.app_spec_ok(
      specs(),
      max_nchar(),
      input$method
    ))
  })
})

test_that("the start-over button drops codes and hierarchy", {
  app_dir <- setup_app_test()
  shiny::testServer(app_dir, {
    # build a hierarchy first
    create_hierarchy(session)
    expect_false(is.null(json()))

    # a successful computation lands in the modify view directly
    expect_true(modify_mode())
    session$setInputs(btn_scratch_modify = 1)
    # codes and hierarchy are dropped
    expect_identical(data(), character(0))
    expect_identical(json(), hier_convert(hier_create(), as = "json"))
    expect_true(modify_mode())
    expect_null(code_import())
    # the Code tab regenerates the code of the empty hierarchy
    expect_match(paste(code_modify(), collapse = "\n"), "hier_create")

    # ... and from the create view (same state)
    session$setInputs(btn_scratch_create = 1)
    expect_identical(data(), character(0))
    expect_identical(json(), hier_convert(hier_create(), as = "json"))
  })
})

test_that("is_empty_tree() recognises the attributed empty tree", {
  app_dir <- setup_app_test()
  shiny::testServer(app_dir, {
    # before anything is built there is no json at all: not "empty"
    expect_null(json())
    expect_false(is_empty_tree())

    # build a hierarchy first: not empty
    create_hierarchy(session)
    expect_false(is_empty_tree())

    # the check must not be fooled by attributes
    session$setInputs(btn_scratch_create = 1)
    expect_identical(as.character(json()), "[]")
    expect_true(is_empty_tree())
  })
})

test_that("the reset-hierarchy button keeps the codes", {
  app_dir <- setup_app_test()
  shiny::testServer(app_dir, {
    # build a hierarchy and switch to the modify view
    create_hierarchy(session)
    expect_true(modify_mode())

    # reset drops the hierarchy but keeps the codes
    session$setInputs(btn_reset = 1)
    expect_identical(data(), yae_h)
    expect_null(json())
    expect_null(json_prev())
    expect_false(modify_mode())

    # compute anew with the codes still in place
    session$setInputs(create_hier = 1)
    expect_false(is.null(json()))
  })
})

context("hier_app() export conversion")

# the R-object export converts according to the selected format
test_that(".app_export_convert() converts to the promised format", {
  h <- hier_create(root = "Tot")
  h <- hier_add(h, root = "Tot", nodes = c("1.", "2."))
  h <- hier_add(h, root = "1.", nodes = c("1.1.", "1.2."))

  df <- sdcHierarchies:::.app_export_convert(h, "df")
  expect_true(is.data.frame(df))

  js <- sdcHierarchies:::.app_export_convert(h, "json")
  expect_true(is.character(js) && length(js) == 1L)
  expect_false(is.null(hier_import(inp = js, from = "json")))

  # the sdcHierarchy format is returned unchanged
  expect_identical(
    sdcHierarchies:::.app_export_convert(h, "node"),
    h
  )
})
