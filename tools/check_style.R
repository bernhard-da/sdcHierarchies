#!/usr/bin/env Rscript

# Style gate for the code rules that air does not cover.
#
# Scope: rules 1-3 cover R/ and inst/app/; tests/, tools/ and base R
# calls are exempt there. Rule 4 (comment style) covers every package
# R file, including tests/ and tools/.
#
#  1. glue/cli consistency: no paste(), paste0(), stop(), stopifnot()
#     calls and no rlang::abort()/warn()/inform(). User-facing messages
#     go through cli with glue interpolation.
#  2. named arguments: a positional argument is a violation when the
#     callee has a formal name for it, except
#     - arguments that bind to `...` (no formal name exists)
#     - code blocks and lambdas ({...}, function()), which stay
#       positional per shiny idiom
#     - callees the checker cannot resolve (base R, other packages)
#  3. snake_case: every name the package defines itself (function
#     names, variables, formals, for-loop variables) must be
#     snake_case. Allowed shapes: plain snake_case (foo_bar),
#     leading-dot internal helpers (.foo_bar) and R-reserved hooks
#     (.onAttach, .First, ...), which cannot be renamed.
#  4. comment style: comments are plain "# ..." lines; no decorative
#     runs of dashes/equals/asterisks inside a comment (e.g.
#     "# ---- section ----"). Comments carry no tokens, so this rule
#     scans file text instead of parse data.
#
# Callee resolution: functions defined in the package (R/ and inst/app/)
# are read from source, so cross-file helpers resolve without installing
# the package. Calls to shiny, shinyjs, shinyTree, bslib, bsicons,
# jsonlite, glue, data.table, rlang, htmltools and markdown resolve
# against the installed packages (bare names only via their exports).
# cli is not checked: cli_abort() messages are literals in house style
# and never named.
#
# Implementation: the rules run on getParseData() output rather than on
# the AST, because R >= 4.6 srcref attributes are unreliable for line
# numbers, and parse data skips missing arguments (dt[i, ]) cleanly.
#
# Usage: Rscript tools/check_style.R from the package root.
# Exit status: 0 when clean, 1 when violations were found.

scope_dirs <- c("R", "inst/app")

ext_pkgs <- c(
  "shiny",
  "shinyjs",
  "shinyTree",
  "bslib",
  "bsicons",
  "jsonlite",
  "glue",
  "data.table",
  "rlang",
  "htmltools",
  "markdown"
)

banned_calls <- c("paste", "paste0", "stop", "stopifnot")
banned_qualified <- c("rlang::abort", "rlang::warn", "rlang::inform")

# rule 3: allowed name shapes
snake_re <- "^[a-z][a-z0-9]*(_[a-z0-9]+)*$"
dot_helper_re <- "^\\.[a-z][a-z0-9]*(_[a-z0-9]+)*$"
# R-reserved hooks: .onLoad/.onAttach/.onUnload/.onDetach, .First/.Last
r_hook_re <- "^\\.(on[A-Z][A-Za-z0-9]*|[A-Z][A-Za-z0-9]*)$"

# getParseData stores punctuation tokens with the quote characters
# included, e.g. the '(' token is the three-character string "'('";
# "[[" is the token LBB
tk_paren <- "'('"
tk_rparen <- "')'"
tk_comma <- "','"
tk_brace <- "'{'"
tk_dollar <- "'$'"
tk_lbrack <- "'['"
tk_rbrack <- "']'"
tk_lbb <- "LBB"

files <- sort(unlist(lapply(scope_dirs, function(d) {
  list.files(d, pattern = "[.]R$", recursive = TRUE, full.names = TRUE)
})))

if (length(files) == 0L) {
  stop("no R files found; run this script from the package root")
}

parsed <- lapply(files, function(f) {
  exprs <- parse(f, keep.source = TRUE)
  list(file = f, exprs = exprs, pd = utils::getParseData(exprs))
})

# callee resolution

# name -> formal names, collected from all function definitions in scope
defs <- new.env()
# "pkg::name" -> formal names (or NULL), cached across files
ext_cache <- new.env(parent = emptyenv())

walk_calls <- function(expr, fun) {
  if (!is.call(expr)) {
    return(invisible(NULL))
  }
  fun(expr)
  # index-based iteration: for-loops over as.list() die on the empty
  # symbol that [ calls carry for missing arguments (dt[i, ])
  for (j in seq_along(expr)[-1L]) {
    el <- expr[[j]]
    ok <- tryCatch(is.call(el), error = function(e) FALSE)
    if (ok) {
      walk_calls(el, fun)
    }
  }
}

record_def <- function(cl) {
  if (length(cl) != 3L) {
    return(invisible(NULL))
  }
  is_assign <- is.symbol(cl[[1L]]) &&
    as.character(cl[[1L]]) %in% c("<-", "=", "<<-")
  is_fun <- is.call(cl[[3L]]) &&
    identical(cl[[3L]][[1L]], as.name("function"))
  if (is_assign && is.symbol(cl[[2L]]) && is_fun) {
    # formals of a quoted function definition live in the tagged pairlist
    # at position 2; names()/formals() do not work on language objects
    fm <- cl[[3L]][[2L]]
    fms <- if (is.null(fm)) character() else names(fm)
    assign(as.character(cl[[2L]]), fms, envir = defs)
  }
  invisible(NULL)
}

for (p in parsed) {
  for (e in p$exprs) {
    walk_calls(e, record_def)
  }
}

ext_formals <- function(pkg, name, exported_only = TRUE) {
  key <- paste(pkg, name, sep = "::")
  if (exists(key, ext_cache, inherits = FALSE)) {
    return(get(key, envir = ext_cache, inherits = FALSE))
  }
  res <- NULL
  if (requireNamespace(pkg, quietly = TRUE)) {
    f <- tryCatch(
      if (exported_only) {
        getExportedValue(pkg, name)
      } else {
        getFromNamespace(name, pkg)
      },
      error = function(e) NULL
    )
    if (is.function(f)) {
      res <- names(formals(f))
    }
  }
  assign(key, res, envir = ext_cache)
  res
}

resolve_formals <- function(pkg, name) {
  if (is.null(name)) {
    return(NULL)
  }
  if (is.null(pkg)) {
    # bare name: package definitions first, then attached-package exports
    if (exists(name, defs, inherits = FALSE)) {
      return(get(name, envir = defs, inherits = FALSE))
    }
    for (p in ext_pkgs) {
      fm <- ext_formals(p, name, exported_only = TRUE)
      if (!is.null(fm)) {
        return(fm)
      }
    }
    return(NULL)
  }
  if (identical(pkg, "sdcHierarchies")) {
    # internal helpers are resolved from source, not from an installation
    if (exists(name, defs, inherits = FALSE)) {
      return(get(name, envir = defs, inherits = FALSE))
    }
    return(NULL)
  }
  if (pkg %in% ext_pkgs) {
    return(ext_formals(pkg, name, exported_only = FALSE))
  }
  NULL
}

# parse-data engine

violations <- list()

add_violation <- function(file, line, msg) {
  violations[[length(violations) + 1L]] <<- list(
    file = file,
    line = line,
    msg = msg
  )
}

# children per node row, in document order; getParseData's parent column
# holds ids, which are not row positions, so they are mapped first
children_of <- function(pd) {
  pos <- match(as.character(pd$parent), as.character(pd$id))
  kids <- split(seq_len(nrow(pd)), pos)
  lapply(kids, function(ix) ix[order(pd$line1[ix], pd$col1[ix])])
}

# a call is an expr node with a '(' that is not its first child (a
# leading '(' means a grouping parenthesis, not a call)
call_rows <- function(pd, kids) {
  out <- integer()
  for (i in which(pd$token == "expr")) {
    ch <- kids[[as.character(i)]]
    if (is.null(ch) || length(ch) < 2L) {
      next
    }
    toks <- pd$token[ch]
    paren_ix <- which(toks == tk_paren)
    if (length(paren_ix) > 0L && paren_ix[1] != 1L) {
      out <- c(out, i)
    }
  }
  out
}

# collect the callee markers of a call region; expr wrappers are only
# flattened when they contain no parens (a nested call as callee cannot
# be resolved to a plain name). Returns the markers as a list.
collect_callee <- function(pd, kids, row) {
  tok <- pd$token[row]
  out <- list()
  if (
    tok %in%
      c(
        "SYMBOL_PACKAGE",
        "SYMBOL_FUNCTION_CALL",
        "NS_GET",
        "NS_GET_INT",
        tk_dollar
      )
  ) {
    out[[1L]] <- list(token = tok, text = pd$text[row])
    return(out)
  }
  if (identical(tok, "expr")) {
    ch <- kids[[as.character(row)]]
    if (
      !is.null(ch) &&
        !any(
          pd$token[ch] %in%
            c(tk_paren, tk_rparen, tk_lbrack, tk_rbrack, tk_lbb, tk_dollar)
        )
    ) {
      for (c in ch) {
        out <- c(out, collect_callee(pd, kids, c))
      }
    }
  }
  out
}

# arguments of a call, in order; `...` forwarding is skipped (nothing
# to name; it arrives as a bare SYMBOL or wrapped in an expr node); a
# SYMBOL_SUB token names the argument that follows it
call_args <- function(pd, kids, call_row) {
  ch <- kids[[as.character(call_row)]]
  toks <- pd$token[ch]
  paren_ix <- which(toks == tk_paren)[1]
  close_ix <- which(toks == tk_rparen)
  close_ix <- close_ix[length(close_ix)]
  args <- list()
  pending <- NA_character_
  for (b in ch[seq_len(close_ix - paren_ix - 1L) + paren_ix]) {
    tok <- pd$token[b]
    if (tok == "SYMBOL_SUB") {
      pending <- pd$text[b]
    } else if (tok == tk_comma) {
      pending <- NA_character_
    } else if (tok %in% c("expr", "SYMBOL")) {
      is_dots <- tok == "SYMBOL" && pd$text[b] == "..."
      if (!is_dots && tok == "expr") {
        ch_b <- kids[[as.character(b)]]
        is_dots <- length(ch_b) == 1L &&
          pd$token[ch_b] == "SYMBOL" &&
          pd$text[ch_b] == "..."
      }
      if (!is_dots) {
        args[[length(args) + 1L]] <- list(row = b, name = pending)
      }
      pending <- NA_character_
    }
  }
  args
}

# a {...} block or function() lambda as argument: shiny idiom, exempt
is_block_arg <- function(pd, kids, row) {
  if (!identical(pd$token[row], "expr")) {
    return(FALSE)
  }
  ch <- kids[[as.character(row)]]
  !is.null(ch) &&
    length(ch) > 0L &&
    pd$token[ch[1]] %in% c(tk_brace, "FUNCTION")
}

# the name on the left of an assignment: a plain symbol only; anything
# with $, [[ or parens is not a simple self-defined name
lhs_symbol_name <- function(pd, kids, row) {
  tok <- pd$token[row]
  if (identical(tok, "SYMBOL")) {
    return(pd$text[row])
  }
  if (!identical(tok, "expr")) {
    return(NA_character_)
  }
  ch <- kids[[as.character(row)]]
  toks <- if (is.null(ch)) character() else pd$token[ch]
  if (any(toks %in% c(tk_dollar, tk_lbrack, tk_lbb, tk_paren, "FUNCTION"))) {
    return(NA_character_)
  }
  sym <- ch[toks == "SYMBOL"]
  if (length(sym) == 1L) {
    pd$text[sym]
  } else {
    NA_character_
  }
}

check_name <- function(nm, line, file) {
  ok <- grepl(snake_re, nm) || grepl(dot_helper_re, nm) || grepl(r_hook_re, nm)
  if (!ok) {
    add_violation(
      file,
      line,
      sprintf("'%s' is not snake_case", nm)
    )
  }
}

for (p in parsed) {
  pd <- p$pd
  file <- p$file
  kids <- children_of(pd)
  # row position of each node's parent (ids are not row positions)
  parent_pos <- match(as.character(pd$parent), as.character(pd$id))

  # rules 1 + 2 on every call
  for (cr in call_rows(pd, kids)) {
    ch <- kids[[as.character(cr)]]
    toks <- pd$token[ch]
    paren_ix <- which(toks == tk_paren)[1]
    out <- list()
    for (b in ch[seq_len(paren_ix - 1L)]) {
      out <- c(out, collect_callee(pd, kids, b))
    }
    has_dollar <- any(vapply(
      out,
      function(t) identical(t$token, tk_dollar),
      logical(1)
    ))
    fc <- Filter(function(t) identical(t$token, "SYMBOL_FUNCTION_CALL"), out)
    pk <- Filter(function(t) identical(t$token, "SYMBOL_PACKAGE"), out)
    ns <- Filter(
      function(t) t$token %in% c("NS_GET", "NS_GET_INT"),
      out
    )
    if (has_dollar || length(fc) != 1L) {
      next
    }
    name <- fc[[1]]$text
    pkg <- NULL
    if (length(pk) > 0L) {
      if (length(ns) != 1L) {
        next
      }
      pkg <- pk[[1]]$text
    }
    display <- name
    if (!is.null(pkg)) {
      display <- paste(pkg, name, sep = "::")
    }

    # rule 1: banned calls
    if (is.null(pkg) && name %in% banned_calls) {
      add_violation(
        file,
        pd$line1[cr],
        sprintf("%s() is banned; use glue/cli", display)
      )
    }
    if (!is.null(pkg) && display %in% banned_qualified) {
      add_violation(
        file,
        pd$line1[cr],
        sprintf("%s() is banned; use cli", display)
      )
    }

    # rule 2: named arguments
    fm <- resolve_formals(pkg, name)
    if (is.null(fm)) {
      next
    }
    # R argument matching: named formals before `...` receive the
    # positional arguments in order; positional arguments from `...`'s
    # position on bind to `...`, and named formals after `...` only ever
    # receive named arguments. So glue("x"), div(...), req(x) and
    # modalDialog(content, ...) have nothing to name.
    dots_pos <- match("...", fm)
    if (is.na(dots_pos)) {
      bindable <- fm
    } else {
      bindable <- fm[seq_len(max(dots_pos - 1L, 0L))]
    }
    args <- call_args(pd, kids, cr)
    given <- vapply(
      args,
      function(a) {
        if (is.na(a$name)) "" else a$name
      },
      character(1)
    )
    avail <- setdiff(bindable, given[nzchar(given)])
    k <- 0L
    for (a in args) {
      if (!is.na(a$name)) {
        next
      }
      if (is_block_arg(pd, kids, a$row)) {
        next
      }
      k <- k + 1L
      if (k <= length(avail)) {
        add_violation(
          file,
          pd$line1[a$row],
          sprintf(
            "%s(): positional argument %d could be named '%s'",
            display,
            k,
            avail[k]
          )
        )
      }
    }
  }

  # rule 3a: assignment targets (variables and function definitions)
  for (ar in which(
    pd$token %in% c("LEFT_ASSIGN", "RIGHT_ASSIGN", "EQ_ASSIGN")
  )) {
    ch <- kids[[as.character(parent_pos[ar])]]
    if (is.null(ch)) {
      next
    }
    if (identical(pd$token[ar], "RIGHT_ASSIGN")) {
      lhs <- ch[which(ch == ar) + 1L]
    } else {
      lhs <- ch[1]
    }
    if (length(lhs) != 1L) {
      next
    }
    nm <- lhs_symbol_name(pd, kids, lhs)
    if (!is.na(nm)) {
      check_name(nm, pd$line1[lhs], file)
    }
  }

  # rule 3b: function formals
  for (fr in which(pd$token == "SYMBOL_FORMALS")) {
    nm <- pd$text[fr]
    if (nm == "...") {
      next
    }
    check_name(nm, pd$line1[fr], file)
  }

  # rule 3c: for-loop variables
  for (fr in which(pd$token == "FOR")) {
    ch <- kids[[as.character(parent_pos[fr])]]
    cond <- ch[pd$token[ch] == "forcond"]
    if (length(cond) != 1L) {
      next
    }
    cch <- kids[[as.character(cond)]]
    in_ix <- which(pd$token[cch] == "IN")
    if (length(in_ix) == 0L) {
      next
    }
    cand <- cch[seq_len(in_ix[1] - 1L)]
    cand <- cand[pd$token[cand] %in% c("SYMBOL", "expr")]
    if (length(cand) < 1L) {
      next
    }
    nm <- lhs_symbol_name(pd, kids, cand[1])
    if (!is.na(nm)) {
      check_name(nm, pd$line1[cand[1]], file)
    }
  }
}

# rule 4: comment style (raw text scan; comments carry no tokens)

comment_files <- sort(unique(unlist(lapply(
  c("R", "inst/app", "tests", "tools"),
  function(d) {
    list.files(d, pattern = "[.]R$", recursive = TRUE, full.names = TRUE)
  }
))))
deco_comment_re <- "^[ \t]*#[ \t]*[-=#*_]{3,}"

for (f in comment_files) {
  ln <- readLines(f, warn = FALSE)
  for (h in grep(deco_comment_re, ln)) {
    add_violation(
      file = f,
      line = h,
      msg = "comment style: no decorative runs (---, ===) in comments; write plain \"# ...\""
    )
  }
}

files_checked <- unique(c(files, comment_files))

# report

if (length(violations) > 0L) {
  v <- do.call(
    rbind,
    lapply(violations, function(v) {
      data.frame(
        file = v$file,
        line = v$line,
        msg = v$msg,
        stringsAsFactors = FALSE
      )
    })
  )
  v <- v[order(v$file, v$line), ]
  for (i in seq_len(nrow(v))) {
    cat(sprintf("%s:%s: %s\n", v$file[i], v$line[i], v$msg[i]))
  }
  cat("\n")
  cat(sprintf(
    "check_style: %d violation(s) in %d file(s).\n",
    nrow(v),
    length(files_checked)
  ))
  quit(status = 1L)
}

cat(sprintf("check_style: clean (%d files checked).\n", length(files_checked)))
