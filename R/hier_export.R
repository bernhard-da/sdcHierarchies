#' Export a hierarchy into a file
#'
#' This function allows to write nested hierarchies into files
#' on your disk.
#'
#' @inherit hier_convert
#' @param path (character) relative or absolute path where results should
#' be written to; an existing file is **not** overwritten, the function
#' aborts instead
#' @param verbose (logical) if `TRUE`, prints the path the output was
#' written to
#' @param embed_root (logical) only for `as = "json"`: if `TRUE`, the
#' file contains a wrapper object `{"root": ..., "nodes": [...]}` so
#' that [hier_import()] keeps the root name when reading the file back;
#' if `FALSE` (the default), the bare shinyTree array is written and the
#' root must be passed as `root` when importing.
#' @return the converted hierarchy invisibly, as created by
#' [hier_convert()] with the same argument `as`; the file on disk
#' contains this object (for `as = "json"` with `embed_root = TRUE`,
#' the wrapper described above).
#' @export
#' @md
#' @examples
#' h <- hier_create(root = "Total", nodes = LETTERS[1:2])
#' h <- hier_add(h, root = "A", nodes = c("a1", "a2"))
#' h <- hier_add(h, root = "B", nodes = c("b1", "b2"))
#' h <- hier_add(h, root = "b1", nodes = "b1a")
#' hier_display(h)
#'
#' # export as input for tauArgus
#' hier_export(h, as = "argus", path = file.path(tempdir(), "h.hrc"))
#'
#' # plain json exports lose the root name: pass it back explicitly
#' # on import, or embed it with embed_root = TRUE
#' p <- file.path(tempdir(), "h.json")
#' hier_export(h, as = "json", path = p, embed_root = TRUE)
#' hier_import(paste(readLines(p), collapse = "\n"), from = "json")
hier_export <- function(
  tree,
  as = "df",
  path,
  verbose = FALSE,
  embed_root = FALSE
) {
  .check_path <- function(path) {
    if (file.exists(path)) {
      cli::cli_abort("File {.file {path}} already exists.")
    }
    res <- file.create(path, showWarnings = FALSE)
    if (!res) {
      cli::cli_abort(c(
        "File {.file {path}} could not be created.",
        i = "Please provide another path."
      ))
    }
    res <- file.remove(path)
    return(invisible(TRUE))
  }

  if (!is_scalar_character(x = path)) {
    cli::cli_abort("Argument {.arg path} must be a single character string.")
  }
  .check_path(path = path)
  res <- hier_convert(tree = tree, as = as)

  if (verbose) {
    cli::cli_inform("Output is written to {.file {path}}.")
  }
  if (as %in% c("df", "dt")) {
    write.table(res, file = path, sep = ";", row.names = FALSE)
  }
  if (as == "json") {
    out <- res
    if (embed_root) {
      # wrap the shinyTree array with the root name so it survives a
      # file round trip
      root <- attributes(res)$totlev
      if (is.null(root) || root == "") {
        root <- "rootnode"
      }
      out <- toJSON(
        x = list(root = root, nodes = fromJSON(txt = res)),
        auto_unbox = TRUE
      )
    }
    cat(out, sep = "\n", file = path)
  }
  if (as == "code") {
    cat(res, sep = "\n", file = path)
  }
  if (as == "argus") {
    df <- data.frame(
      inp = attributes(res)$sout,
      stringsAsFactors = FALSE
    )
    write.table(
      df$inp,
      file = path,
      sep = " ",
      row.names = FALSE,
      col.names = FALSE,
      quote = FALSE,
      eol = "\r\n"
    )
  }
  if (as == "sdc") {
    saveRDS(res, file = path)
  }
  return(invisible(res))
}
