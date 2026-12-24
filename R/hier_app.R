#' Create/Modify hierarchies interactively
#'
#' This function starts the interactive `shiny`-app
#' to (optionally) create and/or modify a nested hierarchy.
#' It is possible to supply a character vector from which the
#' hierarchy can be interactively built. Once this has been done,
#' it is possible to modify and export the resulting hierarchy.
#'
#' `x` is optional. It accepts a character vector of codes, which the
#' app turns into a hierarchy with [hier_compute()] in the create view,
#' or an already existing hierarchy object, which can be modified in
#' the app. Without `x`, the app starts with an empty hierarchy and the
#' tree is built by hand in the modify view. Two buttons reset the app:
#' "Reset hierarchy" (modify view) drops the hierarchy but keeps the
#' codes given at startup, so a hierarchy can be computed anew; "Start
#' over" drops the codes as well and starts with an empty hierarchy, so
#' a tree can be built from scratch.
#'
#' @return The app can return a hierarchy object (either
#' a `data.frame` or a tree-based object)
#' @param x `NULL` (the default), a character vector containing nested
#' levels or an object generated with [hier_create()]. Without `x`, the
#' app starts with an empty hierarchy (see Details).
#' @param ... arguments (e.g `host`) that are passed
#' through [shiny::runApp()] when
#' starting the shiny application
#' @export
#' @md
#' @examples
#' \dontrun{
#' # start with an empty hierarchy and build the tree by hand
#' res <- hier_app()
#'
#' # start with a character vector that is used to
#' build the hierarchy
#' codes <- c("11", "12", "21", "22", "23", "31", "32")
#' res <- hier_app(codes); print(res)
#'
#' # modify an existing hierarchy
#' h <- hier_create(root = "Total", nodes = c("a", "b", "c"))
#' res <- hier_app(x = h); print(res)
#' }
hier_app <- function(x = NULL, ...) {
  if (is.null(x)) {
    # start with an empty hierarchy; build the tree by hand in the
    # modify view
    x <- hier_create()
  }
  if (is.character(x) && length(x) == 0) {
    cli::cli_abort("{.arg x} must not be empty.")
  }
  if (!requireNamespace("shiny", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg shiny} is required to run the app but is not installed.",
      i = "Install it with {.code install.packages(\"shiny\")} and call {.code hier_app()} again."
    ))
  }

  app_dir <- system.file("app", package = "sdcHierarchies")
  if (app_dir == "") {
    cli::cli_abort(c(
      "Could not find the app directory.",
      i = "Try re-installing {.pkg sdcHierarchies}."
    ))
  }

  shiny::shinyOptions(.startdir = getwd())
  shiny::shinyOptions(.appDir = app_dir)

  # x is never NULL here; the check must use inherits() (try() returns
  # a "try-error")
  res <- try(.is_valid(tree = x), silent = TRUE)
  if (inherits(res, "try-error") && !is.character(x)) {
    cli::cli_abort(
      "Argument {.arg x} must be a character vector or a hierarchy object."
    )
  }
  shiny::shinyOptions(.data = x)
  shiny::runApp(appDir = app_dir, launch.browser = TRUE, ...)
}
