#' Show the package vignette
#'
#' This function opens the introductionary package vignette
#' and opens it in a new browser tab/window. If no browser is
#' configured, eg. in a headless session, the location of the
#' vignette is reported instead of failing.
#'
#' @return `TRUE` (invisible) when the vignette was opened in a
#'   browser; the path to the vignette directory (invisible) when
#'   no browser is configured.
#' @export
#' @md
#' @examples
#' \dontrun{
#' hier_vignette()
#' }
hier_vignette <- function() {
  browser <- getOption("browser")
  if (
    is.character(browser) &&
      length(browser) == 1 &&
      !is.na(browser) &&
      nzchar(browser)
  ) {
    RShowDoc("usage", package = "sdcHierarchies")
    return(invisible(TRUE))
  }
  # headless session: report where the vignette lives instead
  dir <- system.file("doc", package = "sdcHierarchies")
  if (nzchar(dir)) {
    cli::cli_inform("No browser configured; the vignette is at {.path {dir}}.")
  } else {
    cli::cli_inform("No browser configured and no vignette directory found.")
  }
  invisible(dir)
}
