# the app is optional; its packages live in Suggests
app_packages <- c(
  "shiny",
  "shinyjs",
  "shinyTree",
  "bslib",
  "bsicons",
  "markdown"
)
not_installed <- app_packages[
  !vapply(app_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(not_installed) > 0) {
  pkg_txt <- glue::glue_collapse(
    x = glue::glue('"{not_installed}"'),
    sep = ", "
  )
  install_hint <- if (length(not_installed) == 1L) {
    glue::glue("install.packages({pkg_txt})")
  } else {
    glue::glue("install.packages(c({pkg_txt}))")
  }
  cli::cli_abort(c(
    "Cannot run the app, missing {.pkg {not_installed}}.",
    i = "Install with {.code {install_hint}} and restart the app."
  ))
}
library(shiny)
library(shinyTree)
library(shinyjs)
library(jsonlite)
library(rlang)
library(bslib)
library(sdcHierarchies)
library(data.table)

dim <- getShinyOption(name = ".data")
# If we started with a hierarchy, it needs to be valid
is_hier <- tryCatch(
  sdcHierarchies:::.is_valid(tree = dim),
  error = function(e) FALSE
)
if (isTRUE(is_hier)) {
  js <- hier_convert(tree = dim, as = "json")
  start_with_hier <- TRUE
} else {
  js <- NULL
  start_with_hier <- FALSE
}
