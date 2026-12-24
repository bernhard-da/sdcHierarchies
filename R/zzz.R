.onAttach <- function(lib, pkg) {
  options(useFancyQuotes = FALSE)
  txt <- glue::glue(
    "Package {shQuote(pkg)} {utils::packageVersion(pkg)} has been loaded."
  )
  packageStartupMessage(txt)
}
