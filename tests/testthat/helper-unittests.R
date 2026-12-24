# shared test fixture and helpers

# the "Yae" codes -- a hierarchy up to 3 levels deep with 24 nodes;
# used by the compute tests and as the startup vector of the app tests
yae_h <- c(
  "1.1.1.",
  "1.1.2.",
  "1.2.1.",
  "1.2.2.",
  "1.2.3.",
  "1.2.4.",
  "1.2.5.",
  "1.3.1.",
  "1.3.2.",
  "1.3.3.",
  "1.3.4.",
  "1.3.5.",
  "1.4.1.",
  "1.4.2.",
  "1.4.3.",
  "1.4.4.",
  "1.4.5.",
  "1.5.",
  "1.6.",
  "1.7.",
  "1.8.",
  "1.9.",
  "2.",
  "3."
)

# helpers for the hier_app() tests

# skip when shiny or the installed app is missing, set the startup data
# that the app reads via shinyOptions() and return the app directory
setup_app_test <- function(data = yae_h) {
  skip_if_not_installed("shiny")
  app_dir <- system.file("app", package = "sdcHierarchies")
  skip_if(app_dir == "")
  shiny::shinyOptions(.data = data)
  app_dir
}

# run hier_app() without launching a browser; the mock lives until the
# enclosing test ends
local_mock_run_app <- function() {
  skip_if_not_installed("shiny")
  skip_if_not_installed("testthat", "3.2.0")
  local_mocked_bindings(
    runApp = function(appDir, ...) "launched",
    .package = "shiny",
    .env = parent.frame()
  )
}

# build the startup codes into a hierarchy through the create view:
# len method with positions 2/2/2 and the root "Tot" not included
create_hierarchy <- function(session) {
  session$setInputs(method = "len")
  session$setInputs(tot_is_included = "no")
  session$setInputs(tot_level = "Tot")
  session$setInputs(pos1 = 2)
  session$setInputs(pos2 = 2)
  session$setInputs(pos3 = 2)
  session$setInputs(create_hier = 1)
}
