# mod_rename: the "rename a node" form of the modify view; reads the
# state and writes new json through state().

mod_rename_ui <- function(id) {
  ns <- shiny::NS(namespace = id)
  shinyjs::hidden(
    htmltools::div(
      id = ns("action_rename"),
      shiny::selectInput(
        inputId = ns("sel_rename_node"),
        label = htmltools::strong("Select Node to Rename"),
        choices = NULL
      ),
      shiny::textInput(
        inputId = ns("name_rename_node"),
        label = htmltools::strong("new Label"),
        value = ""
      ),
      shinyjs::disabled(
        shiny::actionButton(
          inputId = ns("btn_rename"),
          label = "Rename selected Node",
          class = "btn-success w-100"
        )
      )
    )
  )
}

mod_rename <- function(id, state) {
  shiny::moduleServer(id = id, function(input, output, session) {
    # the form shows while "rename" is chosen
    shiny::observeEvent(eventExpr = state()$what(), {
      if (identical(state()$what(), "rename")) {
        shinyjs::show(id = "action_rename")
      } else {
        shinyjs::hide(id = "action_rename")
      }
    })

    # the select offers all nodes, the root included
    shiny::observe({
      st <- state()
      if (is.null(st$json())) {
        return()
      }
      shiny::updateSelectInput(
        session = session,
        inputId = "sel_rename_node",
        choices = st$nodes()
      )
    })

    # the rename button activates only with a non-empty, new name
    shiny::observe({
      nm <- input$name_rename_node
      if (is.null(nm) || !nzchar(nm)) {
        shinyjs::disable(id = "btn_rename")
      } else if (!nm %in% state()$nodes()) {
        shinyjs::enable(id = "btn_rename")
      }
    })

    shiny::observeEvent(eventExpr = input$btn_rename, {
      st <- state()
      if (is.null(st$json())) {
        return()
      }
      # hier_rename() takes the new names with the old node names as
      # names of the vector
      leaves <- input$name_rename_node
      names(leaves) <- input$sel_rename_node
      dd <- sdcHierarchies::hier_rename(
        tree = st$tree(),
        nodes = leaves
      )
      new_json <- sdcHierarchies::hier_convert(tree = dd, as = "json")
      st$on_change(new_json = new_json)
      shiny::updateTextInput(
        session = session,
        inputId = "name_rename_node",
        value = ""
      )
    })
  })
}
