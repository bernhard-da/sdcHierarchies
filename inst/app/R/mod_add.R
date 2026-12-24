# mod_add: the "add a node" form of the modify view; reads the state and
# writes new json through state().

mod_add_ui <- function(id) {
  ns <- shiny::NS(namespace = id)
  shinyjs::hidden(
    htmltools::div(
      id = ns("action_add"),
      shiny::selectInput(
        inputId = ns("sel_addnode_ref"),
        label = htmltools::strong("Reference-Node"),
        choices = NULL
      ),
      shiny::textInput(
        inputId = ns("name_add_node"),
        label = htmltools::strong("Level-Name")
      ),
      shinyjs::disabled(
        shiny::actionButton(
          inputId = ns("btn_add"),
          label = "Add new Node",
          class = "btn-success w-100"
        )
      )
    )
  )
}

mod_add <- function(id, state) {
  shiny::moduleServer(id = id, function(input, output, session) {
    # show the form while "add" is chosen and clear the text field
    shiny::observeEvent(eventExpr = state()$what(), {
      if (identical(state()$what(), "add")) {
        shinyjs::show(id = "action_add")
        shinyjs::reset(id = "name_add_node")
      } else {
        shinyjs::hide(id = "action_add")
      }
    })

    # the reference-node select offers all nodes
    shiny::observe({
      st <- state()
      if (is.null(st$json())) {
        return()
      }
      shiny::updateSelectInput(
        session = session,
        inputId = "sel_addnode_ref",
        choices = st$nodes()
      )
    })

    # the add button activates only with a non-empty, new name
    shiny::observe({
      nm <- input$name_add_node
      if (is.null(nm) || !nzchar(nm)) {
        shinyjs::disable(id = "btn_add")
      } else if (!nm %in% state()$nodes()) {
        shinyjs::enable(id = "btn_add")
      }
    })

    shiny::observeEvent(eventExpr = input$btn_add, {
      st <- state()
      if (is.null(st$json())) {
        return()
      }
      dd <- sdcHierarchies::hier_add(
        tree = st$tree(),
        root = input$sel_addnode_ref,
        nodes = input$name_add_node
      )
      new_json <- sdcHierarchies::hier_convert(tree = dd, as = "json")
      st$on_change(new_json = new_json)
      shiny::updateTextInput(
        session = session,
        inputId = "name_add_node",
        value = ""
      )
    })
  })
}
