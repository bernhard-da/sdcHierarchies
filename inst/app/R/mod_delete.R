# mod_delete: the "delete a node" form of the modify view; reads the
# state and writes new json through state().

mod_delete_ui <- function(id) {
  ns <- shiny::NS(namespace = id)
  tagList(
    shinyjs::hidden(
      htmltools::div(
        id = ns("action_delete"),
        shiny::selectInput(
          inputId = ns("sel_delnode"),
          label = htmltools::strong("Select Node for Deletion"),
          choices = NULL
        ),
        shiny::actionButton(
          inputId = ns("btn_delete"),
          label = "Delete selected Node",
          class = "btn-success w-100"
        )
      )
    ),
    shinyjs::hidden(
      htmltools::div(
        id = ns("action_delete_warning"),
        shiny::p("No nodes / levels available for deletion.")
      )
    )
  )
}

mod_delete <- function(id, state) {
  shiny::moduleServer(id = id, function(input, output, session) {
    # show the form while "delete" is chosen; a root-only tree shows
    # the warning instead
    shiny::observeEvent(eventExpr = state()$what(), {
      if (identical(state()$what(), "delete")) {
        if (state()$is_empty()) {
          shinyjs::hide(id = "action_delete")
          shinyjs::show(id = "action_delete_warning")
        } else {
          shinyjs::show(id = "action_delete")
          shinyjs::hide(id = "action_delete_warning")
        }
      } else {
        shinyjs::hide(id = "action_delete")
        shinyjs::hide(id = "action_delete_warning")
      }
    })

    # the select offers every node except the root
    shiny::observe({
      st <- state()
      if (is.null(st$json())) {
        return()
      }
      shiny::updateSelectInput(
        session = session,
        inputId = "sel_delnode",
        choices = st$deletable()
      )
    })

    shiny::observeEvent(eventExpr = input$btn_delete, {
      st <- state()
      if (is.null(st$json())) {
        return()
      }
      dd <- sdcHierarchies::hier_delete(
        tree = st$tree(),
        nodes = input$sel_delnode
      )
      new_json <- sdcHierarchies::hier_convert(tree = dd, as = "json")
      st$on_change(new_json = new_json)
    })
  })
}
