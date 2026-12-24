# mod_info: the info pane of the modify view -- hier_info() for a node
# picked in the sidebar, or the whole tree as text in the other modes;
# reads through state().

mod_info <- function(input, output, session, state) {
  # the selector shows while "info" is chosen, like the other forms
  shiny::observeEvent(eventExpr = input$what, {
    if (identical(input$what, "info")) {
      shinyjs::show(id = "action_info")
    } else {
      shinyjs::hide(id = "action_info")
    }
  })

  # the selector offers all nodes, the root included; a tree change
  # resets the selection
  shiny::observe({
    st <- state()
    if (is.null(st$json())) {
      return()
    }
    shiny::updateSelectInput(
      session = session,
      inputId = "sel_info_node",
      choices = st$nodes()
    )
  })

  output$treeprint <- shiny::renderPrint({
    st <- state()
    js <- st$json()
    # renderPrint() prints the visible return value; fall through to
    # the invisible() at the end on every path
    if (!is.null(js)) {
      root <- st$root()
      if (root == "") {
        root <- "Total"
      }
      h <- sdcHierarchies::hier_import(inp = js, from = "json", root = root)

      if (identical(input$what, "info")) {
        nm <- input$sel_info_node
        # the selection can go stale (node deleted or renamed); ask
        # for a new one
        if (
          is.null(nm) ||
            !nzchar(nm) ||
            !(nm %in% sdcHierarchies::hier_nodenames(tree = h))
        ) {
          cat("Select a node in the sidebar to show its information.\n")
        } else {
          cat(
            sdcHierarchies:::.app_node_info_text(
              info = sdcHierarchies::hier_info(tree = h, nodes = nm)
            ),
            sep = "\n"
          )
        }
      } else {
        # default: the whole tree as text
        sdcHierarchies::hier_display(x = h)
      }
    }
    invisible()
  })
}
