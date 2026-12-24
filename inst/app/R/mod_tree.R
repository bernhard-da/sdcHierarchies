# mod_tree: the tree widget of the modify view and its data flow; reads
# and writes through state().

mod_tree <- function(input, output, session, state) {
  # the widget html comes from the shinyTree binding
  output$mytree <- shinyTree::renderEmptyTree()

  # state -> widget
  shiny::observe({
    st <- state()
    if (!st$modify_mode()) {
      return()
    }
    js <- st$json()
    # a reset clears json(); hier_import() would fail on NULL
    if (is.null(js)) {
      return()
    }
    # keep the expanded branches; isolate() avoids re-firing on every
    # expand/collapse
    open <- shiny::isolate(
      expr = sdcHierarchies:::.widget_open_paths(tree = input$mytree)
    )
    shinyTree::updateTree(
      session = session,
      treeId = "mytree",
      data = sdcHierarchies:::.widget_wrap(json = js, open = open)
    )
    dd <- sdcHierarchies::hier_import(inp = js, from = "json", root = st$root())
    st$code_modify(sdcHierarchies::hier_convert(tree = dd, as = "code"))
  })

  # widget -> state
  shiny::observeEvent(eventExpr = input$mytree, {
    shiny::req(input$mytree)
    st <- state()
    # in the create view json() is NULL; nothing to convert
    if (is.null(st$json())) {
      return()
    }
    new_json <- sdcHierarchies:::.widget_to_json(
      tree = input$mytree,
      root = st$root()
    )
    if (is.null(new_json)) {
      # invalid root change: roll the widget back to the current json
      shinyTree::updateTree(
        session = session,
        treeId = "mytree",
        data = sdcHierarchies:::.widget_wrap(
          json = st$json(),
          open = sdcHierarchies:::.widget_open_paths(tree = input$mytree)
        )
      )
      return()
    }
    # only record an undo step when the json actually differs
    if (!identical(new_json, st$json())) {
      st$on_change(new_json = new_json)
    }
  })
}
