shinyServer(function(input, output, session) {
  # session state
  data <- shiny::reactiveVal(value = dim)
  json <- shiny::reactiveVal(value = NULL)
  json_prev <- shiny::reactiveVal(value = NULL)
  code_import <- shiny::reactiveVal(value = NULL)
  code_modify <- shiny::reactiveVal(value = NULL)
  modify_mode <- shiny::reactiveVal(value = FALSE)

  # do we have a tree with root-node only?
  is_empty_tree <- shiny::reactive({
    js <- json()
    # compare the string itself; hier_convert() attaches attributes
    !is.null(js) && identical(as.character(js), "[]")
  })

  hierarchy <- shiny::reactive({
    js <- json()
    if (is.null(js)) {
      return(NULL)
    }
    sdcHierarchies::hier_import(inp = js, from = "json")
  })

  overall_level_name <- shiny::reactive({
    attributes(json())$totlev
  })

  all_nodes <- shiny::reactive({
    dd <- hierarchy()
    if (is.null(dd)) {
      return("")
    }
    sdcHierarchies::hier_nodenames(tree = dd)
  })

  # the nodes that can be deleted: everything but the root
  deletable <- shiny::reactive({
    setdiff(all_nodes(), overall_level_name())
  })

  # the sidebar action picked by the user ("add", "delete", ...)
  what <- shiny::reactive(x = input$what)

  # maximum number of dimensions for a given hierarchy
  max_nchar <- shiny::reactive({
    if (length(data()) == 0) {
      return(1)
    }
    max(nchar(data()))
  })

  # the raw values of the level fields (NULL or NA when empty)
  pos_vals <- shiny::reactive({
    lapply(seq_len(max_nchar()), function(i) input[[glue::glue("pos{i}")]])
  })

  # the spec is the prefix up to the first empty field
  specs <- shiny::reactive({
    if (modify_mode()) {
      return(NULL)
    }
    vals <- pos_vals()
    k <- sdcHierarchies:::.app_filled(vals = vals)
    if (k == 0) {
      return(NULL)
    }
    unlist(vals[seq_len(k)])
  })

  # initial view
  if (is.null(js)) {
    shinyjs::show(id = "sidebar_create")
    modify_mode(FALSE)
  } else {
    json(js)
    shinyjs::show(id = "sidebar_modify")
    modify_mode(TRUE)
  }

  # shared state for the modules
  # one object for all modules: the state holders (codes, json, ...) are
  # reactive handles; st$json() reads, st$json(value) writes
  # the derived views (tree, nodes, ...) are read-only reactives, and
  # on_change() records an undo step and updates json()
  on_change <- function(new_json) {
    json_prev(json())
    json(new_json)
  }

  state <- shiny::reactive({
    list(
      codes = data,
      json = json,
      prev = json_prev,
      modify_mode = modify_mode,
      code_import = code_import,
      code_modify = code_modify,
      what = what,
      # derived
      tree = hierarchy,
      root = overall_level_name,
      nodes = all_nodes,
      deletable = deletable,
      is_empty = is_empty_tree,
      specs = specs,
      max_nchar = max_nchar,
      pos_vals = pos_vals,
      # actions
      on_change = on_change
    )
  })

  # modules
  mod_add(id = "add", state = state)
  mod_delete(id = "delete", state = state)
  mod_rename(id = "rename", state = state)
  # mod_tree is a singleton widget; mod_info owns the "Output" pane
  mod_tree(input = input, output = output, session = session, state = state)
  mod_info(input = input, output = output, session = session, state = state)
  mod_create(input = input, output = output, session = session, state = state)
  mod_code(input = input, output = output, session = session, state = state)
  mod_export(input = input, output = output, session = session, state = state)

  # page_navbar() has no server API for tab visibility; toggle the DOM
  set_tab_visibility <- function(tab, visible) {
    shinyjs::runjs(
      code = sprintf(
        "{
         var a = document.querySelector(
           '.navbar .nav-link[data-value=\"%s\"]'
         );
         if (a) {
           var show = %s;
           if (!show && a.parentElement.classList.contains('active')) {
             document.querySelector(
               '.navbar .nav-link[data-value=\"Hierarchy\"]'
             ).click();
           }
           a.parentElement.style.display = show ? '' : 'none';
           var pane = document.querySelector(a.getAttribute('href'));
           if (pane) {
             pane.style.display = show ? '' : 'none';
           }
         }
       }",
        tab,
        tolower(as.character(visible))
      )
    )
  }

  shiny::observe({
    # the Code and Export tabs need a tree; the root-only tree is ok
    has_tree <- !is.null(json())
    set_tab_visibility(tab = "Code", visible = has_tree)
    set_tab_visibility(tab = "Export", visible = has_tree)

    # "Reset hierarchy" needs a hierarchy and codes to keep
    if (!is.null(json())) {
      if (!start_with_hier && length(data()) > 0) {
        shinyjs::show(id = "btn_reset")
      } else {
        shinyjs::hide(id = "btn_reset")
      }
    }
  })

  shiny::observe({
    if (modify_mode()) {
      shinyjs::show(id = "sidebar_modify")
      shinyjs::show(id = "div_modify")
      shinyjs::hide(id = "sidebar_create")
      shinyjs::hide(id = "div_create")
    } else {
      shinyjs::show(id = "sidebar_create")
      shinyjs::show(id = "div_create")
      shinyjs::hide(id = "sidebar_modify")
      shinyjs::hide(id = "div_modify")
    }
  })

  # the divider goes with the reset buttons in a fully empty state
  shiny::observe({
    codes <- !start_with_hier && length(data()) > 0
    tree <- !is.null(json()) && !is_empty_tree()
    if (codes || tree) {
      shinyjs::show(id = "sep_create")
    } else {
      shinyjs::hide(id = "sep_create")
    }
    if (codes || tree || !is.null(json_prev())) {
      shinyjs::show(id = "sep_modify")
    } else {
      shinyjs::hide(id = "sep_modify")
    }
  })

  # the undo button is only shown while there is an action to undo
  shiny::observe({
    if (!is.null(json_prev())) {
      shinyjs::show(id = "btn_undo")
    } else {
      shinyjs::hide(id = "btn_undo")
    }
  })

  shiny::observeEvent(eventExpr = input$btn_undo, {
    js_prev <- json_prev()
    json_prev(NULL)
    json(js_prev)
  })
})
