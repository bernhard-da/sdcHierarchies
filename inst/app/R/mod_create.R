# mod_create: the create view -- computing a hierarchy from codes; reads
# and writes everything through state().

mod_create <- function(input, output, session, state) {
  # is the input by length or by endpos? (also refreshed by the resets)
  update_helptxt <- function() {
    st <- state()
    if (st$modify_mode() || length(st$codes()) == 0 || is.null(input$method)) {
      shinyjs::html(id = "helptxt", html = "")
      return()
    }
    txt <- NULL
    if (identical(input$method, "len")) {
      max_nr <- as.character(tags$code(st$max_nchar()))
      txt <- glue::glue(
        "The sum of the level widths must be exactly the maximum number ({max_nr}) of characters in your input vector"
      )
    }
    if (identical(input$method, "endpos")) {
      nc <- as.character(tags$code(st$max_nchar()))
      txt <- glue::glue(
        "The end positions must be strictly increasing and the last must equal the maximum number ({nc}) of characters in the input"
      )
    }
    if (!is.null(txt)) {
      shinyjs::html(id = "helptxt", html = as.character(txt))
    }
  }

  shiny::observeEvent(eventExpr = input$method, {
    if (!state()$modify_mode()) {
      update_helptxt()
    }
  })

  # is the total included in the string
  shiny::observeEvent(eventExpr = input$tot_is_included, {
    if (identical(input$tot_is_included, "yes")) {
      shinyjs::hide(id = "row_tot_level")
    } else {
      shinyjs::show(id = "row_tot_level")
    }
  })

  # the root argument for hier_compute(): NULL when the total is part
  # of the codes or no name was given
  compute_root <- function() {
    if (identical(input$tot_is_included, "yes")) {
      return(NULL)
    }
    root <- input$tot_level
    if (is.null(root) || !nzchar(root)) {
      return(NULL)
    }
    root
  }

  # dynamic level fields: show one more field while the widths do not
  # reach the longest code (.app_field_state())
  shiny::observe({
    st <- state()
    shinyjs::hide(id = "txt_spec_warning")
    if (st$modify_mode()) {
      return()
    }
    # no codes, no level fields (output$spec renders none either)
    if (length(st$codes()) == 0) {
      return()
    }
    n_max <- st$max_nchar()
    fs <- sdcHierarchies:::.app_field_state(
      vals = st$pos_vals(),
      n_max = n_max,
      method = input$method
    )
    if (!is.null(fs$warning)) {
      shinyjs::html(id = "txt_spec_warning", html = fs$warning)
      shinyjs::show(id = "txt_spec_warning")
    }
    if (!is.null(fs$clamp)) {
      shiny::updateNumericInput(
        session = session,
        inputId = glue::glue("pos{fs$clamp$field}"),
        value = fs$clamp$value
      )
    }
    for (i in seq_len(n_max)) {
      if (i <= fs$show) {
        shinyjs::show(id = glue::glue("pos_row_{i}"))
      } else {
        shinyjs::hide(id = glue::glue("pos_row_{i}"))
      }
    }
  })

  # show the create button only when the spec is exact (.app_spec_ok())
  # and the root is given (.app_root_ok())
  shiny::observe({
    st <- state()
    ok <- sdcHierarchies:::.app_spec_ok(
      spec = st$specs(),
      n_max = st$max_nchar(),
      method = input$method
    ) &&
      sdcHierarchies:::.app_root_ok(
        tot_is_included = input$tot_is_included,
        tot_level = input$tot_level
      )
    if (ok) {
      shinyjs::show(id = "create_hier")
    } else {
      shinyjs::hide(id = "create_hier")
    }
  })

  shiny::observeEvent(eventExpr = input$create_hier, {
    st <- state()
    root <- compute_root()

    # keep the error condition: the dialog shows the plain-text message
    res <- tryCatch(
      sdcHierarchies::hier_compute(
        inp = st$codes(),
        dim_spec = st$specs(),
        root = root,
        method = input$method
      ),
      error = function(e) e
    )
    if (inherits(res, "error")) {
      shiny::showModal(
        ui = shiny::modalDialog(
          title = "The hierarchy could not be created",
          shiny::div(
            style = "white-space: pre-line;",
            sdcHierarchies:::.app_error_message(err = res)
          ),
          easyClose = TRUE
        )
      )
      shinyjs::hide(id = "col_hierarchy")
    } else {
      # the rebuild code, wrapped over lines (.app_code()/.wrap_codes())
      code <- sdcHierarchies:::.app_code(
        codes = st$codes(),
        spec = st$specs(),
        root = root,
        method = input$method
      )
      st$code_import(code)
      st$json(sdcHierarchies::hier_convert(tree = res, as = "json"))
      shinyjs::show(id = "col_hierarchy")
      # a successful computation goes straight into the modify view
      st$modify_mode(TRUE)
    }
  })

  # "Reset hierarchy": drop the hierarchy but keep the codes
  back_to_codes <- function() {
    st <- state()
    st$codes(dim)
    st$json(NULL)
    st$prev(NULL)
    st$code_import(NULL)
    st$code_modify(NULL)
    shinyjs::reset(id = "tot_is_included")
    shinyjs::reset(id = "method")
    shinyjs::reset(id = "tot_level")
    shinyjs::reset(id = "what")
    shinyjs::hide(id = "col_hierarchy")
    st$modify_mode(FALSE)
    # land in the create view explicitly, whatever modify_mode() was
    shinyjs::show(id = "sidebar_create")
    shinyjs::show(id = "div_create")
    shinyjs::hide(id = "sidebar_modify")
    shinyjs::hide(id = "div_modify")
    update_helptxt()
  }

  # "Start over": drop codes and hierarchy and build the tree by hand
  start_over <- function() {
    st <- state()
    st$codes(character(0))
    st$json(sdcHierarchies::hier_convert(
      tree = sdcHierarchies::hier_create(),
      as = "json"
    ))
    st$prev(NULL)
    st$code_import(NULL)
    st$code_modify(NULL)
    shinyjs::reset(id = "tot_is_included")
    shinyjs::reset(id = "method")
    shinyjs::reset(id = "tot_level")
    shinyjs::reset(id = "what")
    shinyjs::hide(id = "col_hierarchy")
    st$modify_mode(TRUE)
    shinyjs::show(id = "sidebar_modify")
    shinyjs::show(id = "div_modify")
    shinyjs::hide(id = "sidebar_create")
    shinyjs::hide(id = "div_create")
    update_helptxt()
  }

  shiny::observeEvent(eventExpr = input$btn_scratch_create, {
    start_over()
  })

  shiny::observeEvent(eventExpr = input$btn_scratch_modify, {
    start_over()
  })

  shiny::observeEvent(eventExpr = input$btn_reset, {
    back_to_codes()
  })

  # "Start over" only makes sense while there is something to drop
  shiny::observe({
    st <- state()
    something_to_drop <-
      (!start_with_hier && length(st$codes()) > 0) ||
      (!is.null(st$json()) && !st$is_empty())
    if (something_to_drop) {
      shinyjs::show(id = "btn_scratch_create")
      shinyjs::show(id = "btn_scratch_modify")
    } else {
      shinyjs::hide(id = "btn_scratch_create")
      shinyjs::hide(id = "btn_scratch_modify")
    }
  })

  # outputs of the create view

  # the dynamic level-specification fields
  output$spec <- shiny::renderUI({
    st <- state()
    if (st$modify_mode()) {
      return(NULL)
    }
    # without codes there is nothing to specify: no level fields
    if (length(st$codes()) == 0) {
      return(NULL)
    }
    shiny::req(input$method)

    # one field per possible level, all starting empty
    n_max <- st$max_nchar()
    if (input$method == "len") {
      ll <- glue::glue("# digits for level {seq_len(n_max)}")
    } else {
      ll <- glue::glue("Endposition for level {seq_len(n_max)}")
    }

    lapply(seq_len(n_max), function(i) {
      shiny::div(
        id = glue::glue("pos_row_{i}"),
        style = if (i == 1) NULL else "display: none;",
        shiny::numericInput(
          inputId = glue::glue("pos{i}"),
          # bold like the static field labels in ui.R
          label = htmltools::strong(ll[i]),
          min = 1,
          max = n_max,
          value = NULL,
          step = 1
        )
      )
    })
  })

  # outputs create
  output$original_dim <- shiny::renderPrint({
    codes <- state()$codes()
    if (length(codes) == 0) {
      # hier_app() starts with an empty hierarchy instead
      cat("No codes yet.\n", sep = "")
      cat("Start the app with a character vector, e.g.\n", sep = "")
      cat("hier_app(codes), to build a hierarchy from codes.\n", sep = "")
    } else {
      print(data.frame(code = codes), row.names = FALSE)
    }
  })

  # the generated hierarchy
  output$generated_dim <- shiny::renderPrint({
    cur_hier <- state()$tree()
    if (!is.null(cur_hier)) {
      print(cur_hier)
    }
  })
}
