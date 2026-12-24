# mod_export: the Export tab -- file download or hand-back via
# stopApp(); reads through state().

mod_export <- function(input, output, session, state) {
  # file export vs. hand-back export: which action row is shown
  shiny::observeEvent(eventExpr = input$export_type, {
    if (input$export_type == "file") {
      shinyjs::hide(id = "row_export_btn")
      shinyjs::show(id = "row_export_dl_btn")
    } else {
      shinyjs::hide(id = "row_export_dl_btn")
      shinyjs::show(id = "row_export_btn")
    }
  })

  # the dialog names the returned object and how to keep it
  shiny::observeEvent(eventExpr = input$btn_export, {
    shiny::req(input$export_format)
    js <- state()$json()
    if (is.null(js)) {
      shiny::stopApp(returnValue = NULL)
    }
    shiny::showModal(
      ui = shiny::modalDialog(
        title = "Export & close app",
        p(sdcHierarchies:::.app_export_return_text(ff = input$export_format)),
        p(
          "Assign the call that started the app to keep the object: ",
          code("res <- hier_app(...)"),
          ". Without assignment it is
        printed to the console and stays available as ",
          code(".Last.value"),
          "."
        ),
        footer = shiny::tagList(
          shiny::modalButton(label = "Cancel"),
          shiny::actionButton(
            inputId = "btn_export_confirm",
            label = "Export & close app",
            class = "btn-success"
          )
        )
      )
    )
  })

  # confirmed: convert the hierarchy and hand it back to the caller
  shiny::observeEvent(eventExpr = input$btn_export_confirm, {
    shiny::req(input$export_format)
    js <- state()$json()
    if (is.null(js)) {
      shiny::stopApp(returnValue = NULL)
    }
    dd <- sdcHierarchies::hier_import(
      inp = js,
      from = "json",
      root = state()$root()
    )
    dd <- sdcHierarchies:::.app_export_convert(
      dd = dd,
      format = input$export_format
    )
    shiny::stopApp(returnValue = dd)
  })

  # download the hierarchy to a file
  output$btn_export_dl <- shiny::downloadHandler(
    filename = function() {
      ext <- sdcHierarchies:::.app_export_ext(ff = input$export_format)
      ext <- ext %||% ""
      as.character(glue::glue(
        "hier_{input$export_format}_{format(Sys.Date(), '%d%m%Y')}{ext}"
      ))
    },
    content = function(con) {
      st <- state()
      dd <- sdcHierarchies::hier_import(
        inp = st$json(),
        from = "json",
        root = st$root()
      )
      if (input$export_format == "node") {
        dd <- saveRDS(object = dd, file = con)
      } else {
        dd <- sdcHierarchies::hier_export(
          tree = dd,
          as = input$export_format,
          path = con
        )
      }
    }
  )
}
