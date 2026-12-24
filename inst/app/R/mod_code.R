# mod_code: the Code tab -- the R code that rebuilds the current
# hierarchy (computed plus edited); reads through state().

mod_code <- function(input, output, session, state) {
  code_complete <- shiny::reactive({
    st <- state()
    code <- st$code_import()
    if (st$modify_mode()) {
      code2 <- st$code_modify()
      if (!is.null(code2)) {
        if (is.null(code)) {
          code <- c(code, "library(sdcHierarchies)")
          code <- c(code, "## code to create hierarchy (after modification)")
          code <- c(code, code2[-1])
        } else {
          code <- c(
            code,
            "",
            "## code to create hierarchy (after modification)"
          )
          code <- c(code, code2[-1])
        }
      }
    }
    code
  })

  output$required_code <- shiny::renderPrint({
    cat(code_complete(), sep = "\n")
  })

  # copy the code: www/copy_to_clipboard.js copies it client-side
  shiny::observeEvent(eventExpr = input$btn_copy_code, {
    session$sendCustomMessage(
      type = "stCopyToClipboard",
      message = list(
        text = glue::glue_collapse(
          x = as.character(code_complete()),
          sep = "\n"
        ),
        btn = "btn_copy_code"
      )
    )
  })

  # write code to file
  output$btn_dl_code <- shiny::downloadHandler(
    filename = function() {
      as.character(
        glue::glue("rcode_hier_{format(Sys.Date(), '%d%m%Y')}.R")
      )
    },
    content = function(con) {
      cat(code_complete(), sep = "\n", file = con)
    }
  )
}
