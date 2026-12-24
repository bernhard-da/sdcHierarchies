# tooltip texts; htmltools::HTML() keeps the <br> line breaks
help_tot <- htmltools::HTML(
  text = glue::glue_collapse(
    x = c(
      "If selected, the label for the overall total should be",
      "contained within the input vector.<br>",
      "If not selected, a code or label for the global total",
      "can be set below."
    ),
    sep = " "
  )
)

help_method <- htmltools::HTML(
  text = glue::glue_collapse(
    x = c(
      "Endpos: Defines the position at which each level",
      "in the hierarchy ends.<br>",
      "Len: The length (in terms of characters) each hierarchical",
      "level requires in the input vector."
    ),
    sep = " "
  )
)

# a help icon in a bslib tooltip; the icon sits in the radio group
# label, so clicking it never toggles the radios
help_icon <- function(id, text) {
  bslib::tooltip(
    trigger = htmltools::span(
      class = "d-inline-block align-middle ms-1",
      bsicons::bs_icon(name = "question-circle", title = "Help")
    ),
    text,
    id = id,
    placement = "right",
    options = list(trigger = "hover click")
  )
}

ui <- bslib::page_navbar(
  title = "Interactive sdcHierarchies",
  theme = bslib::bs_theme(bootswatch = "cosmo"),

  bslib::nav_panel(
    title = "Hierarchy",
    # shinyjs is injected here; as a navbar child it would make bslib
    # warn about non-nav content
    useShinyjs(),
    # clicks in the tree must not select nodes (no_tree_selection.js)
    htmltools::tags$script(src = "no_tree_selection.js"),
    # "Copy code" copies client-side (copy_to_clipboard.js)
    htmltools::tags$script(src = "copy_to_clipboard.js"),
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 340,

        # create view
        shinyjs::hidden(div(
          id = "sidebar_create",
          # the h4 mirrors the modify sidebar's "What do you want to do?"
          h4("Compute a tree from its internal structure"),
          h5("Level specification"),
          radioButtons(
            inputId = "tot_is_included",
            label = tagList(
              strong("Overall Total available?"),
              help_icon(id = "help_tot_is_included", text = help_tot)
            ),
            choices = c("yes", "no"),
            inline = TRUE
          ),
          radioButtons(
            inputId = "method",
            label = tagList(
              strong("Specify level-structure by"),
              help_icon(id = "help_method", text = help_method)
            ),
            choices = c("length" = "len", "endpos" = "endpos"),
            inline = TRUE
          ),
          shinyjs::hidden(div(
            id = "row_tot_level",
            textInput(
              inputId = "tot_level",
              label = strong("Name of overall total category"),
              value = ""
            )
          )),
          div(id = "row_helptxt", htmltools::div(id = "helptxt", "")),
          uiOutput(outputId = "spec"),
          shinyjs::hidden(htmltools::div(id = "txt_spec_warning", "")),
          # computing switches to the modify view automatically
          shiny::actionButton(
            inputId = "create_hier",
            label = "Create a hierarchy",
            class = "btn-success w-100"
          ),
          # the divider only makes sense while a reset button is shown
          shinyjs::hidden(div(
            id = "sep_create",
            hr(class = "mt-3 mb-2"),
            p(class = "text-muted small mb-2", "Or start over")
          )),
          shinyjs::hidden(
            shiny::actionButton(
              inputId = "btn_scratch_create",
              label = "Start over",
              class = "btn-warning w-100"
            )
          )
        )),

        # modify view
        shinyjs::hidden(htmltools::div(
          id = "sidebar_modify",
          radioButtons(
            inputId = "what",
            label = htmltools::h4("What do you want to do?"),
            # "info" shows the node selector and hier_info() in the
            # output pane
            choices = c(
              "Add a Node" = "add",
              "Delete a Node" = "delete",
              "Rename a Node" = "rename",
              "Show Node Info" = "info"
            )
          ),
          # the forms live in their own modules (inst/app/R/)
          mod_add_ui(id = "add"),
          mod_delete_ui(id = "delete"),
          mod_rename_ui(id = "rename"),
          # the info selector shows while "Show Node Info" is chosen
          shinyjs::hidden(div(
            id = "action_info",
            shiny::selectInput(
              inputId = "sel_info_node",
              label = htmltools::strong("Select Node for Information"),
              choices = NULL
            )
          )),
          # the divider only makes sense while a button is shown
          shinyjs::hidden(div(
            id = "sep_modify",
            hr(class = "mt-3 mb-2"),
            p(class = "text-muted small mb-2", "Reset & undo")
          )),
          div(
            class = "d-flex gap-2",
            shinyjs::hidden(
              shiny::actionButton(
                inputId = "btn_reset",
                label = "Reset hierarchy",
                class = "btn-danger w-100"
              )
            ),
            shinyjs::hidden(
              shiny::actionButton(
                inputId = "btn_undo",
                label = "Undo last action",
                class = "btn-primary w-100"
              )
            )
          ),
          div(
            class = "mt-2",
            shinyjs::hidden(
              shiny::actionButton(
                inputId = "btn_scratch_modify",
                label = "Start over",
                class = "btn-warning w-100"
              )
            )
          )
        ))
      ),

      # main panel
      shinyjs::hidden(div(
        id = "div_create",
        fluidRow(
          column(
            width = 6,
            div(
              id = "col_data",
              bslib::card(
                bslib::card_header("Data (input)"),
                shiny::verbatimTextOutput(outputId = "original_dim")
              )
            )
          ),
          column(
            width = 6,
            div(
              id = "col_hierarchy",
              bslib::card(
                bslib::card_header("Hierarchy (computed)"),
                shiny::verbatimTextOutput(outputId = "generated_dim")
              )
            )
          )
        )
      )),
      div(
        id = "div_modify",
        h2("Modify the Hierarchy"),
        fluidRow(
          column(width = 6, h3("Hierarchy")),
          column(width = 6, h3("Output"))
        ),
        fluidRow(
          column(
            width = 6,
            bslib::card(
              bslib::card_body(
                shinyTree::shinyTree(
                  outputId = "mytree",
                  dragAndDrop = TRUE,
                  theme = "proton"
                )
              )
            )
          ),
          column(
            width = 6,
            bslib::card(
              bslib::card_body(
                shiny::verbatimTextOutput(outputId = "treeprint")
              )
            )
          )
        )
      )
    )
  ),

  # the Code and Export tabs hide while there is no tree
  bslib::nav_panel(
    title = "Code",
    div(
      id = "div_code",
      h2("Code"),
      p(
        "Below, the required code to re-generate the hierarchy is shown.
        The buttons save the code into a R-script or copy it to the
        clipboard."
      ),
      bslib::card(
        bslib::card_body(
          shiny::verbatimTextOutput(outputId = "required_code")
        )
      ),
      div(
        class = "mt-3",
        shiny::downloadButton(
          outputId = "btn_dl_code",
          label = "Download code",
          class = "btn-success"
        ),
        # copied client-side (www/copy_to_clipboard.js)
        shiny::actionButton(
          inputId = "btn_copy_code",
          label = "Copy code",
          class = "btn-outline-secondary"
        )
      )
    )
  ),

  bslib::nav_panel(
    title = "Export",
    div(
      id = "div_export",
      h2("Export results"),
      p(
        "Select an output format and how to receive the result: as a
         file download, or returned to the R session that started the
         app."
      ),
      p(
        "In",
        code("File"),
        "mode the download button writes the
         hierarchy to disk. In",
        code("R-object"),
        "mode the export
         button closes the app and returns the converted hierarchy to
         the",
        code("hier_app()"),
        "call that started it: assign the
         call (",
        code("res <- hier_app(...)"),
        ") to keep the object;
         without assignment it is printed to the console and stays
         available as",
        code(".Last.value"),
        "."
      ),
      shiny::selectInput(
        inputId = "export_format",
        label = strong("Format for export"),
        # shared with the confirmation dialog (mod_export)
        choices = sdcHierarchies:::.app_export_choices()
      ),
      shiny::selectInput(
        inputId = "export_type",
        label = strong("Return the result as?"),
        choices = c("R-object", "File" = "file")
      ),
      shinyjs::hidden(div(
        id = "row_export_btn",
        shiny::actionButton(
          inputId = "btn_export",
          label = "Export & close app",
          class = "btn-success"
        )
      )),
      shinyjs::hidden(div(
        id = "row_export_dl_btn",
        shiny::downloadButton(
          outputId = "btn_export_dl",
          label = "Export to File",
          class = "btn-success"
        )
      ))
    )
  ),

  bslib::nav_panel(
    title = "Help",
    # the absolute path works in the installed app and in development
    includeMarkdown(
      path = system.file(
        "app",
        "data",
        "help.md",
        package = "sdcHierarchies"
      )
    )
  )
)

shinyUI(ui = ui)
