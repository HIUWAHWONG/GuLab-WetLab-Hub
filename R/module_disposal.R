disposal_module_ui <- function(id) {
  ns <- NS(id)
  div(class="disposal-page",
    page_header("Disposal", "Document discarded, expired or decommissioned inventory",
                div(actionButton(ns("add"), "Add disposal", class="btn-primary-soft"),
                    downloadButton(ns("export"), "Export CSV", class="btn-secondary-soft"))),
    div(class="asset-toolbar", textInput(ns("search"), NULL, placeholder="Search disposal records")),
    div(class="full-table-panel", DTOutput(ns("table"))),
    uiOutput(ns("drawer"))
  )
}

disposal_module_server <- function(id, store) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns; selected_id <- reactiveVal(NULL); edit_mode <- reactiveVal(NULL); drawer_open <- reactiveVal(FALSE)
    df_all <- reactive({
      req(store$page_ready("disposal"))
      get_sheet(store, "Disposal")
    })
    filtered <- reactive({
      df <- df_all(); q <- trimws(input$search %||% "")
      if (nrow(df) && nzchar(q)) {
        text <- apply(strip_internal_columns(df), 1, paste, collapse=" | ")
        df <- df[grepl(q, text, ignore.case=TRUE), , drop=FALSE]
      }
      df
    })
    output$table <- renderDT({
      display <- safe_display_df(filtered(), Inf)
      datatable(display, rownames=FALSE, selection="single",
                options=compact_dt_options(15, scrollX=ncol(display)>6, columns=names(display)), class="stripe hover")
    }, server=FALSE)
    observeEvent(input$table_rows_selected, {i <- input$table_rows_selected; df <- filtered(); if(length(i)) {selected_id(df$.row_id[i]); drawer_open(TRUE)}})
    selected <- reactive({df <- df_all(); if(is.null(selected_id())) NULL else df[df$.row_id==selected_id(),,drop=FALSE]})
    output$drawer <- renderUI({
      if (!isTRUE(drawer_open()) || is.null(selected())) return(NULL)
      div(class="drawer-backdrop",
          div(class="record-drawer",
              div(class="drawer-header",
                  div(span(class="drawer-eyebrow","Disposal"),h2("Disposal Details")),
                  actionButton(ns("close_drawer"),"×",class="drawer-close",title="Close")),
              div(class="drawer-actions",
                  actionButton(ns("edit"),"Edit",class="btn-primary-soft"),
                  actionButton(ns("delete"),"Delete",class="btn-danger-soft")),
              div(class="drawer-body",record_detail_ui(selected(),"Disposal details"))))
    })
    observeEvent(input$close_drawer, drawer_open(FALSE))
    show_editor <- function(mode) {
      if (!policy_allows(store, "inventory.dispose")) return(showNotification("You do not have permission to manage disposal records.", type="error"))
      if(mode=="edit" && is.null(selected())) return(showNotification("Select a record first.", type="warning"))
      edit_mode(mode); showModal(modalDialog(title=if(mode=="add") "Add disposal" else "Edit disposal", size="l",
                                             uiOutput(ns("form")), footer=tagList(modalButton("Cancel"), actionButton(ns("save"), "Save", class="btn-primary"))))
    }
    observeEvent(input$add, show_editor("add")); observeEvent(input$edit, show_editor("edit"))
    output$form <- renderUI(row_form_ui(ns, df_all(), if(edit_mode()=="add") NULL else selected(), locked_columns = "Disposal ID", select_choices=field_choices_for_columns(store,names(df_all())[inventory_is_unit_column(names(df_all()))])))
    observeEvent(input$save, {
      if (!policy_allows(store, "inventory.dispose")) return(showNotification("You do not have permission to manage disposal records.", type="error"))
      df <- df_all(); row <- collect_row_form(input, df, locked_columns = "Disposal ID")
      if(edit_mode()=="edit") {idx <- which(df$.row_id==selected_id()); for(nm in names(row)) df[idx,nm] <- row[[nm]][1]}
      else {id_col<-find_col(df,c("^Disposal ID$"));if(!is.null(id_col))row[[id_col]]<-next_stable_id(store,"Disposal");row$.row_id <- if(nrow(df)) max(df$.row_id,na.rm=TRUE)+1 else 1; df <- bind_rows(df,row); selected_id(row$.row_id[1])}
      set_sheet(store,"Disposal",df); removeModal(); showNotification("Disposal record saved and previous file backed up.")
    })
    observeEvent(input$delete, {
      if (!policy_allows(store, "inventory.dispose")) return(showNotification("You do not have permission to manage disposal records.", type="error"))
      if(is.null(selected())) return(showNotification("Select a record first.", type="warning"))
      showModal(modalDialog(title="Delete disposal record", p("Delete this record from the workbook session?"),
                            footer=tagList(modalButton("Cancel"),actionButton(ns("confirm_delete"),"Delete",class="btn-danger"))))
    })
    observeEvent(input$confirm_delete, {if(!policy_allows(store, "inventory.dispose"))return(showNotification("You do not have permission to manage disposal records.",type="error"));df<-df_all();df<-df[df$.row_id!=selected_id(),,drop=FALSE];set_sheet(store,"Disposal",df);selected_id(NULL);drawer_open(FALSE);removeModal();showNotification("Disposal record deleted and previous file backed up.")})
    output$export <- downloadHandler(filename=function() paste0("Disposal_",Sys.Date(),".csv"),content=function(file) write.csv(strip_internal_columns(filtered()),file,row.names=FALSE,na=""))
  })
}
# GuLab UI toolkit 1.8.1 installed
