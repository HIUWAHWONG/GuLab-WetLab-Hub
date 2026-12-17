reports_module_ui <- function(id,store=NULL) {
  allowed <- function(permission) is.null(store) || has_permission(store,permission)
  ns <- NS(id)
  div(class="reports-page",
    page_header("Reports", "Cross-category inventory and purchasing reports"),
    navset_card_tab(
      nav_panel("Inventory Summary",tagList(p(class="task-note","Needs action uses recorded operational alerts. Missing data is separate; not assessed means the expiry/minimum rule is not applied to that category."),DTOutput(ns("summary")))),
      nav_panel("Need to Purchase", DTOutput(ns("purchase"))),
      if(allowed("View Requisitions")) nav_panel("Unfulfilled Requisitions", DTOutput(ns("open_req"))),
      if(allowed("View Requisitions")) nav_panel("Supplier Lead Time",
        div(class = "slt-page",
          div(class = "slt-toolbar",
            selectInput(ns("slt_range"), NULL, c("Last 30 days", "Last 90 days", "All time"), selected = "Last 90 days", width = "160px"),
            textInput(ns("slt_q"), NULL, placeholder = "Search supplier, PO or item", width = "280px"),
            div(class = "slt-export", downloadButton(ns("slt_csv"), "Export CSV", class = "btn-secondary-soft"), downloadButton(ns("slt_xlsx"), "Export Excel", class = "btn-secondary-soft"))),
          p(class = "task-note", "Lead Time (Days) = Received At minus PO Dispatched At, for orders that reached Received or PO(s) Completed. Older orders use their PO / order and received dates."),
          h5(class = "slt-h", "By supplier"), DTOutput(ns("slt_summary")),
          h5(class = "slt-h", "Orders"), DTOutput(ns("slt_detail")))),
      if(allowed("View Funding Projects")) nav_panel(
        "Funding Summary",
        tagList(
          funding_projects_module_ui(ns("budget"), embedded = TRUE),
          tags$details(tags$summary("All-time project totals and export"),
          section_card(
            "All-time Project Totals",
            "Total Requested = Fulfilled + Pending. Fulfilled includes Received or PO(s) Completed lines; Pending includes every other non-cancelled line, including a blank Status.",
            div(
              class = "report-card-actions",
            downloadButton(
              ns("funding_export"),
              "Export funding summary",
              class = "btn-secondary-soft"
            )
          ),
            DTOutput(ns("funding"))
          )
          )
        )
      )
    )
  )
}

reports_module_server <- function(id, store, definitions) {
  moduleServer(id, function(input, output, session) {
    funding_projects_module_server("budget", store, embedded = TRUE)
    summary_with_quality <- reactive({
      req(store$page_ready("reports"))
      ensure_all_data_loaded(store)
      inventory_coverage_summary(store$sheets, active_asset_definitions(store, definitions))
    })

    output$summary <- renderDT(
      datatable(
        summary_with_quality(),
        rownames = FALSE,
        options = compact_dt_options(25, scrollX = FALSE),
        class = "stripe hover"
      )
    )

    output$purchase <- renderDT({
      req(store$page_ready("reports"))
      datatable(
        need_to_purchase(ensure_all_data_loaded(store), active_asset_definitions(store, definitions)),
        rownames = FALSE,
        options = compact_dt_options(25, scrollX = FALSE),
        class = "stripe hover"
      )
    })

    output$open_req <- renderDT({
      req(store$page_ready("reports"),policy_allows(store, "purchase.view"))
      datatable(
        requisition_display(ensure_requisition_columns(open_requisitions(get_sheet(store, "Requisitions"))), store),
        rownames = FALSE,
        options = compact_dt_options(25, columns = names(requisition_display(ensure_requisition_columns(open_requisitions(get_sheet(store, "Requisitions"))), store))),
        class = "stripe hover"
      )
    })

    slt_detail <- reactive({
      req(store$page_ready("reports"), policy_allows(store, "purchase.view"))
      supplier_lead_time_detail(ensure_requisition_columns(get_sheet(store, "Requisitions")), input$slt_range %||% "Last 90 days", input$slt_q %||% "")
    })
    slt_dt <- function(df, num) datatable(df, rownames = FALSE, selection = "none", class = "stripe hover slt-table",
      options = compact_dt_options(15, scrollX = FALSE)) |> DT::formatStyle(num, `font-variant-numeric` = "tabular-nums", `font-family` = "ui-monospace, Menlo, Consolas, monospace", `text-align` = "right")
    output$slt_summary <- renderDT(slt_dt(supplier_lead_time_summary(slt_detail()), c("Orders", "Avg Days", "Median Days", "Min Days", "Max Days")), server = FALSE)
    output$slt_detail <- renderDT(slt_dt(slt_detail(), "Lead Time (Days)"), server = FALSE)
    output$slt_csv <- downloadHandler(filename = function() paste0("Supplier_Lead_Time_", Sys.Date(), ".csv"),
      content = function(file) write.csv(slt_detail(), file, row.names = FALSE, na = ""))
    output$slt_xlsx <- downloadHandler(filename = function() paste0("Supplier_Lead_Time_", Sys.Date(), ".xlsx"),
      content = function(file) { wb <- openxlsx::createWorkbook(); openxlsx::addWorksheet(wb, "By supplier"); openxlsx::writeData(wb, "By supplier", supplier_lead_time_summary(slt_detail()))
        openxlsx::addWorksheet(wb, "Orders"); openxlsx::writeData(wb, "Orders", slt_detail()); openxlsx::saveWorkbook(wb, file, overwrite = TRUE) })

    funding_summary_data <- reactive({
      req(store$page_ready("reports"),policy_allows(store, "funding.view"))
      funding_source_summary(get_sheet(store, "Requisitions"))
    })

    output$funding <- renderDT({
      datatable(
        funding_source_display(funding_summary_data()),
        rownames = FALSE,
        selection = "none",
        options = compact_dt_options(20, scrollX = FALSE),
        class = "stripe hover"
      )
    }, server = FALSE)

    output$funding_export <- downloadHandler(
      filename = function() paste0("Funding_Source_Summary_", Sys.Date(), ".csv"),
      content = function(file) {
        write.csv(
          funding_summary_data(),
          file,
          row.names = FALSE,
          na = ""
        )
      }
    )
  })
}
# GuLab UI toolkit 1.8.1 installed
# GuLab task views 1.9.0 installed
