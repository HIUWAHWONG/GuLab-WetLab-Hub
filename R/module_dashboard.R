# Dashboard layout helpers (v1.7.0). Pure UI builders; the reactive outputs they reference live in app.R.

# Four equal-width quick actions shown below the search bar.
dash_quick_action_strip <- function(store) {
  qa <- function(id, title, detail, primary = FALSE) {
    tags$button(type = "button", id = id, class = paste("btn action-button dash-qa", if (primary) "is-primary"),
      span(class = "dash-qa-t", title), span(class = "dash-qa-d", detail))
  }
  div(class = "dash-quick",
    if (policy_allows(store, "purchase.view")) qa("dash_qa_new", "+ New Request", "Ask for an item or service", primary = TRUE),
    if (policy_allows(store, "inventory.view")) qa("dash_qa_ln2", "LN2 Tanks", "Open the tank layouts"),
    if (policy_allows(store, "inventory.view")) qa("dash_qa_inventory", "Quick Inventory", "Find or update stock"),
    if (policy_allows(store, "inventory.view")) qa("dash_qa_protocols", "Protocols", "Lab methods and SOPs"))
}

# Role-based two-column body: 40% left / 60% right.
# Lab_User: left = My Active Requests + My LN2 Boxes; right = their own requisitions list.
# Admin: left = compact Action Items; right = Project Budgets stacked over "Requisitions still waiting".
dash_board_layout <- function(store, admin, budget_ui = NULL, action_ui = NULL) {
  if (!admin) {
    return(div(class = "dash-board p4-dash dash-2col",
      div(class = "dash-board-left", uiOutput("p4_my_requests_card"), uiOutput("p4_my_boxes_card")),
      div(class = "dash-board-right",
        if (policy_allows(store, "purchase.view")) div(class = "p4-card dash-list-card", uiOutput("dashboard_requisitions_panel")))))
  }
  div(class = "dash-board p4-dash dash-2col",
    div(class = "dash-board-left", action_ui, uiOutput("p4_lab_pulse_card")),
    div(class = "dash-board-right", budget_ui,
      if (policy_allows(store, "purchase.view") || policy_allows(store, "inventory.view")) div(class = "p4-card dash-list-card", uiOutput("dashboard_requisitions_panel"))))
}
