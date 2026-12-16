# Phase 3 helpers (v1.4.48): admin-only inventory creation, verify-on-touch, Dymo labels, generic box grids, release notes.
# Nothing here changes data unless a caller asks for it; every schema helper is idempotent.

# ---- 1. Who may create new inventory items ---------------------------------------------------------------------------
# Only inventory administrators add NEW items (rows) to any INV_* table. Everyone with "Manage Inventory" keeps the daily work
# (edit, take out, tank boxes, requisitions). Roles are compared in a spelling-tolerant way ("Super Admin" = "Super_Admin").
inventory_role_key <- function(x) gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(trimws(as.character(x %||% "")))))
inventory_admin_roles <- c("super_admin", "inventory_manager")
inventory_profile_can_add <- function(profile) {
  if (!isTRUE(profile$authorized)) return(FALSE)
  if (!isTRUE(profile$permissions[["Manage Inventory"]])) return(FALSE)
  explicit <- profile$permissions[["Add Inventory Items"]]          # optional column in Role_Permissions: lets the lab grant / withdraw it per role
  if (!is.null(explicit)) return(isTRUE(explicit))
  inventory_role_key(profile$role) %in% inventory_admin_roles
}
inventory_can_add <- function(store) {
  fn <- store$access_profile
  if (!is.function(fn)) return(FALSE)
  isTRUE(tryCatch(inventory_profile_can_add(fn()), error = function(e) FALSE))
}
inventory_add_denied_msg <- "Only an inventory administrator (Super_Admin or Inventory_Manager) can add new items. Ask an admin to add it, or submit a requisition."
inventory_require_add <- function(store) { if (!inventory_can_add(store)) stop(inventory_add_denied_msg, call. = FALSE); invisible(TRUE) }
