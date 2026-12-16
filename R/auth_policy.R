# Declarative permission policy (v1.5.0). One table says who may do what; the rest of the app asks policy_allows(store, "<action>")
# instead of scattering role / permission checks. Roles and per-role switches still come from the Role_Permissions workbook, so a lab
# can change them without touching code. Behaviour is unchanged from v1.4.49: every action below is the exact rule the old code used.
#
# rule kinds:  perm        - the Role_Permissions column(s) named in `perm` is Yes (has_permission, alias-aware)
#              all         - every permission in `perm` is Yes
#              admin_role  - role is Super_Admin / Inventory_Manager (spelling tolerant)
#              admin_or_perm - admin role OR the permission is Yes
#              add_items   - Manage Inventory AND (optional "Add Inventory Items" column, else admin role)
GULAB_ADMIN_ROLES <- c("super_admin", "inventory_manager")
GULAB_POLICY <- list(
  `dashboard.view`        = list(rule = "perm", perm = "View Dashboard", note = "see the Dashboard"),
  `dashboard.admin_view`  = list(rule = "admin_or_perm", perm = "Manage Requisitions", note = "admin Dashboard (purchasing queue, low stock) instead of the personal one"),
  `inventory.view`        = list(rule = "perm", perm = "View Inventory", note = "open inventory pages"),
  `inventory.edit`        = list(rule = "perm", perm = "Manage Inventory", note = "edit items, tank / freezer boxes, labels"),
  `inventory.add`         = list(rule = "add_items", perm = "Manage Inventory", note = "create NEW inventory items (admins only unless the role has Add Inventory Items)"),
  `inventory.take_out`    = list(rule = "perm", perm = "Manage Inventory", note = "-1 / Take Out stock deduction"),
  `inventory.count`       = list(rule = "perm", perm = "Perform Physical Count", note = "physical / cycle count"),
  `inventory.dispose`     = list(rule = "perm", perm = "Dispose Items", note = "dispose items"),
  `space.store`           = list(rule = "perm", perm = "Manage Inventory", note = "put in / move / remove tubes in tanks and freezers"),
  `purchase.view`         = list(rule = "perm", perm = "View Requisitions", note = "see requisitions"),
  `purchase.manage`       = list(rule = "perm", perm = "Manage Requisitions", note = "triage, approve, split, merge, status changes"),
  `purchase.approve`      = list(rule = "perm", perm = "Manage Requisitions", note = "approve / cancel with reason"),
  `purchase.delete`       = list(rule = "all", perm = c("Manage Requisitions", "Manage Users"), note = "delete a requisition (Super Admin)"),
  `erp.sync`              = list(rule = "perm", perm = "Manage Requisitions", note = "Sync with ERP from the host session"),
  `erp.remote_trigger`    = list(rule = "admin_role", perm = character(), note = "queue a Sync with ERP from a remote browser (Super_Admin / Inventory_Manager only)"),
  `erp.credentials`       = list(rule = "super_role", perm = character(), note = "set the ERP credentials on the host from the web (Super_Admin only)"),
  `funding.view`          = list(rule = "perm", perm = "View Funding Projects", note = "see funding projects"),
  `funding.manage`        = list(rule = "perm", perm = "Manage Funding Projects", note = "edit funding projects"),
  `reports.view`          = list(rule = "perm", perm = "View Reports", note = "see reports"),
  `users.manage`          = list(rule = "perm", perm = "Manage Users", note = "manage users"),
  `permissions.manage`    = list(rule = "perm", perm = "Manage Permissions", note = "edit role permissions"),
  `workspace.manage`      = list(rule = "perm", perm = "Manage Workspace", note = "workspace / equipment setup"),
  `lists.manage`          = list(rule = "perm", perm = "Manage Controlled Vocabularies", note = "dropdown lists"),
  `data.manage`           = list(rule = "perm", perm = "Manage Data & Backup", note = "backup, restore, upgrade, ERP connection"),
  `settings.access`       = list(rule = "perm", perm = "Settings Access", note = "open Settings")
)
policy_role_key <- function(x) gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(trimws(as.character(if (is.null(x)) "" else x)))))
policy_is_admin_role <- function(profile) isTRUE(profile$authorized) && policy_role_key(profile$role) %in% GULAB_ADMIN_ROLES
policy_profile_has <- function(profile, perm) {
  if (identical(perm, "View Funding Projects") && is.null(profile$permissions[[perm]]))
    return(isTRUE(profile$authorized) && (isTRUE(profile$permissions[["View Requisitions"]]) || isTRUE(profile$permissions[["View Reports"]])))
  if (identical(perm, "Manage Funding Projects") && is.null(profile$permissions[[perm]])) perm <- "Manage Requisitions"
  cand <- if (identical(perm, "Manage Controlled Vocabularies")) c("Manage Controlled Vocabularies", "Manage Lookup Lists") else perm
  isTRUE(profile$authorized) && any(vapply(cand, function(p) isTRUE(profile$permissions[[p]]), logical(1)))
}
# Evaluate one action for a profile (a list with authorized / role / permissions). Pure: used by the app, the tests and the permission matrix.
policy_allows_profile <- function(profile, action) {
  r <- GULAB_POLICY[[action]]
  if (is.null(r)) stop("Unknown policy action: ", action, call. = FALSE)
  if (is.null(profile) || !isTRUE(profile$authorized)) return(FALSE)
  switch(r$rule,
    perm = policy_profile_has(profile, r$perm[1]),
    all = all(vapply(r$perm, function(p) policy_profile_has(profile, p), logical(1))),
    admin_role = policy_is_admin_role(profile),
    super_role = policy_role_key(profile$role) == "super_admin",
    admin_or_perm = policy_is_admin_role(profile) || policy_profile_has(profile, r$perm[1]),
    add_items = {
      if (!isTRUE(profile$permissions[["Manage Inventory"]])) FALSE
      else { explicit <- profile$permissions[["Add Inventory Items"]]; if (!is.null(explicit)) isTRUE(explicit) else policy_is_admin_role(profile) }
    },
    FALSE)
}
policy_allows <- function(store, action) {
  fn <- store$access_profile
  if (!is.function(fn)) return(FALSE)
  isTRUE(tryCatch(policy_allows_profile(fn(), action), error = function(e) FALSE))
}
policy_require <- function(store, action, msg = NULL) {
  if (!policy_allows(store, action)) stop(msg %||% paste0("Not allowed: ", GULAB_POLICY[[action]]$note %||% action), call. = FALSE)
  invisible(TRUE)
}
# action x role table for tests / documentation. roles: named list of profiles.
policy_matrix <- function(profiles, actions = names(GULAB_POLICY)) {
  m <- vapply(profiles, function(p) vapply(actions, function(a) policy_allows_profile(p, a), logical(1)), logical(length(actions)))
  dimnames(m) <- list(actions, names(profiles)); m
}
