normalize_login_name <- function(x) {
  x <- trimws(as.character(x %||% ""))
  x[is.na(x)] <- ""
  x <- sub("^.*\\\\", "", x)
  x <- sub("@.*$", "", x)
  tolower(x)
}

request_value <- function(request, key) {
  value <- tryCatch(request[[key]], error = function(e) NULL)
  trimws(as.character(value %||% ""))
}

resolve_authenticated_user <- function(session) {
  request <- session$request
  configured_user <- Sys.getenv("GULAB_AUTH_USER", "")
  if (nzchar(configured_user)) {
    return(list(username = normalize_login_name(configured_user), source = "Configured authenticated identity"))
  }

  mode <- tolower(Sys.getenv("GULAB_AUTH_MODE", "auto"))
  if (identical(mode, "local_shared")) {
    candidates <- c(Sys.getenv("USERNAME", ""), Sys.getenv("USER", ""))
    os_user <- candidates[nzchar(trimws(candidates))][1] %||% ""
    return(list(username = normalize_login_name(os_user), source = "Shared local app identity"))
  }

  remote_user <- request_value(request, "REMOTE_USER")
  if (nzchar(remote_user)) {
    return(list(username = normalize_login_name(remote_user), source = "Authenticated server identity"))
  }

  if (identical(mode, "proxy")) {
    header <- Sys.getenv("GULAB_AUTH_HEADER", "HTTP_X_AUTHENTICATED_USER")
    proxy_user <- request_value(request, header)
    return(list(username = normalize_login_name(proxy_user), source = paste("Trusted SSO header", header)))
  }

  remote_addr <- request_value(request, "REMOTE_ADDR")
  host <- tolower(request_value(request, "HTTP_HOST"))
  local_request <- remote_addr %in% c("127.0.0.1", "::1", "") || grepl("^(localhost|127\\.0\\.0\\.1)(:|$)", host)
  if (mode %in% c("local", "auto") && isTRUE(local_request)) {
    candidates <- c(Sys.getenv("USERNAME", ""), Sys.getenv("USER", ""))
    os_user <- candidates[nzchar(trimws(candidates))][1] %||% ""
    return(list(username = normalize_login_name(os_user), source = "Local computer login"))
  }

  list(username = "", source = "No trusted authenticated identity")
}

access_profile <- function(store, identity) {
  username <- normalize_login_name(identity$username)
  users <- get_sheet(store, "User_Access")
  roles <- get_sheet(store, "Role_Permissions")
  user_id_col <- find_col(users, c("^User ID$"))
  name_col <- find_col(users, c("^User Name$"))
  role_col <- find_col(users, c("^Role$"))
  status_col <- find_col(users, c("^Status$"))

  denied <- list(
    authorized = FALSE, username = username, display_name = username,
    role = "", status = "", source = identity$source, permissions = list()
  )
  if (!nzchar(username) || any(vapply(list(user_id_col, role_col, status_col), is.null, logical(1)))) return(denied)
  hit <- which(tolower(trimws(as.character(users[[user_id_col]]))) == username)
  if (!length(hit)) return(denied)
  i <- hit[1]
  status <- trimws(as.character(users[[status_col]][i] %||% ""))
  role <- trimws(as.character(users[[role_col]][i] %||% ""))
  denied$display_name <- if (!is.null(name_col)) as.character(users[[name_col]][i] %||% username) else username
  denied$role <- role
  denied$status <- status
  if (!identical(tolower(status), "active")) return(denied)

  role_name_col <- find_col(roles, c("^Role$"))
  if (is.null(role_name_col)) return(denied)
  role_hit <- which(tolower(trimws(as.character(roles[[role_name_col]]))) == tolower(role))
  if (!length(role_hit)) return(denied)
  permission_cols <- setdiff(names(roles), c(".row_id", role_name_col))
  permissions <- setNames(
    lapply(permission_cols, function(col) yes_flag(roles[[col]][role_hit[1]])),
    permission_cols
  )
  denied$authorized <- TRUE
  denied$permissions <- permissions
  denied
}

has_permission <- function(store, permission) {
  profile_fn <- store$access_profile
  if (!is.function(profile_fn)) return(FALSE)
  profile <- profile_fn()
  if(identical(permission,"View Funding Projects") && is.null(profile$permissions[[permission]])) return(isTRUE(profile$authorized) && (isTRUE(profile$permissions[["View Requisitions"]]) || isTRUE(profile$permissions[["View Reports"]])))
  if(identical(permission,"Manage Funding Projects") && is.null(profile$permissions[[permission]])) permission <- "Manage Requisitions"
  aliases <- list(
    `Manage Controlled Vocabularies` = c("Manage Controlled Vocabularies", "Manage Lookup Lists")
  )
  candidates <- aliases[[permission]] %||% permission
  isTRUE(profile$authorized) && any(vapply(candidates, function(candidate) {
    isTRUE(profile$permissions[[candidate]])
  }, logical(1)))
}

permission_denied_ui <- function(profile) {
  section_card(
    "Access unavailable",
    "This application uses the computer or SSO login name and the Users / Role Permissions workbooks.",
    div(
      class = "access-denied",
      h3(if (nzchar(profile$username)) paste("Signed in as", profile$username) else "No authenticated username was received"),
      p(if (identical(tolower(profile$status %||% ""), "inactive")) {
        "This user is marked Inactive. Contact a Super Admin if access should be restored."
      } else {
        "This login is not an active authorized user. Contact a Super Admin to verify your @@account_label@@, Role and Status."
      }),
      tags$small(paste("Identity source:", profile$source))
    )
  )
}

# -----------------------------------------------------------------------------
# Lightweight per-user application login for shared-network deployments.
# Credentials are intentionally stored outside the Excel data workbooks so
# exported data bundles do not expose login hashes.
# -----------------------------------------------------------------------------

auth_credentials_path <- function(store) {
  file.path(store$backup_root, "auth", "Auth_Credentials.csv")
}

empty_auth_credentials <- function() {
  data.frame(
    `User ID` = character(),
    Salt = character(),
    `PIN Hash` = character(),
    `Updated At` = character(),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

read_auth_credentials <- function(store) {
  path <- auth_credentials_path(store)
  if (!file.exists(path) || is.na(file.info(path)$size) || file.info(path)$size == 0) {
    return(empty_auth_credentials())
  }
  out <- tryCatch(
    utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE),
    error = function(e) empty_auth_credentials()
  )
  required <- c("User ID", "Salt", "PIN Hash", "Updated At")
  for (nm in required) if (!nm %in% names(out)) out[[nm]] <- ""
  out[, required, drop = FALSE]
}

write_auth_credentials <- function(store, credentials) {
  path <- auth_credentials_path(store)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = "auth_credentials_", tmpdir = dirname(path), fileext = ".csv")
  utils::write.csv(credentials, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  if (file.exists(path)) {
    old <- paste0(path, ".previous")
    try(file.copy(path, old, overwrite = TRUE), silent = TRUE)
  }
  if (!file.rename(tmp, path)) {
    ok <- file.copy(tmp, path, overwrite = TRUE)
    unlink(tmp)
    if (!isTRUE(ok)) stop("Could not save login credentials.")
  }
  invisible(path)
}

generate_auth_salt <- function(n = 32) {
  alphabet <- c(letters, LETTERS, 0:9)
  paste(sample(alphabet, n, replace = TRUE), collapse = "")
}

hash_login_pin <- function(user_id, pin, salt) {
  if (!requireNamespace("digest", quietly = TRUE)) {
    stop("The digest package is required for shared-network login. Run install_packages.R once.")
  }
  digest::digest(
    paste(normalize_login_name(user_id), as.character(salt), as.character(pin), sep = "|"),
    algo = "sha256",
    serialize = FALSE
  )
}

valid_login_pin <- function(pin) {
  grepl("^[0-9]{6}$", trimws(as.character(pin %||% "")))
}

user_pin_is_set <- function(store, user_id) {
  user_id <- normalize_login_name(user_id)
  credentials <- read_auth_credentials(store)
  any(normalize_login_name(credentials[["User ID"]]) == user_id & nzchar(credentials[["PIN Hash"]]))
}

set_user_login_pin <- function(store, user_id, pin) {
  user_id <- normalize_login_name(user_id)
  pin <- trimws(as.character(pin %||% ""))
  if (!nzchar(user_id)) stop("Enter your @@account_label@@.")
  if (!valid_login_pin(pin)) stop("Login PIN must be exactly 6 digits.")

  profile <- access_profile(store, list(username = user_id, source = "PIN administration"))
  if (!nzchar(profile$username) || !nzchar(profile$role)) stop("This @@account_label@@ is not present in Users.")

  credentials <- read_auth_credentials(store)
  hit <- which(normalize_login_name(credentials[["User ID"]]) == user_id)
  salt <- generate_auth_salt()
  hash <- hash_login_pin(user_id, pin, salt)
  updated <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  row <- data.frame(
    `User ID` = user_id,
    Salt = salt,
    `PIN Hash` = hash,
    `Updated At` = updated,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  if (length(hit)) {
    credentials[hit[1], names(row)] <- row[1, names(row)]
    if (length(hit) > 1) credentials <- credentials[-hit[-1], , drop = FALSE]
  } else {
    credentials <- rbind(credentials, row)
  }
  write_auth_credentials(store, credentials)
  invisible(TRUE)
}

clear_user_login_pin <- function(store, user_id) {
  user_id <- normalize_login_name(user_id)
  credentials <- read_auth_credentials(store)
  keep <- normalize_login_name(credentials[["User ID"]]) != user_id
  write_auth_credentials(store, credentials[keep, , drop = FALSE])
  invisible(TRUE)
}

verify_user_login_pin <- function(store, user_id, pin) {
  user_id <- normalize_login_name(user_id)
  pin <- trimws(as.character(pin %||% ""))
  if (!nzchar(user_id) || !valid_login_pin(pin)) return(FALSE)

  profile <- access_profile(store, list(username = user_id, source = "App sign-in"))
  if (!isTRUE(profile$authorized)) return(FALSE)

  credentials <- read_auth_credentials(store)
  hit <- which(normalize_login_name(credentials[["User ID"]]) == user_id)
  if (!length(hit)) return(FALSE)
  row <- credentials[hit[1], , drop = FALSE]
  expected <- as.character(row[["PIN Hash"]][1] %||% "")
  salt <- as.character(row[["Salt"]][1] %||% "")
  if (!nzchar(expected) || !nzchar(salt)) return(FALSE)
  identical(hash_login_pin(user_id, pin, salt), expected)
}

login_user_record <- function(store, user_id) {
  user_id <- normalize_login_name(user_id)
  users <- get_sheet(store, "User_Access")
  user_id_col <- find_col(users, c("^User ID$"))
  name_col <- find_col(users, c("^User Name$"))
  role_col <- find_col(users, c("^Role$"))
  status_col <- find_col(users, c("^Status$"))
  if (!nzchar(user_id) || any(vapply(list(user_id_col, role_col, status_col), is.null, logical(1)))) return(NULL)
  hit <- which(normalize_login_name(users[[user_id_col]]) == user_id)
  if (!length(hit)) return(NULL)
  i <- hit[1]
  list(
    user_id = user_id,
    display_name = if (!is.null(name_col)) trimws(as.character(users[[name_col]][i] %||% user_id)) else user_id,
    role = trimws(as.character(users[[role_col]][i] %||% "")),
    status = trimws(as.character(users[[status_col]][i] %||% "")),
    active = identical(tolower(trimws(as.character(users[[status_col]][i] %||% ""))), "active"),
    activated = user_pin_is_set(store, user_id)
  )
}

activate_user_login <- function(store, user_id, pin) {
  record <- login_user_record(store, user_id)
  if (is.null(record)) stop("This @@account_label@@ is not defined by the lab administrator.")
  if (!isTRUE(record$active)) stop("This account is inactive. Contact a Super Admin.")
  profile <- access_profile(store, list(username = record$user_id, source = "Account activation"))
  if (!isTRUE(profile$authorized)) stop("This account does not have a valid active role. Contact a Super Admin.")
  if (isTRUE(record$activated)) stop("This account is already activated. Sign in with the existing PIN or ask a Super Admin to reset the login.")
  set_user_login_pin(store, record$user_id, pin)
  invisible(record)
}

app_login_ui <- function(message = NULL, mode = "signin", activation_user = NULL, pin_carried = FALSE) {
    if (identical(mode, "activate")) {
        display_name <- trimws(as.character(activation_user$display_name %||% activation_user$user_id %||% ""))
        user_id <- trimws(as.character(activation_user$user_id %||% ""))
        role <- trimws(as.character(activation_user$role %||% ""))
        return(div(class = "login-page-wrap", div(class = "login-card", div(class = "login-brand-row", tags$img(src = "GuLab_Icon_LargeTransparent.ico", class = "login-brand-icon", alt = "", width = 58L, height = 58L, `aria-hidden` = "true"), div(class = "login-brand-text", h2("Gu Lab Wet Lab Hub"), p(class = "login-brand-caption", "Activate your account"))), p(class = "login-subtitle", if (isTRUE(pin_carried)) "Re-enter the PIN you just typed to activate your account." else "Create a 6-digit lab PIN to activate your assigned account."), div(class = "activation-account-summary", div(tags$strong(display_name)), 
            div(class = "activation-user-id", paste0(local({x <- "@@account_label@@"; paste0(toupper(substr(x, 1, 1)), substring(x, 2))}), ": ", user_id)), div(class = "activation-role", paste("Role:", role))), div(style = if (isTRUE(pin_carried)) "display:none" else NULL, passwordInput("activation_pin", "Create 6-digit PIN", placeholder = "••••••", width = "100%")), passwordInput("activation_pin_confirm", if (isTRUE(pin_carried)) "Re-enter your PIN" else "Confirm PIN", placeholder = "••••••", width = "100%"), if (!is.null(message) && nzchar(message)) div(class = "login-error", message, role = "alert", `aria-live` = "polite"), actionButton("activation_submit", 
            "Activate & Sign In", class = "btn btn-primary login-submit"), actionButton("activation_cancel", "Back to Sign In", class = "btn btn-link login-secondary-action"), tags$small(class = "login-help", "Activation does not change your assigned role or permissions."))))
    }
    div(class = "login-page-wrap", div(class = "login-card", div(class = "login-brand-row", tags$img(src = "GuLab_Icon_LargeTransparent.ico", class = "login-brand-icon", alt = "", width = 58L, height = 58L, `aria-hidden` = "true"), div(class = "login-brand-text", h2("Gu Lab Wet Lab Hub"), p(class = "login-brand-caption", "Inventory, protocols & purchasing"))), p(class = "login-subtitle", "Sign in with your @@account_label@@ and lab PIN."), textInput("login_user_id", local({x <- "@@account_label@@"; paste0(toupper(substr(x, 1, 1)), substring(x, 2))}), placeholder = "e.g. jdoe", 
        width = "100%"), passwordInput("login_pin", "6-digit PIN", placeholder = "••••••", width = "100%"), if (!is.null(message) && nzchar(message)) 
        div(class = "login-error", message, role = "alert", `aria-live` = "polite"), actionButton("login_submit", "Sign In", class = "btn btn-primary login-submit"), actionButton("login_activate_start", "First time? Activate your account", class = "btn btn-link login-secondary-action"), tags$small(class = "login-help", "Use the account assigned by your lab administrator. Need access or a PIN reset? Contact an administrator.")))
}
