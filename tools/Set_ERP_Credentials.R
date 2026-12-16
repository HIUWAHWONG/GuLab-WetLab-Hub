# GuLab ERP auto-login - store the ERP account ENCRYPTED on this (host) PC. Run once on the host:  GuLab_Admin.bat, option 9
#   Rscript tools\Set_ERP_Credentials.R            store / replace  (Windows: DPAPI file; elsewhere: sodium + local key file)
#   Rscript tools\Set_ERP_Credentials.R keyring     store in Windows Credential Manager instead (the v1.4.x way)
#   Rscript tools\Set_ERP_Credentials.R status      show where credentials are stored (never prints the password)
#   Rscript tools\Set_ERP_Credentials.R remove      delete both
# The password is never written in plain text, never sent over the network and never committed (see .gitignore).
# To switch auto-login off without removing: create an empty file named erp_autologin_off.txt next to app.R.
Sys.setenv(GULAB_APP_ROOT = normalizePath(getwd()))
source("R/erp_credentials.R", encoding = "UTF-8")
a <- commandArgs(TRUE)[1]; if (is.na(a)) a <- ""
if (identical(a, "remove")) {
  erp_cred_remove()
  if (requireNamespace("keyring", quietly = TRUE)) for (u in tryCatch(keyring::key_list("GuLab_ERP")$username, error = function(e) character())) keyring::key_delete("GuLab_ERP", u)
  cat("ERP credentials removed.\n"); quit(save = "no")
}
if (identical(a, "status")) {
  kr <- requireNamespace("keyring", quietly = TRUE) && tryCatch(nrow(keyring::key_list("GuLab_ERP")) > 0, error = function(e) FALSE)
  cat("Encrypted host file:", if (erp_cred_exists()) "present" else "not set", "\nWindows Credential Manager:", if (kr) "present" else "not set", "\n"); quit(save = "no")
}
for (p in c("jsonlite", if (!erp_cred_is_windows()) "sodium", if (identical(a, "keyring")) "keyring")) if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
cat("ERP user name: "); u <- trimws(readLines(file("stdin"), n = 1)); if (!nzchar(u)) stop("No user name entered.")
if (identical(a, "keyring")) {
  keyring::key_set("GuLab_ERP", u, prompt = "ERP password (typing is hidden): ")
} else {
  pw <- Sys.getenv("GULAB_ERP_PASSWORD_ONCE", ""); if (!nzchar(pw)) { cat("ERP password (typing is visible in this window - close it afterwards): "); pw <- readLines(file("stdin"), n = 1) }
  erp_cred_save(u, pw)
}
cat("Saved. The host will sign in to ERP automatically, and remote admins can use 'Sync via host'.\n")
