# GuLab ERP auto-login (BETA) - store the ERP account in Windows Credential Manager (not in any file).
# Run once:   GuLab_Admin.bat, option 9          To remove: Rscript tools\Set_ERP_Credentials.R remove
# To switch auto-login off without removing: create an empty file named erp_autologin_off.txt next to app.R.
if (!requireNamespace("keyring", quietly = TRUE)) install.packages("keyring", repos = "https://cloud.r-project.org")
svc <- "GuLab_ERP"
if (identical(commandArgs(TRUE)[1], "remove")) {
  for (u in keyring::key_list(svc)$username) keyring::key_delete(svc, u)
  cat("ERP credentials removed.\n"); quit(save = "no")
}
cat("ERP user name: "); u <- trimws(readLines(file("stdin"), n = 1))
if (!nzchar(u)) stop("No user name entered.")
keyring::key_set(svc, u, prompt = "ERP password (typing is hidden): ")
cat("Saved. The app will now sign in to ERP automatically when ERP shows the login page.\n")
