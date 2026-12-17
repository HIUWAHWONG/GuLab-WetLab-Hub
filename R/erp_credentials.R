# Host-local encrypted ERP credentials (v1.5.0). Self-contained: base R + sodium (or Windows DPAPI via PowerShell).
# The password is encrypted on the host PC and only ever read by the host process that runs the ERP sync. It is never sent to a browser,
# never written to the shared data folder, and the files below are listed in .gitignore.
#   Windows : DPAPI (ConvertFrom-SecureString) - the blob can only be opened by the same Windows user on the same PC.
#   Other   : sodium secretbox; the random key is a separate file with owner-only permissions next to it.
# The older Windows Credential Manager (keyring) entry keeps working and is tried first by gulab_erp_cred().
erp_cred_dir <- function() { r <- Sys.getenv("GULAB_APP_ROOT", ""); if (!nzchar(r)) r <- getwd(); r }
erp_cred_file <- function() file.path(erp_cred_dir(), ".gulab_erp_cred.enc")
erp_cred_keyfile <- function() file.path(erp_cred_dir(), ".gulab_erp_cred.key")
erp_cred_is_windows <- function() identical(.Platform$OS.type, "windows")
erp_cred_dpapi <- function(mode, text) {
  ps <- if (identical(mode, "enc")) "$s=[Console]::In.ReadToEnd().TrimEnd(\"`r\",\"`n\"); ConvertTo-SecureString $s -AsPlainText -Force | ConvertFrom-SecureString"
        else "$s=[Console]::In.ReadToEnd().Trim(); $x=ConvertTo-SecureString $s; [Runtime.InteropServices.Marshal]::PtrToStringAuto([Runtime.InteropServices.Marshal]::SecureStringToBSTR($x))"
  out <- system2("powershell", c("-NoProfile", "-NonInteractive", "-Command", shQuote(ps)), input = text, stdout = TRUE, stderr = FALSE)
  paste(out, collapse = "")
}
erp_cred_key <- function(create = FALSE) {
  kf <- erp_cred_keyfile()
  if (file.exists(kf)) return(readBin(kf, "raw", 64L))
  if (!create) return(NULL)
  k <- sodium::random(32L); writeBin(k, kf); try(Sys.chmod(kf, "0600"), silent = TRUE); k
}
# v1.6.2: the Windows Credential Manager entry (keyring service "GuLab_ERP", read by gulab_erp_cred()) and the host vault are kept in step.
# Saving writes the vault AND mirrors to keyring when that package is installed; either one is enough, so a missing 'sodium' (hard to compile
# off Windows) no longer blocks saving when keyring works. Only when neither can store the secret does saving fail.
erp_cred_keyring_ok <- function() requireNamespace("keyring", quietly = TRUE)
erp_cred_keyring_save <- function(user, pass) {
  if (!erp_cred_keyring_ok()) return(FALSE)
  tryCatch({
    for (u in tryCatch(keyring::key_list("GuLab_ERP")$username, error = function(e) character())) if (!identical(u, user)) try(keyring::key_delete("GuLab_ERP", u), silent = TRUE)
    keyring::key_set_with_value("GuLab_ERP", user, pass); TRUE
  }, error = function(e) FALSE)
}
erp_cred_save <- function(user, pass) {
  if (!nzchar(user) || !nzchar(pass)) stop("User name and password are both required.")
  payload <- jsonlite::toJSON(list(user = user, pass = pass), auto_unbox = TRUE)
  vault <- tryCatch({
    if (erp_cred_is_windows()) {
      blob <- erp_cred_dpapi("enc", as.character(payload)); if (!nzchar(blob)) stop("Windows could not encrypt the credentials (DPAPI).")
      writeLines(c("dpapi", blob), erp_cred_file())
    } else {
      if (!requireNamespace("sodium", quietly = TRUE)) stop("Package 'sodium' is needed: install.packages('sodium').")
      n <- sodium::random(24L); ct <- sodium::data_encrypt(charToRaw(as.character(payload)), erp_cred_key(TRUE), n)
      writeLines(c("sodium", sodium::bin2hex(n), sodium::bin2hex(ct)), erp_cred_file())
    }
    try(Sys.chmod(erp_cred_file(), "0600"), silent = TRUE); NULL
  }, error = function(e) e)
  kr <- erp_cred_keyring_save(user, pass)
  if (inherits(vault, "error") && !kr) stop(conditionMessage(vault), " (keyring is not available either).", call. = FALSE)
  if (inherits(vault, "error")) unlink(c(erp_cred_file(), erp_cred_keyfile()))  # never leave a half-written vault next to a working keyring entry
  invisible(TRUE)
}
erp_cred_load <- function() {
  f <- erp_cred_file(); if (!file.exists(f)) return(NULL)
  tryCatch({
    x <- readLines(f, warn = FALSE)
    js <- if (identical(x[1], "dpapi")) { if (!erp_cred_is_windows()) return(NULL); erp_cred_dpapi("dec", x[2]) }
          else if (identical(x[1], "sodium")) { k <- erp_cred_key(FALSE); if (is.null(k)) return(NULL); rawToChar(sodium::data_decrypt(sodium::hex2bin(x[3]), k, sodium::hex2bin(x[2]))) }
          else return(NULL)
    p <- jsonlite::fromJSON(js); if (is.null(p$user) || is.null(p$pass)) NULL else list(user = p$user, pass = p$pass)
  }, error = function(e) NULL)
}
erp_cred_exists <- function() file.exists(erp_cred_file())
erp_cred_remove <- function() { unlink(c(erp_cred_file(), erp_cred_keyfile())); invisible(TRUE) }
