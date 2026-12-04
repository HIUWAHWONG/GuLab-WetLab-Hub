# Stay signed in: after a successful sign-in the browser keeps a random token (30 days, renewed on use).
# A reload, a dropped connection or a server restart then signs the person in again without the PIN.
# Only a hash of the token is stored (data/system/login_tokens.json). Sign out removes it.
GULAB_TOKEN_DAYS <- 30
gulab_token_path <- function() file.path(DATA_ROOT, "system", "login_tokens.json")
gulab_token_hash <- function(tok) digest::digest(as.character(tok), algo = "sha256", serialize = FALSE)
gulab_token_read <- function() {
  f <- gulab_token_path(); if (!file.exists(f)) return(list())
  tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list())
}
gulab_token_write <- function(x) {
  f <- gulab_token_path(); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  lock <- paste0(f, ".lock"); for (i in 1:30) { if (dir.create(lock, showWarnings = FALSE)) break; Sys.sleep(0.05) }
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  tmp <- paste0(f, ".tmp"); writeLines(jsonlite::toJSON(x, auto_unbox = TRUE, pretty = TRUE), tmp, useBytes = TRUE); file.copy(tmp, f, overwrite = TRUE); unlink(tmp)
}
gulab_token_prune <- function(x) { now <- Sys.time(); Filter(function(e) { d <- suppressWarnings(as.POSIXct(e$expires, tz = "UTC")); !is.na(d) && d > now }, x) }
gulab_token_issue <- function(user_id) {
  seed <- paste(runif(8), format(Sys.time(), "%OS6"), Sys.getpid(), tempfile(), proc.time()[[3]], user_id)
  tok <- paste0(digest::digest(seed, algo = "sha256", serialize = FALSE), digest::digest(paste(rev(strsplit(seed, "")[[1]]), collapse = ""), algo = "md5", serialize = FALSE))
  x <- gulab_token_prune(gulab_token_read())
  x[[gulab_token_hash(tok)]] <- list(user = user_id, expires = format(Sys.time() + GULAB_TOKEN_DAYS * 86400, "%Y-%m-%d %H:%M:%S", tz = "UTC"))
  gulab_token_write(x); tok
}
# Returns the user id for a valid token (and renews it), otherwise "".
gulab_token_check <- function(tok) {
  tok <- trimws(as.character(tok %||% "")); if (nchar(tok) < 32L) return("")
  x <- gulab_token_prune(gulab_token_read()); h <- gulab_token_hash(tok); e <- x[[h]]
  if (is.null(e)) return("")
  x[[h]]$expires <- format(Sys.time() + GULAB_TOKEN_DAYS * 86400, "%Y-%m-%d %H:%M:%S", tz = "UTC"); gulab_token_write(x)
  as.character(e$user)
}
gulab_token_revoke <- function(tok) {
  tok <- trimws(as.character(tok %||% "")); if (!nzchar(tok)) return(invisible())
  x <- gulab_token_read(); x[[gulab_token_hash(tok)]] <- NULL; gulab_token_write(gulab_token_prune(x))
}
