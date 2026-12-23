# v1.11.0: Xook Lab mounted read-only under /xook (nothing inside the Xook folder is ever written or changed).
# Folder: GULAB_XOOK_DIR (default C:\INV\Xook). If it does not exist, the mount and the dashboard card are simply off.
gulab_xook_dir <- function() {
  d <- Sys.getenv("GULAB_XOOK_DIR", "")
  if (!nzchar(d)) d <- "C:\\INV\\Xook"
  d <- normalizePath(d, winslash = "/", mustWork = FALSE)
  if (dir.exists(d)) d else ""
}

# Returns a safe absolute file path inside `root` for the URL path `rel`, or "" (blocks .., encoded slashes, dot-dirs such as .git).
xook_resolve_file <- function(root, rel) {
  rel <- utils::URLdecode(sub("^/+", "", rel))
  if (grepl("\\\\|\\.\\.", rel)) return("")
  if (!nzchar(rel)) rel <- "index.html"
  parts <- strsplit(rel, "/", fixed = TRUE)[[1]]
  if (any(startsWith(parts[nzchar(parts)], "."))) return("")
  f <- file.path(root, rel)
  if (dir.exists(f)) f <- file.path(f, "index.html")
  # v1.11.2: clean URLs from Xook's client-side router (/fcs-viewer-calculator) -> try <path>.html
  if ((!file.exists(f) || dir.exists(f)) && !grepl("\\.html$", f, ignore.case = TRUE) && !grepl("/$", rel)) f <- paste0(sub("/+$", "", file.path(root, rel)), ".html")
  if (!file.exists(f) || dir.exists(f)) return("")
  f <- normalizePath(f, winslash = "/", mustWork = FALSE)
  if (!startsWith(f, paste0(sub("/+$", "", root), "/"))) return("")
  f
}

xook_file_response <- function(f, head = FALSE) {
  ext <- tolower(tools::file_ext(f))
  type <- switch(ext, html = "text/html; charset=utf-8", htm = "text/html; charset=utf-8", js = "application/javascript; charset=utf-8",
    mjs = "application/javascript; charset=utf-8", css = "text/css; charset=utf-8", json = "application/json; charset=utf-8",
    webmanifest = "application/manifest+json", svg = "image/svg+xml", txt = "text/plain; charset=utf-8", xml = "application/xml",
    wasm = "application/wasm", woff2 = "font/woff2", woff = "font/woff", ttf = "font/ttf",
    {m <- tryCatch(mime::guess_type(f), error = function(e) NULL); if (is.null(m) || is.na(m)) "application/octet-stream" else m})
  body <- if (head) raw(0) else readBin(f, "raw", file.info(f)$size)
  shiny::httpResponse(200, content_type = type, content = body, headers = list("Cache-Control" = "no-cache, must-revalidate"))
}

# Returns an httpResponse for /xook*, the harmless service-worker stub, or a root-relative Xook asset; NULL otherwise (Wet Hub continues).
xook_http <- function(req) {
  root <- gulab_xook_dir()
  if (!nzchar(root)) return(NULL)
  if (!isTRUE(req$REQUEST_METHOD %in% c("GET", "HEAD"))) return(NULL)
  head <- identical(req$REQUEST_METHOD, "HEAD")
  p <- req$PATH_INFO %||% "/"
  if (p %in% c("/sw.js", "/xook/sw.js"))   # Xook's PWA worker must never take over Wet Hub's scope
    return(shiny::httpResponse(200, "application/javascript; charset=utf-8", "self.addEventListener('install', function(){ self.skipWaiting(); });", headers = list("Cache-Control" = "no-store")))
  if (identical(p, "/xook")) return(shiny::httpResponse(302, "text/plain", "", headers = list(Location = "/xook/")))
  if (startsWith(p, "/xook/")) {
    f <- xook_resolve_file(root, substring(p, 7))
    return(if (nzchar(f)) xook_file_response(f, head) else shiny::httpResponse(404, "text/plain; charset=utf-8", "Not found in Xook"))
  }
  if (identical(p, "/")) return(NULL)   # Wet Hub's own homepage
  f <- xook_resolve_file(root, p)   # low-priority fallback for Xook's root-relative links (/js/..., /css/..., /guides.html)
  if (nzchar(f)) xook_file_response(f, head) else NULL
}

# Wraps the Wet Hub page so unknown paths fall through to Xook; "/" and everything else behave as before.
xook_wrap_ui <- function(ui) {
  f <- function(req) {
    r <- tryCatch(xook_http(req), error = function(e) NULL)
    if (!is.null(r)) return(r)
    if (identical(req$PATH_INFO, "/")) ui else NULL
  }
  attr(f, "http_methods_supported") <- c("GET", "HEAD")
  f
}

xook_nav_link <- function() {
  if (!nzchar(gulab_xook_dir())) return(NULL)
  tags$a(class = "nav-link-btn btn nav-external", href = "/xook/", target = "_blank", rel = "noopener",
    span(class = "nav-label", "Xook Calculators"), span(class = "nav-ext-arrow", "\u2197"))
}
