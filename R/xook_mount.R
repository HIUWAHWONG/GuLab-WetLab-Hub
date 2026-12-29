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
  if (!head && ext %in% c("html", "htm")) body <- xook_inject_upset(xook_inject_dropzone(xook_inject_home_tweaks(body)))
  shiny::httpResponse(200, content_type = type, content = body, headers = list("Cache-Control" = "no-cache, must-revalidate"))
}

# v1.17.0: adds www/xook-home.css/js (tab bar without scrollbar, SVG arrows) to served Xook pages (response only; the Xook folder is never changed).
xook_inject_home_tweaks <- function(body) {
  root <- if (exists("APP_ROOT", inherits = TRUE)) get("APP_ROOT", inherits = TRUE) else "."
  fc <- file.path(root, "www", "xook-home.css"); fj <- file.path(root, "www", "xook-home.js")
  if (!file.exists(fc) || !file.exists(fj)) return(body)
  tryCatch({
    html <- rawToChar(body); Encoding(html) <- "UTF-8"
    if (grepl("gl-arrow", html, fixed = TRUE)) return(body)
    css <- paste(readLines(fc, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    js <- paste(readLines(fj, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    add <- paste0("<style>", css, "</style><script>", js, "</script>")
    html <- if (grepl("</body>", html, fixed = TRUE)) sub("</body>", paste0(add, "</body>"), html, fixed = TRUE) else paste0(html, add)
    charToRaw(enc2utf8(html))
  }, error = function(e) body)
}

# v1.16.0: adds the shared dropzone CSS/JS to served Xook pages (response only; the Xook folder itself is never changed).
xook_inject_dropzone <- function(body) {
  root <- if (exists("APP_ROOT", inherits = TRUE)) get("APP_ROOT", inherits = TRUE) else "."
  fl <- file.path(root, "www", c("dropzone.css", "dropzone.js", "workbench.css", "workbench.js"))
  if (!all(file.exists(fl))) return(body)
  tryCatch({
    html <- rawToChar(body); Encoding(html) <- "UTF-8"
    if (grepl("gl-dz", html, fixed = TRUE)) return(body)
    rd <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    add <- paste0("<style>", rd(fl[1]), "\n", rd(fl[3]), "</style><script>", rd(fl[2]), "</script><script>", rd(fl[4]), "</script>")
    html <- if (grepl("</body>", html, fixed = TRUE)) sub("</body>", paste0(gsub("\\", "\\\\", add), "</body>"), html, fixed = FALSE) else paste0(html, add)
    charToRaw(enc2utf8(html))
  }, error = function(e) body)
}

# v1.19.0: adds www/upset-table.css/js (UpSet plot Table / Lists input, padding and result-summary fixes) to served Xook pages (response only).
xook_inject_upset <- function(body) {
  root <- if (exists("APP_ROOT", inherits = TRUE)) get("APP_ROOT", inherits = TRUE) else "."
  fc <- file.path(root, "www", "upset-table.css"); fj <- file.path(root, "www", "upset-table.js")
  if (!file.exists(fc) || !file.exists(fj)) return(body)
  tryCatch({
    html <- rawToChar(body); Encoding(html) <- "UTF-8"
    if (grepl("gl-ut-seg", html, fixed = TRUE)) return(body)
    rd <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    add <- paste0("<style>", rd(fc), "</style><script>", rd(fj), "</script>")
    pos <- gregexpr("</body>", html, fixed = TRUE)[[1]]
    html <- if (pos[1] > 0) { k <- pos[length(pos)]; paste0(substr(html, 1, k - 1), add, substr(html, k, nchar(html))) } else paste0(html, add)
    charToRaw(enc2utf8(html))
  }, error = function(e) body)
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
