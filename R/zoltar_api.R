# Thin helpers around zoltr for the raw snapshot (src/00_snapshot_zoltar.R).
#
# zoltr handles authentication. Raw JSON is fetched with httr so that the
# snapshot stores Zoltar's own bytes, unparsed and unmodified. Credentials are
# read from Z_USERNAME and Z_PASSWORD and are never written or printed.

zoltar_connect <- function(host = ZOLTAR_HOST) {
  user <- Sys.getenv("Z_USERNAME")
  pass <- Sys.getenv("Z_PASSWORD")
  if (!nzchar(user) || !nzchar(pass)) {
    stop("Set Z_USERNAME and Z_PASSWORD in the environment (for example in ",
         "~/.Renviron) before running this script.", call. = FALSE)
  }
  conn <- zoltr::new_connection(host = host)
  zoltr::zoltar_authenticate(conn, user, pass)
  conn
}

#' GET a Zoltar URL and return the body as text.
#'
#' Retries on network errors, 429 and 5xx with exponential backoff, and
#' re-authenticates once on 401 (expired token). Returns NULL on 404 when
#' allow_404 is TRUE.
zoltar_get_text <- function(conn, url, tries = 6L, allow_404 = FALSE) {
  reauthed <- FALSE
  for (attempt in seq_len(tries)) {
    resp <- tryCatch(
      httr::GET(url,
                httr::add_headers(Authorization = paste0("JWT ", conn$session$token)),
                httr::accept_json(),
                httr::timeout(180)),
      error = function(e) e
    )
    if (inherits(resp, "error")) {
      Sys.sleep(min(60, 2^attempt))
      next
    }
    code <- httr::status_code(resp)
    if (code == 401L && !reauthed) {
      zoltr::zoltar_authenticate(conn, Sys.getenv("Z_USERNAME"), Sys.getenv("Z_PASSWORD"))
      reauthed <- TRUE
      next
    }
    if (code == 404L && allow_404) return(NULL)
    if (code == 429L || code >= 500L) {
      Sys.sleep(min(60, 2^attempt))
      next
    }
    httr::stop_for_status(resp, task = paste("GET", url))
    return(httr::content(resp, as = "text", encoding = "UTF-8"))
  }
  stop("GET failed after ", tries, " attempts: ", url, call. = FALSE)
}

# Write text byte-for-byte, via a temporary file, so an interrupted run never
# leaves a truncated file behind.
write_text_atomic <- function(text, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".part")
  con <- file(tmp, open = "wb")
  writeBin(charToRaw(enc2utf8(text)), con)
  close(con)
  if (!file.rename(tmp, path)) stop("could not write ", path, call. = FALSE)
  invisible(path)
}

# TRUE if the file exists, is non-empty and parses as JSON.
is_valid_json_file <- function(path) {
  if (!file.exists(path) || file.size(path) == 0) return(FALSE)
  txt <- readChar(path, file.size(path), useBytes = TRUE)
  isTRUE(jsonlite::validate(txt))
}

# Fetch a URL into a file unless a valid copy is already there (resumable).
fetch_json_to <- function(conn, url, path, allow_404 = FALSE) {
  if (is_valid_json_file(path)) return("cached")
  txt <- zoltar_get_text(conn, url, allow_404 = allow_404)
  if (is.null(txt)) return("missing")
  if (!isTRUE(jsonlite::validate(txt))) {
    stop("response is not JSON: ", url, call. = FALSE)
  }
  write_text_atomic(txt, path)
  "fetched"
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
