# =========================================================================
# earthdata_download.R
# Shared helper: download a file from NASA Earthdata (incl. the former
# SEDAC archive, now at data.earthdata.nasa.gov) with Earthdata Login.
#
# Credentials are NEVER stored in code. They are read from, in order:
#   1. ~/.netrc (or the file named in $NETRC) containing
#        machine urs.earthdata.nasa.gov login <user> password <pass>
#   2. env vars EARTHDATA_USER / EARTHDATA_PASS (e.g. in a git-ignored
#      .Renviron); a temporary netrc is written for the call and deleted.
#
# Earthdata redirects each request to urs.earthdata.nasa.gov for login and
# back; curl needs the netrc entry for that host plus a cookie jar.
# =========================================================================

earthdata_netrc <- function() {
  netrc <- Sys.getenv("NETRC", unset = path.expand("~/.netrc"))
  if (file.exists(netrc) &&
      any(grepl("urs.earthdata.nasa.gov", readLines(netrc, warn = FALSE), fixed = TRUE))) {
    return(list(path = netrc, temporary = FALSE))
  }
  user <- Sys.getenv("EARTHDATA_USER")
  pass <- Sys.getenv("EARTHDATA_PASS")
  if (user == "" || pass == "") {
    stop("No Earthdata Login credentials found. Add\n",
         "  machine urs.earthdata.nasa.gov login <user> password <pass>\n",
         "to ~/.netrc (chmod 600), or set EARTHDATA_USER / EARTHDATA_PASS in ",
         "a git-ignored .Renviron.", call. = FALSE)
  }
  tmp <- tempfile("netrc_")
  file.create(tmp)
  Sys.chmod(tmp, "0600")
  writeLines(sprintf("machine urs.earthdata.nasa.gov login %s password %s", user, pass), tmp)
  list(path = tmp, temporary = TRUE)
}

#' Download one Earthdata URL to dest_path (skips if it already exists).
#' Writes to a .part file first so an interrupted download never looks complete.
#' @return dest_path on success, NULL on failure.
earthdata_download <- function(url, dest_path, max_retries = 3) {
  if (file.exists(dest_path)) {
    cat(sprintf("  Skipping %s (already downloaded)\n", basename(dest_path)))
    return(dest_path)
  }
  nrc <- earthdata_netrc()
  cookies <- tempfile("edl_cookies_")
  on.exit({
    if (nrc$temporary) unlink(nrc$path)
    unlink(cookies)
  }, add = TRUE)

  part <- paste0(dest_path, ".part")
  for (attempt in seq_len(max_retries)) {
    cat(sprintf("  Attempt %d/%d: %s\n", attempt, max_retries, basename(dest_path)))
    h <- curl::new_handle(netrc = 1L, netrc_file = nrc$path,
                          cookiefile = cookies, cookiejar = cookies,
                          followlocation = TRUE, failonerror = TRUE,
                          connecttimeout = 60)
    ok <- tryCatch({
      curl::curl_download(url, part, handle = h, quiet = TRUE)
      TRUE
    }, error = function(e) {
      cat("    failed:", conditionMessage(e), "\n")
      FALSE
    })
    if (ok) {
      file.rename(part, dest_path)
      return(dest_path)
    }
    unlink(part)
    if (attempt < max_retries) Sys.sleep(5)
  }
  NULL
}
