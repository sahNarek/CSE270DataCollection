#' @keywords internal
.onLoad <- function(libname, pkgname) {
  # Defer logging setup until scrapers run; keep package load light.
  invisible(NULL)
}
