#' Null-coalesce
#' @keywords internal
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) y else x
}

#' Resolve project root (works in scripts, package, and RStudio)
#' @export
project_root <- function() {
  if (requireNamespace("here", quietly = TRUE)) {
    root <- tryCatch(here::here(), error = function(e) NULL)
    if (!is.null(root) && dir.exists(root)) {
      return(root)
    }
  }
  getwd()
}

#' Load package config, with optional R_CONFIG_ACTIVE override
#' @param config_file Path relative to project root
#' @export
load_app_config <- function(config_file = "config/config.yml") {
  path <- file.path(project_root(), config_file)
  if (!file.exists(path)) {
    stop("Config not found: ", path, call. = FALSE)
  }
  config::get(file = path)
}
