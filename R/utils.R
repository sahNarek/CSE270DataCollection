#' Null-coalesce
#' @keywords internal
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) y else x
}

#' Resolve project root (works in scripts, package, and RStudio)
#' @export
project_root <- function() {
  src <- collection_source_root()
  if (!is.null(src)) {
    return(src)
  }
  if (requireNamespace("here", quietly = TRUE)) {
    root <- tryCatch(here::here(), error = function(e) NULL)
    if (!is.null(root) && dir.exists(root)) {
      return(root)
    }
  }
  getwd()
}

is_collection_root <- function(path) {
  desc <- file.path(path, "DESCRIPTION")
  if (!file.exists(desc)) {
    return(FALSE)
  }
  pkg <- tryCatch(
    unname(read.dcf(desc, fields = "Package")[1, 1]),
    error = function(e) NA_character_
  )
  identical(pkg, "Cse270DataCollection")
}

#' Git working copy of Cse270DataCollection (not the installed library)
#'
#' Walks parents of the working directory and of `here::here()`, and also
#' checks a sibling `CSE270DataCollection` folder (lecture repo layout).
#'
#' @return Path or NULL
#' @keywords internal
collection_source_root <- function() {
  env <- Sys.getenv("CSE270_DATA_COLLECTION", unset = "")
  starts <- c(
    env,
    tryCatch(here::here(), error = function(e) NULL),
    getwd()
  )
  starts <- unique(starts[!vapply(starts, function(p) {
    is.null(p) || !nzchar(p)
  }, logical(1))])

  for (start in starts) {
    d <- tryCatch(normalizePath(start, mustWork = FALSE), error = function(e) start)
    for (i in seq_len(8L)) {
      if (is_collection_root(d)) {
        return(normalizePath(d))
      }
      sibling <- file.path(d, "CSE270DataCollection")
      if (is_collection_root(sibling)) {
        return(normalizePath(sibling))
      }
      parent <- dirname(d)
      if (identical(parent, d)) {
        break
      }
      d <- parent
    }
  }
  NULL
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
