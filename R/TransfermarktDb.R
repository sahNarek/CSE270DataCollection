#' Resolve the Transfermarkt duckdb dump
#'
#' Looks at an explicit path, `TM_DUCKDB` / `GOAT_TM_DUCKDB`, config
#' `goat_football$duckdb_path`, then a sibling `transfermarkt-datasets` repo.
#'
#' @param path Optional explicit path
#' @return Normalized existing path
#' @export
find_transfermarkt_duckdb <- function(path = NULL) {
  cfg_path <- tryCatch(
    load_app_config()$goat_football$duckdb_path,
    error = function(e) NULL
  )
  env <- Sys.getenv("TM_DUCKDB", unset = "")
  if (!nzchar(env)) {
    env <- Sys.getenv("GOAT_TM_DUCKDB", unset = "")
  }

  expand <- function(p) {
    if (is.null(p) || !nzchar(p)) {
      return(character())
    }
    if (!grepl("^(/|[A-Za-z]:)", p)) {
      p <- file.path(project_root(), p)
    }
    p
  }

  sibling_dump <- file.path(
    project_root(), "..", "transfermarkt-datasets", "data",
    "transfermarkt-datasets.duckdb"
  )
  walk_dump <- NULL
  d <- tryCatch(normalizePath(getwd(), mustWork = FALSE), error = function(e) getwd())
  for (i in seq_len(8L)) {
    cand <- file.path(d, "transfermarkt-datasets", "data", "transfermarkt-datasets.duckdb")
    if (file.exists(cand)) {
      walk_dump <- cand
      break
    }
    parent <- dirname(d)
    if (identical(parent, d)) {
      break
    }
    d <- parent
  }

  candidates <- c(
    path,
    env,
    expand(cfg_path),
    sibling_dump,
    walk_dump
  )
  hit <- candidates[nzchar(candidates) & file.exists(candidates)]
  if (length(hit) == 0) {
    stop(
      "Transfermarkt duckdb not found. Set TM_DUCKDB or goat_football$duckdb_path.",
      call. = FALSE
    )
  }
  normalizePath(hit[[1]])
}

#' Read-only handle to the Transfermarkt duckdb
#'
#' @export
TransfermarktDb <- R6::R6Class(
  "TransfermarktDb",
  public = list(
    #' @field path Duckdb file path
    path = NULL,

    #' @description Locate the dump
    #' @param path Optional explicit path
    initialize = function(path = NULL) {
      self$path <- find_transfermarkt_duckdb(path)
      logger::log_info("TransfermarktDb path={self$path}")
    },

    #' @description Open a connection
    #' @param read_only Open read-only
    connect = function(read_only = TRUE) {
      if (!requireNamespace("DBI", quietly = TRUE) ||
          !requireNamespace("duckdb", quietly = TRUE)) {
        stop("Packages 'DBI' and 'duckdb' are required", call. = FALSE)
      }
      DBI::dbConnect(duckdb::duckdb(), self$path, read_only = read_only)
    }
  )
)
