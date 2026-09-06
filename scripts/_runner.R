#!/usr/bin/env Rscript
# Shared runner bootstrap used by individual scrape scripts

runner_bootstrap <- function() {
  suppressPackageStartupMessages({
    if (!requireNamespace("devtools", quietly = TRUE)) {
      install.packages("devtools", repos = "https://cloud.r-project.org")
    }
  })
  root <- tryCatch(
    rprojroot::find_root(rprojroot::is_r_package),
    error = function(e) getwd()
  )
  setwd(root)
  devtools::load_all(root, quiet = TRUE)
  setup_logging()
  invisible(root)
}

runner_finish <- function(name, updated, season_col) {
  seasons <- as.numeric(updated[[season_col]])
  logger::log_info(
    "{name} complete: rows={nrow(updated)}, seasons={min(seasons, na.rm = TRUE)}-{max(seasons, na.rm = TRUE)}"
  )
  message(sprintf(
    "%s ready: %d rows, seasons %s-%s",
    name,
    nrow(updated),
    min(seasons, na.rm = TRUE),
    max(seasons, na.rm = TRUE)
  ))
  invisible(updated)
}
