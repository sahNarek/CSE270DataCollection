#!/usr/bin/env Rscript
# Run all finished-season scrapers, then quality gate

source(file.path(
  tryCatch(rprojroot::find_root(rprojroot::is_r_package), error = function(e) getwd()),
  "scripts", "_runner.R"
))
root <- runner_bootstrap()

scrapers <- c(
  "run_epl.R",
  "run_nfl.R",
  "run_nfl_standings.R",
  "run_nba.R",
  "run_nba_standings.R",
  "run_mlb.R",
  "run_f_data_sm.R",
  "run_goat_football.R",
  "run_goat_heights.R",
  "run_goat_nba.R"
)

log_step("PIPELINE", "start all scrapers")
for (i in seq_along(scrapers)) {
  script <- scrapers[[i]]
  log_progress(i, length(scrapers), script)
  log_step("SCRAPER", script)
  path <- normalizePath(file.path(root, "scripts", script), mustWork = TRUE)
  # system2 builds a shell command on Unix; quote paths that may contain spaces
  status <- system2("Rscript", shQuote(path))
  if (!identical(status, 0L)) {
    logger::log_error("{script} failed with status {status}")
    stop(script, " failed with status ", status, call. = FALSE)
  }
  logger::log_info("{script} finished OK")
}

log_step("PIPELINE", "quality checks")
quality_path <- normalizePath(
  file.path(root, "scripts", "check_quality.R"),
  mustWork = TRUE
)
status <- system2("Rscript", shQuote(quality_path))
if (!identical(status, 0L)) {
  logger::log_error("Quality checks failed")
  stop("Quality checks failed", call. = FALSE)
}
log_step("PIPELINE", "all scrapers + quality checks passed")
message("\nAll scrapers completed and quality checks passed.")
