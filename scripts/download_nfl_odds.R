#!/usr/bin/env Rscript
# Download / refresh AusSportsBetting NFL odds workbook

source(file.path(
  tryCatch(rprojroot::find_root(rprojroot::is_r_package), error = function(e) getwd()),
  "scripts", "_runner.R"
))
runner_bootstrap()
log_step("RUN", "download_nfl_odds_xlsx")
path <- download_nfl_odds_xlsx(force = TRUE)
if (is.null(path)) {
  logger::log_error("NFL odds workbook download failed")
  quit(status = 1)
}
logger::log_info("NFL odds workbook ready at {path}")
message("NFL odds workbook ready: ", path)
