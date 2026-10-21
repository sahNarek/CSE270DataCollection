#!/usr/bin/env Rscript
source(file.path(
  tryCatch(rprojroot::find_root(rprojroot::is_r_package), error = function(e) getwd()),
  "scripts", "_runner.R"
))
runner_bootstrap()
log_step("RUN", "GOAT Transfermarkt heights")
updated <- GoatHeightsScraper$new()$run(save = TRUE)
logger::log_info("tm_player_heights complete: rows={nrow(updated)}")
message(sprintf("tm_player_heights ready: %d rows", nrow(updated)))
