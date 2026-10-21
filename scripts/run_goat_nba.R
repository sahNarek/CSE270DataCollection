#!/usr/bin/env Rscript
source(file.path(
  tryCatch(rprojroot::find_root(rprojroot::is_r_package), error = function(e) getwd()),
  "scripts", "_runner.R"
))
runner_bootstrap()
log_step("RUN", "GOAT NBA player-seasons")
updated <- GoatNbaPlayerScraper$new()$run(prefer_local = TRUE)
runner_finish("nba_player_seasons", updated, "Year")
