#!/usr/bin/env Rscript
source(file.path(
  tryCatch(rprojroot::find_root(rprojroot::is_r_package), error = function(e) getwd()),
  "scripts", "_runner.R"
))
runner_bootstrap()
log_step("RUN", "NBA standings")
east <- NbaStandingsScraper$new("east")$run(prefer_local = TRUE)
runner_finish("NBA East standings", east, "Season")
west <- NbaStandingsScraper$new("west")$run(prefer_local = TRUE)
runner_finish("NBA West standings", west, "Season")
