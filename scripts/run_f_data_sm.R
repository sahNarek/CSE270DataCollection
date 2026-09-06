#!/usr/bin/env Rscript
source(file.path(
  tryCatch(rprojroot::find_root(rprojroot::is_r_package), error = function(e) getwd()),
  "scripts", "_runner.R"
))
runner_bootstrap()
log_step("RUN", "f_data_sm")
updated <- FDataSmScraper$new()$run(prefer_local = TRUE)
runner_finish("f_data_sm", updated, "SEASON")
