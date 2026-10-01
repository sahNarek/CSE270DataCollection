#!/usr/bin/env Rscript
# Post-scrape data quality gate for the e2e pipeline

source(file.path(
  tryCatch(rprojroot::find_root(rprojroot::is_r_package), error = function(e) getwd()),
  "scripts", "_runner.R"
))
runner_bootstrap()
log_step("QUALITY", "start")

datasets <- c(
  "epl", "nfl", "nfl_st", "nba_games", "nba_east", "nba_west",
  "mlb_standings", "f_data_sm"
)
store <- DatasetStore$new()
failed <- FALSE

for (i in seq_along(datasets)) {
  nm <- datasets[[i]]
  log_progress(i, length(datasets), nm)
  path <- store$path_for(nm)
  if (!file.exists(path)) {
    logger::log_warn("{nm}: staged file missing ({path}) — skip")
    next
  }

  log_step("QUALITY check", nm)
  res <- check_dataset_quality(nm, store = store)
  logger::log_info(
    "{nm}: new seasons=[{paste(res$new_seasons, collapse = ', ')}] new_rows={res$n_new_rows}"
  )

  if (nrow(res$introduced) > 0) {
    detail <- paste(
      sprintf("%s=%d (%.1f%%)", res$introduced$column, res$introduced$n_na, 100 * res$introduced$rate),
      collapse = "; "
    )
    logger::log_info("{nm}: NAs introduced in new seasons: {detail}")
  } else if (res$n_new_rows > 0) {
    logger::log_info("{nm}: no NAs introduced in new seasons")
  }

  na_overall <- res$overall[res$overall$n_na > 0, , drop = FALSE]
  if (nrow(na_overall) > 0) {
    detail <- paste(
      sprintf("%s=%d", na_overall$column, na_overall$n_na),
      collapse = "; "
    )
    logger::log_info("{nm}: overall NA columns: {detail}")
  } else {
    logger::log_info("{nm}: no NA columns in staged file")
  }

  if (!isTRUE(res$ok)) {
    failed <- TRUE
    for (p in res$problems) {
      logger::log_error("{nm}: {p}")
    }
  } else {
    logger::log_info("{nm}: quality OK")
  }
}

if (isTRUE(failed)) {
  log_step("QUALITY", "FAILED")
  quit(status = 1)
}
log_step("QUALITY", "all datasets passed")
message("All staged datasets passed quality checks.")
