#' Configure logging once for the package
#'
#' Writes colored console logs and appends to a debug log file.
#'
#' @param level Log level string (e.g. "INFO", "DEBUG")
#' @param log_file Path to log file (created if missing)
#' @export
setup_logging <- function(level = NULL, log_file = NULL) {
  cfg <- tryCatch(load_app_config(), error = function(e) NULL)
  level <- level %||% (cfg$log_level %||% "INFO")
  log_file <- log_file %||% (cfg$log_file %||% "logs/debug.log")

  if (!grepl("^(/|[A-Za-z]:)", log_file)) {
    log_file <- file.path(project_root(), log_file)
  }
  dir.create(dirname(log_file), recursive = TRUE, showWarnings = FALSE)

  logger::log_threshold(toupper(level))
  logger::log_layout(logger::layout_glue_colors)
  logger::log_appender(
    logger::appender_tee(log_file, append = TRUE),
    index = 1
  )
  logger::log_info("Logging initialized (level={level}, file={log_file})")
  invisible(log_file)
}

#' Log a clearly delimited pipeline step
#'
#' @param step Step title
#' @param detail Optional detail string
#' @export
log_step <- function(step, detail = NULL) {
  if (is.null(detail) || !nzchar(detail)) {
    logger::log_info("-------- {step} --------")
  } else {
    logger::log_info("-------- {step}: {detail} --------")
  }
  invisible(NULL)
}

#' Log progress within a loop (1-based index)
#'
#' @param i Current index
#' @param n Total count
#' @param label Item label
#' @param every Log every N items (always logs first/last)
#' @export
log_progress <- function(i, n, label = "", every = 1L) {
  every <- as.integer(every)
  if (every < 1L) every <- 1L
  if (i == 1L || i == n || (i %% every == 0L)) {
    logger::log_info("Progress [{i}/{n}] {label}")
  }
  invisible(NULL)
}
