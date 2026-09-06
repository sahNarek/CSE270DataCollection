#' Column-wise NA summary for a data frame
#'
#' @param df Data frame
#' @return Data frame with column, n_na, n, rate
#' @export
na_report <- function(df) {
  if (!is.data.frame(df)) {
    stop("df must be a data.frame", call. = FALSE)
  }
  n <- nrow(df)
  n_na <- vapply(df, function(col) sum(is.na(col)), integer(1))
  # Treat blank strings as NA for character/factor quality checks
  for (nm in names(df)) {
    if (is.character(df[[nm]]) || is.factor(df[[nm]])) {
      blanks <- sum(as.character(df[[nm]]) == "", na.rm = TRUE)
      n_na[[nm]] <- n_na[[nm]] + as.integer(blanks)
    }
  }
  data.frame(
    column = names(df),
    n_na = as.integer(n_na),
    n = as.integer(n),
    rate = if (n == 0) rep(NA_real_, length(n_na)) else as.numeric(n_na) / n,
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

#' Compare staged data NAs against a package baseline
#'
#' Splits staged data into:
#' - historical: seasons present in the baseline
#' - new: seasons only in staged data
#'
#' Reports NA counts in new rows (introduced) and whether historical
#' NA counts increased versus the baseline.
#'
#' @param staged Local/staged data frame
#' @param baseline Package baseline data frame
#' @param season_col Season column name
#' @param allowed_na_new Columns allowed to contain NAs in newly scraped seasons
#' @param max_na_rate_new Named numeric vector of max NA rates for new-season columns
#' @return List with reports and boolean `ok`
#' @export
assess_data_quality <- function(staged,
                                baseline,
                                season_col,
                                allowed_na_new = character(),
                                max_na_rate_new = NULL) {
  if (!season_col %in% names(staged)) {
    stop("season_col '", season_col, "' missing from staged data", call. = FALSE)
  }
  if (!season_col %in% names(baseline)) {
    stop("season_col '", season_col, "' missing from baseline data", call. = FALSE)
  }

  staged_seasons <- unique(as.numeric(staged[[season_col]]))
  base_seasons <- unique(as.numeric(baseline[[season_col]]))
  staged_seasons <- staged_seasons[!is.na(staged_seasons)]
  base_seasons <- base_seasons[!is.na(base_seasons)]

  new_seasons <- setdiff(staged_seasons, base_seasons)
  hist_seasons <- intersect(staged_seasons, base_seasons)

  staged_new <- staged[as.numeric(staged[[season_col]]) %in% new_seasons, , drop = FALSE]
  staged_hist <- staged[as.numeric(staged[[season_col]]) %in% hist_seasons, , drop = FALSE]
  base_hist <- baseline[as.numeric(baseline[[season_col]]) %in% hist_seasons, , drop = FALSE]

  overall <- na_report(staged)
  introduced <- if (nrow(staged_new) == 0) {
    overall[0, , drop = FALSE]
  } else {
    na_report(staged_new)
  }
  introduced <- introduced[introduced$n_na > 0, , drop = FALSE]

  # Historical NA inflation: more NAs in staged historical than baseline
  hist_inflation <- data.frame(
    column = character(),
    baseline_na = integer(),
    staged_na = integer(),
    delta = integer(),
    stringsAsFactors = FALSE
  )
  if (nrow(staged_hist) > 0 && nrow(base_hist) > 0) {
    common_cols <- intersect(names(staged_hist), names(base_hist))
    base_na <- colSums(is.na(base_hist[common_cols]))
    stg_na <- colSums(is.na(staged_hist[common_cols]))
    delta <- as.integer(stg_na - base_na)
    bad <- delta > 0
    if (any(bad)) {
      hist_inflation <- data.frame(
        column = common_cols[bad],
        baseline_na = as.integer(base_na[bad]),
        staged_na = as.integer(stg_na[bad]),
        delta = delta[bad],
        stringsAsFactors = FALSE,
        row.names = NULL
      )
    }
  }

  problems <- character()

  # Required: no NAs in new data except allowed columns
  if (nrow(staged_new) > 0) {
    req_cols <- setdiff(names(staged_new), allowed_na_new)
    for (col in req_cols) {
      n_na <- sum(is.na(staged_new[[col]]))
      if (is.character(staged_new[[col]]) || is.factor(staged_new[[col]])) {
        n_na <- n_na + sum(as.character(staged_new[[col]]) == "", na.rm = TRUE)
      }
      if (n_na > 0) {
        problems <- c(
          problems,
          sprintf(
            "new seasons introduced %d NA/blank values in required column '%s'",
            n_na, col
          )
        )
      }
    }

    if (!is.null(max_na_rate_new) && length(max_na_rate_new) > 0) {
      rates <- na_report(staged_new)
      for (col in names(max_na_rate_new)) {
        if (!col %in% rates$column) next
        rate <- rates$rate[rates$column == col]
        lim <- max_na_rate_new[[col]]
        if (!is.na(rate) && rate > lim) {
          problems <- c(
            problems,
            sprintf(
              "new-season NA rate for '%s' is %.1f%% (max allowed %.1f%%)",
              col, 100 * rate, 100 * lim
            )
          )
        }
      }
    }
  }

  if (nrow(hist_inflation) > 0) {
    problems <- c(
      problems,
      sprintf(
        "historical NA count increased for: %s",
        paste(sprintf("%s(+%d)", hist_inflation$column, hist_inflation$delta), collapse = ", ")
      )
    )
  }

  list(
    ok = length(problems) == 0,
    problems = problems,
    new_seasons = new_seasons,
    hist_seasons_checked = length(hist_seasons),
    n_new_rows = nrow(staged_new),
    overall = overall,
    introduced = introduced,
    hist_inflation = hist_inflation
  )
}

#' Run quality assessment for a named staged dataset
#'
#' @param name Dataset object name
#' @param store DatasetStore (optional)
#' @param allowed_na_new Columns allowed to have NAs in new seasons
#' @param max_na_rate_new Named max NA rates for new seasons
#' @return assess_data_quality() result
#' @export
check_dataset_quality <- function(name,
                                  store = NULL,
                                  allowed_na_new = NULL,
                                  max_na_rate_new = NULL) {
  store <- store %||% DatasetStore$new()
  cfg <- tryCatch(load_app_config(), error = function(e) list())
  ds_cfg <- cfg[[name]] %||% list()
  qcfg <- (cfg$quality %||% list())[[name]] %||% list()

  season_col <- qcfg$season_col %||% ds_cfg$season_col %||% "Season"
  allowed_na_new <- allowed_na_new %||% unlist(qcfg$allowed_na_new, use.names = FALSE) %||% character()
  if (is.null(max_na_rate_new) && !is.null(qcfg$max_na_rate_new)) {
    max_na_rate_new <- unlist(qcfg$max_na_rate_new)
  }

  logger::log_info(
    "check_dataset_quality('{name}'): season_col={season_col}, allowed_na_new=[{paste(allowed_na_new, collapse = ', ')}]"
  )
  staged <- store$load(name, prefer_local = TRUE)
  baseline <- store$load(name, prefer_local = FALSE)

  res <- assess_data_quality(
    staged = staged,
    baseline = baseline,
    season_col = season_col,
    allowed_na_new = allowed_na_new,
    max_na_rate_new = max_na_rate_new
  )
  logger::log_info(
    "check_dataset_quality('{name}'): ok={res$ok}, new_rows={res$n_new_rows}, introduced_na_cols={nrow(res$introduced)}"
  )
  res
}
