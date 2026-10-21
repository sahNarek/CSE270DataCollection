#' C5 share and Herfindahl-Hirschman index of a non-negative vector
#'
#' @param x Numeric vector
#' @return Named numeric `c5`, `hhi`
#' @export
concentration <- function(x) {
  x <- x[is.finite(x) & x > 0]
  if (length(x) < 5) {
    return(c(c5 = NA_real_, hhi = NA_real_))
  }
  s <- sum(x)
  top5 <- sum(sort(x, decreasing = TRUE)[1:5])
  w <- x / s
  c(c5 = 100 * top5 / s, hhi = sum(w^2))
}

#' Weighted z-score greatness column
#'
#' Weight for each column is `(C5 + 1/HHI) / 2`. The score is the mean of
#' `z * weight` across columns.
#'
#' @param df Data frame
#' @param cols Column names to include
#' @return `df` with `greatness_score` and attributes `greatness_weights`,
#'   `greatness_concentration`
#' @export
add_greatness <- function(df, cols) {
  conc <- lapply(cols, function(col) concentration(df[[col]]))
  names(conc) <- cols
  weights <- vapply(conc, function(z) (z[["c5"]] + 1 / z[["hhi"]]) / 2, numeric(1))
  zmat <- sapply(cols, function(col) {
    as.numeric(scale(df[[col]]))
  })
  df$greatness_score <- as.numeric(zmat %*% weights) / length(cols)
  attr(df, "greatness_weights") <- weights
  attr(df, "greatness_concentration") <- conc
  df
}

#' Collapse player-season Transfermarkt rows to careers
#'
#' PPG is the appearance-weighted mean of seasonal PPG (which itself is the
#' mean of 3/1/0 match points).
#'
#' @param seasons Player-season data frame from `GoatFootballScraper`
#' @return Career tibble/data.frame
#' @export
aggregate_goat_football_career <- function(seasons) {
  if (!is.data.frame(seasons) || nrow(seasons) == 0) {
    return(seasons)
  }
  split_id <- seasons$player_id
  pieces <- split(seasons, split_id)
  rows <- lapply(pieces, function(g) {
    apps <- sum(g$Appearances, na.rm = TRUE)
    minutes <- sum(g$MinutesPlayed, na.rm = TRUE)
    goals <- sum(g$Goals, na.rm = TRUE)
    assists <- sum(g$Assists, na.rm = TRUE)
    gc <- goals + assists
    data.frame(
      player_id = g$player_id[[1]],
      PlayerName = g$PlayerName[[1]],
      Appearances = apps,
      MinutesPlayed = minutes,
      Goals = goals,
      Assists = assists,
      GamesWon = sum(g$GamesWon, na.rm = TRUE),
      PPG = if (apps > 0) sum(g$PPG * g$Appearances, na.rm = TRUE) / apps else NA_real_,
      GoalContributions = gc,
      GCPer90 = if (minutes > 0) gc / (minutes / 90) else NA_real_,
      MinutesPerGc = if (gc > 0) minutes / gc else NA_real_,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Add missed-shot and EFF columns used by the GOAT lecture
#'
#' @param df Player-season box scores with PTS, AST, STL, BLK, FGA, FG, FTA, FT, TOV
#' @return `df` with MFG, MFT, EFF
#' @export
add_nba_efficiency <- function(df) {
  df$Player <- gsub("\\*$", "", df$Player)
  df$MFG <- df$FGA - df$FG
  df$MFT <- df$FTA - df$FT
  df$EFF <- df$PTS + df$AST + df$STL + df$BLK - df$MFG - df$MFT - df$TOV
  df
}

#' DatasetStore rooted at the Cse270DataCollection working copy
#' @keywords internal
goat_dataset_store <- function(store = NULL) {
  if (!is.null(store)) {
    return(store)
  }
  DatasetStore$new()
}

#' Load GOAT football careers (staged seasons, else scrape from duckdb)
#'
#' @param store DatasetStore
#' @param scrape_if_missing Run `GoatFootballScraper` when no staged file
#' @return Career data frame
#' @export
load_goat_football_career <- function(store = NULL, scrape_if_missing = TRUE) {
  store <- goat_dataset_store(store)
  seasons <- tryCatch(
    store$load("tm_player_seasons", prefer_local = TRUE),
    error = function(e) NULL
  )
  if (is.null(seasons) || nrow(seasons) == 0) {
    if (!isTRUE(scrape_if_missing)) {
      stop("tm_player_seasons is not staged", call. = FALSE)
    }
    logger::log_info("tm_player_seasons missing; running GoatFootballScraper")
    seasons <- GoatFootballScraper$new(store = store)$run(save = TRUE)
  }
  aggregate_goat_football_career(seasons)
}

#' Load Transfermarkt player heights (staged, else scrape)
#'
#' @param store DatasetStore
#' @param scrape_if_missing Run heights scraper when missing
#' @return Data frame with `player`, `height`
#' @export
load_goat_football_heights <- function(store = NULL, scrape_if_missing = TRUE) {
  store <- goat_dataset_store(store)
  heights <- tryCatch(
    store$load("tm_player_heights", prefer_local = TRUE),
    error = function(e) NULL
  )
  if (is.null(heights) || nrow(heights) == 0) {
    if (!isTRUE(scrape_if_missing)) {
      stop("tm_player_heights is not staged", call. = FALSE)
    }
    heights <- GoatHeightsScraper$new(store = store)$run(save = TRUE)
  }
  heights
}

#' Load NBA player-seasons for GOAT (staged, else scrape)
#'
#' @param min_year Inclusive lower bound on `Year`
#' @param store DatasetStore
#' @param scrape_if_missing Run NBA GOAT scraper when missing
#' @return Player-season data with EFF
#' @export
load_goat_nba_players <- function(min_year = 1991,
                                  store = NULL,
                                  scrape_if_missing = TRUE) {
  store <- goat_dataset_store(store)
  nba <- tryCatch(
    store$load("nba_player_seasons", prefer_local = TRUE),
    error = function(e) NULL
  )
  if (is.null(nba) || nrow(nba) == 0) {
    if (!isTRUE(scrape_if_missing)) {
      stop("nba_player_seasons is not staged", call. = FALSE)
    }
    nba <- GoatNbaPlayerScraper$new(store = store)$run(save = TRUE)
  }
  nba <- nba[as.numeric(nba$Year) >= min_year, , drop = FALSE]
  rownames(nba) <- NULL
  nba
}
