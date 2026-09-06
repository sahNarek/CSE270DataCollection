#' NBA games scraper (`nba_games` dataset)
#'
#' Uses hoopR team box scores. Season labels match SportsAnalytics270
#' (`SEASON_ID` = ending calendar year of the campaign).
#'
#' @export
NbaGamesScraper <- R6::R6Class(
  "NbaGamesScraper",
  inherit = Scraper,
  public = list(
    #' @description Create NBA games scraper
    #' @param store DatasetStore
    initialize = function(store = NULL) {
      cfg <- tryCatch(load_app_config()$nba_games, error = function(e) NULL)
      schema <- if (!is.null(cfg$schema)) unlist(cfg$schema, use.names = FALSE) else NULL
      super$initialize(
        name = cfg$object_name %||% "nba_games",
        store = store,
        season_range = SeasonRange$new(
          start_month = 10L, end_month = 6L, label = "end_year"
        ),
        season_col = cfg$season_col %||% "SEASON_ID",
        schema = schema
      )
    },

    #' @description Fetch NBA games for finished seasons
    #' @param seasons Ending-year season labels (e.g. 2026 = 2025-26)
    fetch = function(seasons) {
      log_step("NbaGamesScraper$fetch", paste(seasons, collapse = ", "))
      if (!requireNamespace("hoopR", quietly = TRUE)) {
        stop("Package 'hoopR' is required for NbaGamesScraper", call. = FALSE)
      }
      seasons <- as.integer(seasons)
      parts <- vector("list", length(seasons))
      for (i in seq_along(seasons)) {
        log_progress(i, length(seasons), paste("NBA season", seasons[[i]]))
        parts[[i]] <- private$fetch_season(seasons[[i]])
        logger::log_info("Season {seasons[[i]]}: {nrow(parts[[i]])} games")
      }
      out <- do.call(rbind, parts)
      rownames(out) <- NULL
      logger::log_info("NbaGamesScraper$fetch complete: {nrow(out)} rows")
      out
    },

    #' @description Require a full finished season (~1230 games including playoffs)
    #' @param data New data
    #' @param existing Existing data
    validate_extra = function(data, existing) {
      for (season in unique(as.character(data$SEASON_ID))) {
        n <- sum(as.character(data$SEASON_ID) == season)
        # Regular season ~1230 team-pair games; allow playoff variance
        if (n < 1200) {
          stop(
            "Season ", season, " looks incomplete (", n,
            " games); refusing partial NBA data",
            call. = FALSE
          )
        }
      }
      invisible(TRUE)
    }
  ),
  private = list(
    fetch_season = function(season) {
      # hoopR season argument uses the ending year (same as SEASON_ID)
      logger::log_info("Fetching NBA team box scores for season {season} via hoopR")
      tb <- as.data.frame(hoopR::load_nba_team_box(season = season))
      if (nrow(tb) == 0) {
        stop("No NBA team box data for season ", season, call. = FALSE)
      }

      home <- tb[tb$team_home_away == "home", , drop = FALSE]
      away <- tb[tb$team_home_away == "away", , drop = FALSE]
      merged <- merge(
        home,
        away,
        by = "game_id",
        suffixes = c("_home", "_away")
      )
      if (nrow(merged) == 0) {
        stop("Failed to pair home/away NBA rows for season ", season, call. = FALSE)
      }

      data.frame(
        SEASON_ID = as.character(season),
        GAME_DATE = as.Date(merged$game_date_home),
        home.TEAM_ABBREVIATION = as.character(merged$team_abbreviation_home),
        home.TEAM_NAME = as.character(merged$team_display_name_home),
        home.PTS = as.numeric(merged$team_score_home),
        away.TEAM_ABBREVIATION = as.character(merged$team_abbreviation_away),
        away.TEAM_NAME = as.character(merged$team_display_name_away),
        away.PTS = as.numeric(merged$team_score_away),
        home.WL = ifelse(merged$team_winner_home, "W", "L"),
        stringsAsFactors = FALSE
      )
    }
  )
)
