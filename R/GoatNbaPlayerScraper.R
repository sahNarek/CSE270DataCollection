#' Column order for `nba_player_seasons`
#' @keywords internal
goat_nba_schema <- function() {
  c(
    "Player", "Year", "Tm", "G", "MP", "PTS", "AST", "STL", "BLK",
    "FGA", "FG", "FTA", "FT", "TOV", "MFG", "MFT", "EFF"
  )
}

#' NBA player-season box scores for the GOAT lecture
#'
#' Prefers `SportsAnalytics270::nba_players`. Missing finished seasons
#' (after the package window) are filled from hoopR when installed.
#'
#' @export
GoatNbaPlayerScraper <- R6::R6Class(
  "GoatNbaPlayerScraper",
  inherit = Scraper,
  public = list(
    #' @field cfg Config section
    cfg = NULL,

    #' @description Create scraper
    #' @param store DatasetStore
    initialize = function(store = NULL) {
      cfg <- tryCatch(load_app_config()$nba_player_seasons, error = function(e) list())
      schema <- if (!is.null(cfg$schema)) {
        unlist(cfg$schema, use.names = FALSE)
      } else {
        goat_nba_schema()
      }
      super$initialize(
        name = cfg$object_name %||% "nba_player_seasons",
        store = store,
        season_range = SeasonRange$new(
          start_month = 10L, end_month = 6L, label = "end_year"
        ),
        season_col = cfg$season_col %||% "Year",
        schema = schema,
        na_ok_cols = c("STL", "BLK", "TOV", "MP"),
        min_season = cfg$min_season %||% 1991L
      )
      self$cfg <- cfg
    },

    #' @description Typed empty NBA player-season table
    empty_frame = function() {
      data.frame(
        Player = character(),
        Year = integer(),
        Tm = character(),
        G = integer(),
        MP = numeric(),
        PTS = numeric(),
        AST = numeric(),
        STL = numeric(),
        BLK = numeric(),
        FGA = numeric(),
        FG = numeric(),
        FTA = numeric(),
        FT = numeric(),
        TOV = numeric(),
        MFG = numeric(),
        MFT = numeric(),
        EFF = numeric(),
        stringsAsFactors = FALSE
      )
    },

    #' @description Player-seasons for ending-year labels
    #' @param seasons e.g. 2025 = 2024-25
    fetch = function(seasons) {
      log_step("GoatNbaPlayerScraper$fetch", paste(seasons, collapse = ", "))
      seasons <- as.integer(seasons)
      pkg <- private$from_package(seasons)
      have <- unique(as.integer(pkg$Year))
      missing <- setdiff(seasons, have)
      extra <- self$empty_frame()
      if (length(missing) > 0) {
        logger::log_info(
          "nba_players missing seasons [{paste(missing, collapse = ', ')}]; trying hoopR"
        )
        extra <- private$from_hoopr(missing)
      }
      out <- rbind(pkg, extra)
      req <- setdiff(self$schema, self$na_ok_cols)
      req <- intersect(req, names(out))
      keep <- stats::complete.cases(out[, req, drop = FALSE])
      dropped <- sum(!keep)
      if (dropped > 0) {
        logger::log_warn("Dropping {dropped} NBA player-seasons with NA in required box columns")
      }
      out <- out[keep, , drop = FALSE]
      rownames(out) <- NULL
      logger::log_info("GoatNbaPlayerScraper$fetch complete: {nrow(out)} rows")
      out
    },

    #' @description Require games and a year
    #' @param data New rows
    #' @param existing Existing rows
    validate_extra = function(data, existing) {
      if (nrow(data) == 0) {
        return(invisible(TRUE))
      }
      if (any(is.na(data$Year))) {
        stop("Year contains NA", call. = FALSE)
      }
      if (any(data$G < 1, na.rm = TRUE)) {
        stop("G must be at least 1", call. = FALSE)
      }
      invisible(TRUE)
    }
  ),
  private = list(
    from_package = function(seasons) {
      if (!requireNamespace("SportsAnalytics270", quietly = TRUE)) {
        logger::log_warn("SportsAnalytics270 not installed; skipping package nba_players")
        return(self$empty_frame())
      }
      env <- new.env(parent = emptyenv())
      utils::data("nba_players", package = "SportsAnalytics270", envir = env)
      raw <- env$nba_players
      raw <- raw[as.integer(raw$Year) %in% seasons, , drop = FALSE]
      if (nrow(raw) == 0) {
        return(self$empty_frame())
      }
      keep <- intersect(c(
        "Player", "Year", "Tm", "G", "MP", "PTS", "AST", "STL", "BLK",
        "FGA", "FG", "FTA", "FT", "TOV"
      ), names(raw))
      out <- raw[, keep, drop = FALSE]
      out$Year <- as.integer(out$Year)
      add_nba_efficiency(out)
    },

    from_hoopr = function(seasons) {
      if (!requireNamespace("hoopR", quietly = TRUE)) {
        logger::log_warn("hoopR not installed; cannot fill NBA seasons {paste(seasons, collapse = ', ')}")
        return(self$empty_frame())
      }
      parts <- lapply(seasons, function(season) {
        logger::log_info("hoopR load_nba_player_box season={season}")
        tb <- tryCatch(
          as.data.frame(hoopR::load_nba_player_box(season = season)),
          error = function(e) {
            logger::log_warn("hoopR failed for {season}: {conditionMessage(e)}")
            NULL
          }
        )
        if (is.null(tb) || nrow(tb) == 0) {
          return(NULL)
        }
        private$aggregate_player_box(tb, season)
      })
      parts <- Filter(Negate(is.null), parts)
      if (length(parts) == 0) {
        return(self$empty_frame())
      }
      out <- do.call(rbind, parts)
      rownames(out) <- NULL
      out
    },

    aggregate_player_box = function(tb, season) {
      tb$player <- gsub("\\*$", "", as.character(tb$athlete_display_name))
      tb$tm <- as.character(tb$team_abbreviation)
      split_id <- paste(tb$player, tb$tm, sep = "\t")
      pieces <- split(tb, split_id)
      rows <- lapply(pieces, function(g) {
        fga <- sum(as.numeric(g$field_goals_attempted), na.rm = TRUE)
        fg <- sum(as.numeric(g$field_goals_made), na.rm = TRUE)
        fta <- sum(as.numeric(g$free_throws_attempted), na.rm = TRUE)
        ft <- sum(as.numeric(g$free_throws_made), na.rm = TRUE)
        data.frame(
          Player = g$player[[1]],
          Year = as.integer(season),
          Tm = g$tm[[1]],
          G = nrow(g),
          MP = sum(as.numeric(g$minutes), na.rm = TRUE),
          PTS = sum(as.numeric(g$points), na.rm = TRUE),
          AST = sum(as.numeric(g$assists), na.rm = TRUE),
          STL = sum(as.numeric(g$steals), na.rm = TRUE),
          BLK = sum(as.numeric(g$blocks), na.rm = TRUE),
          FGA = fga,
          FG = fg,
          FTA = fta,
          FT = ft,
          TOV = sum(as.numeric(g$turnovers), na.rm = TRUE),
          stringsAsFactors = FALSE
        )
      })
      out <- do.call(rbind, rows)
      rownames(out) <- NULL
      add_nba_efficiency(out)
    }
  )
)
