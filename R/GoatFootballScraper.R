goat_football_sql <- function(competitions) {
  comps <- paste(sprintf("'%s'", competitions), collapse = ", ")
  sprintf("
    WITH app AS (
      SELECT
        a.player_id,
        a.player_name,
        a.player_club_id,
        a.game_id,
        a.goals,
        a.assists,
        a.minutes_played,
        g.season
      FROM appearances a
      JOIN games g USING (game_id)
      WHERE a.competition_id IN (%s)
        AND a.minutes_played > 0
        AND g.season IN (%s)
    )
    SELECT
      player_id,
      any_value(player_name) AS PlayerName,
      season AS Season,
      COUNT(*) AS Appearances,
      SUM(minutes_played) AS MinutesPlayed,
      SUM(goals) AS Goals,
      SUM(assists) AS Assists,
      SUM(CAST(cg.is_win AS INTEGER)) AS GamesWon,
      AVG(
        CASE
          WHEN cg.is_win THEN 3
          WHEN cg.own_goals = cg.opponent_goals THEN 1
          ELSE 0
        END
      ) AS PPG
    FROM app
    INNER JOIN club_games cg
      ON app.game_id = cg.game_id
     AND app.player_club_id = cg.club_id
    GROUP BY player_id, season
  ", comps, "%s")
}

#' Transfermarkt player-season builder for the GOAT lecture
#'
#' One row per player per `saison_id` (2012 = 2012/13) in the top five
#' leagues plus Champions League and Europa League. PPG is the mean of
#' 3/1/0 match points from `club_games`.
#'
#' @export
GoatFootballScraper <- R6::R6Class(
  "GoatFootballScraper",
  inherit = Scraper,
  public = list(
    #' @field cfg goat_football config
    cfg = NULL,
    #' @field db_path Duckdb path
    db_path = NULL,
    #' @field con Optional injected connection (tests)
    con = NULL,

    #' @description Create scraper
    #' @param store DatasetStore
    #' @param db_path Transfermarkt duckdb
    #' @param con Injected DBI connection
    initialize = function(store = NULL, db_path = NULL, con = NULL) {
      cfg <- tryCatch(load_app_config()$goat_football, error = function(e) list())
      schema <- if (!is.null(cfg$schema)) {
        unlist(cfg$schema, use.names = FALSE)
      } else {
        c(
          "player_id", "PlayerName", "Season", "Appearances", "MinutesPlayed",
          "Goals", "Assists", "GamesWon", "PPG"
        )
      }
      super$initialize(
        name = cfg$object_name %||% "tm_player_seasons",
        store = store,
        season_range = SeasonRange$new(
          start_month = 7L, end_month = 5L, label = "start_year"
        ),
        season_col = cfg$season_col %||% "Season",
        schema = schema,
        min_season = cfg$min_season %||% 2012L
      )
      self$cfg <- cfg
      self$db_path <- db_path
      self$con <- con
    },

    #' @description Typed empty player-season table
    empty_frame = function() {
      data.frame(
        player_id = integer(),
        PlayerName = character(),
        Season = integer(),
        Appearances = integer(),
        MinutesPlayed = numeric(),
        Goals = integer(),
        Assists = integer(),
        GamesWon = integer(),
        PPG = numeric(),
        stringsAsFactors = FALSE
      )
    },

    #' @description Aggregate appearances for Transfermarkt seasons
    #' @param seasons Start-year saison_id values
    fetch = function(seasons) {
      log_step("GoatFootballScraper$fetch", paste(seasons, collapse = ", "))
      seasons <- as.integer(seasons)
      comps <- self$cfg$competitions
      if (is.null(comps) || length(comps) == 0) {
        comps <- c("GB1", "ES1", "IT1", "FR1", "L1", "CL", "EL")
      }
      comps <- unlist(comps, use.names = FALSE)
      sql_tmpl <- goat_football_sql(comps)
      season_list <- paste(seasons, collapse = ", ")
      sql <- sprintf(sql_tmpl, season_list)

      out <- private$with_con(function(con) {
        DBI::dbGetQuery(con, sql)
      })
      if (nrow(out) == 0) {
        return(self$empty_frame())
      }
      out$player_id <- as.integer(out$player_id)
      out$Season <- as.integer(out$Season)
      out$Appearances <- as.integer(out$Appearances)
      out$MinutesPlayed <- as.numeric(out$MinutesPlayed)
      out$Goals <- as.integer(out$Goals)
      out$Assists <- as.integer(out$Assists)
      out$GamesWon <- as.integer(out$GamesWon)
      out$PPG <- as.numeric(out$PPG)
      logger::log_info("GoatFootballScraper$fetch complete: {nrow(out)} rows")
      out
    },

    #' @description Minutes and PPG bounds
    #' @param data New rows
    #' @param existing Existing rows
    validate_extra = function(data, existing) {
      if (any(data$Appearances < 1, na.rm = TRUE)) {
        stop("Appearances must be at least 1", call. = FALSE)
      }
      if (any(data$MinutesPlayed <= 0, na.rm = TRUE)) {
        stop("MinutesPlayed must be positive", call. = FALSE)
      }
      if (any(data$PPG < 0 | data$PPG > 3, na.rm = TRUE)) {
        stop("PPG must lie in [0, 3]", call. = FALSE)
      }
      invisible(TRUE)
    }
  ),
  private = list(
    with_con = function(fun) {
      if (!is.null(self$con)) {
        return(fun(self$con))
      }
      if (!requireNamespace("DBI", quietly = TRUE) ||
          !requireNamespace("duckdb", quietly = TRUE)) {
        stop("Packages 'DBI' and 'duckdb' are required", call. = FALSE)
      }
      path <- self$db_path %||% find_transfermarkt_duckdb()
      con <- DBI::dbConnect(duckdb::duckdb(), path, read_only = TRUE)
      on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
      fun(con)
    }
  )
)
