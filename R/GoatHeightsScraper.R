#' Snapshot of Transfermarkt player heights
#'
#' Not seasonal: each `run()` replaces `tm_player_heights`.
#'
#' @export
GoatHeightsScraper <- R6::R6Class(
  "GoatHeightsScraper",
  public = list(
    #' @field name Dataset name
    name = "tm_player_heights",
    #' @field store DatasetStore
    store = NULL,
    #' @field db_path Duckdb path
    db_path = NULL,
    #' @field con Injected connection
    con = NULL,
    #' @field schema Required columns
    schema = c("player", "height"),

    #' @description Create scraper
    #' @param store DatasetStore
    #' @param db_path Transfermarkt duckdb
    #' @param con Injected DBI connection
    initialize = function(store = NULL, db_path = NULL, con = NULL) {
      cfg <- tryCatch(load_app_config()$goat_heights, error = function(e) list())
      self$name <- cfg$object_name %||% "tm_player_heights"
      self$store <- store %||% DatasetStore$new()
      self$db_path <- db_path
      self$con <- con
      if (!is.null(cfg$schema)) {
        self$schema <- unlist(cfg$schema, use.names = FALSE)
      }
    },

    #' @description Query `players.height_in_cm`
    fetch = function() {
      log_step("GoatHeightsScraper$fetch", "players")
      sql <- "SELECT name AS player, height_in_cm AS height
              FROM players
              WHERE height_in_cm IS NOT NULL AND height_in_cm > 0"
      out <- private$with_con(function(con) DBI::dbGetQuery(con, sql))
      out$player <- as.character(out$player)
      out$height <- as.numeric(out$height)
      logger::log_info("GoatHeightsScraper$fetch complete: {nrow(out)} rows")
      out
    },

    #' @description Fetch, validate, optionally save
    #' @param save Write staged .rda
    run = function(save = TRUE) {
      log_step("GoatHeightsScraper$run", "start")
      data <- self$fetch()
      self$store$validate(
        data,
        schema = self$schema,
        season_col = "player",
        na_ok_cols = character()
      )
      if (isTRUE(save)) {
        self$store$save(self$name, data)
      }
      log_step("GoatHeightsScraper$run", "done")
      invisible(data)
    }
  ),
  private = list(
    with_con = function(fun) {
      if (!is.null(self$con)) {
        return(fun(self$con))
      }
      path <- self$db_path %||% find_transfermarkt_duckdb()
      con <- DBI::dbConnect(duckdb::duckdb(), path, read_only = TRUE)
      on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
      fun(con)
    }
  )
)
