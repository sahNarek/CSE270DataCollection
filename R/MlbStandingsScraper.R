#' MLB standings scraper (`mlb_standings` dataset)
#'
#' Uses the Lahman Teams table (includes finished seasons through the
#' previous MLB campaign).
#'
#' @export
MlbStandingsScraper <- R6::R6Class(
  "MlbStandingsScraper",
  inherit = Scraper,
  public = list(
    #' @description Create MLB standings scraper
    #' @param store DatasetStore
    initialize = function(store = NULL) {
      cfg <- tryCatch(load_app_config()$mlb_standings, error = function(e) NULL)
      schema <- if (!is.null(cfg$schema)) unlist(cfg$schema, use.names = FALSE) else NULL
      super$initialize(
        name = cfg$object_name %||% "mlb_standings",
        store = store,
        season_range = SeasonRange$new(
          start_month = 3L, end_month = 10L, label = "calendar"
        ),
        season_col = cfg$season_col %||% "Season",
        schema = schema
      )
    },

    #' @description Fetch MLB standings for seasons
    #' @param seasons Calendar years
    fetch = function(seasons) {
      log_step("MlbStandingsScraper$fetch", paste(seasons, collapse = ", "))
      if (!requireNamespace("Lahman", quietly = TRUE)) {
        stop("Package 'Lahman' is required for MlbStandingsScraper", call. = FALSE)
      }
      teams <- Lahman::Teams
      seasons <- as.integer(seasons)
      parts <- vector("list", length(seasons))
      for (i in seq_along(seasons)) {
        season <- seasons[[i]]
        log_progress(i, length(seasons), paste("MLB season", season))
        logger::log_info("Extracting MLB standings for {season} from Lahman::Teams")
        rows <- teams[teams$yearID == season, , drop = FALSE]
        if (nrow(rows) == 0) {
          stop("Lahman::Teams has no rows for season ", season, call. = FALSE)
        }
        parts[[i]] <- data.frame(
          Season = as.integer(rows$yearID),
          Lig = as.character(rows$lgID),
          Div = as.character(rows$divID),
          Team = as.character(rows$name),
          W = as.integer(rows$W),
          L = as.integer(rows$L),
          G = as.integer(rows$G),
          R = as.integer(rows$R),
          RA = as.integer(rows$RA),
          Rank = as.integer(rows$Rank),
          stringsAsFactors = FALSE
        )
        logger::log_info("Season {season}: {nrow(parts[[i]])} teams")
      }
      out <- do.call(rbind, parts)
      rownames(out) <- NULL
      logger::log_info("MlbStandingsScraper$fetch complete: {nrow(out)} rows")
      out
    },

    #' @description Expect 30 MLB teams per finished season
    #' @param data New data
    #' @param existing Existing data
    validate_extra = function(data, existing) {
      for (season in unique(data$Season)) {
        n <- sum(data$Season == season)
        if (n != 30) {
          stop("Season ", season, " has ", n, " teams (expected 30)", call. = FALSE)
        }
      }
      invisible(TRUE)
    }
  )
)
