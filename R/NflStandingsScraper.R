#' NFL standings scraper (`nfl_st` dataset)
#'
#' Built from nflreadr schedules. Advanced ratings (SoS, SRS, OSRS, DSRS)
#' are computed with a PFR-style Simple Rating System (no external scrape).
#'
#' @export
NflStandingsScraper <- R6::R6Class(
  "NflStandingsScraper",
  inherit = Scraper,
  public = list(
    #' @description Create NFL standings scraper
    #' @param store DatasetStore
    initialize = function(store = NULL) {
      cfg <- tryCatch(load_app_config()$nfl_st, error = function(e) NULL)
      schema <- if (!is.null(cfg$schema)) unlist(cfg$schema, use.names = FALSE) else NULL
      super$initialize(
        name = cfg$object_name %||% "nfl_st",
        store = store,
        season_range = SeasonRange$new(start_month = 9L, label = "start_year"),
        season_col = cfg$season_col %||% "Season",
        schema = schema,
        na_ok_cols = character()
      )
    },

    #' @description Fetch standings for seasons
    #' @param seasons Season start years
    fetch = function(seasons) {
      log_step("NflStandingsScraper$fetch", paste(seasons, collapse = ", "))
      if (!requireNamespace("nflreadr", quietly = TRUE)) {
        stop("Package 'nflreadr' is required for NflStandingsScraper", call. = FALSE)
      }
      logger::log_info("Loading nflreadr team dictionary")
      teams <- nflreadr::load_teams()
      seasons <- as.integer(seasons)
      parts <- vector("list", length(seasons))
      for (i in seq_along(seasons)) {
        log_progress(i, length(seasons), paste("NFL standings", seasons[[i]]))
        parts[[i]] <- private$fetch_season(seasons[[i]], teams)
        logger::log_info("Season {seasons[[i]]}: {nrow(parts[[i]])} team rows")
      }
      out <- do.call(rbind, parts)
      rownames(out) <- NULL
      logger::log_info("NflStandingsScraper$fetch complete: {nrow(out)} rows")
      out
    }
  ),
  private = list(
    fetch_season = function(season, teams) {
      logger::log_info("Computing NFL standings + SRS for season {season}")
      sched <- as.data.frame(nflreadr::load_schedules(season))
      reg <- sched[sched$game_type == "REG" &
                     !is.na(sched$home_score) &
                     !is.na(sched$away_score), , drop = FALSE]
      if (nrow(reg) == 0) {
        stop("No regular-season NFL games for ", season, call. = FALSE)
      }

      abbr_to_name <- stats::setNames(teams$team_name, teams$team_abbr)
      abbr_to_conf <- stats::setNames(teams$team_conf, teams$team_abbr)
      abbr_to_div <- stats::setNames(
        sub("^(AFC|NFC) ", "", teams$team_division),
        teams$team_abbr
      )

      ratings <- compute_nfl_srs(reg)

      rows <- lapply(ratings$abbr, function(abbr) {
        home <- reg[reg$home_team == abbr, , drop = FALSE]
        away <- reg[reg$away_team == abbr, , drop = FALSE]
        wins <- sum(home$home_score > home$away_score) +
          sum(away$away_score > away$home_score)
        losses <- sum(home$home_score < home$away_score) +
          sum(away$away_score < away$home_score)
        ties <- sum(home$home_score == home$away_score) +
          sum(away$away_score == away$home_score)
        pf <- sum(home$home_score) + sum(away$away_score)
        pa <- sum(home$away_score) + sum(away$home_score)
        g <- wins + losses + ties
        pd <- pf - pa
        r <- ratings[ratings$abbr == abbr, , drop = FALSE]
        data.frame(
          Tm = unname(abbr_to_name[[abbr]]),
          W = as.numeric(wins),
          L = as.numeric(losses),
          T = as.numeric(ties),
          Wpct = as.numeric(if (g == 0) NA_real_ else (wins + 0.5 * ties) / g),
          PF = as.numeric(pf),
          PA = as.numeric(pa),
          PD = as.numeric(pd),
          MoV = as.numeric(r$MoV),
          SoS = as.numeric(r$SoS),
          SRS = as.numeric(r$SRS),
          OSRS = as.numeric(r$OSRS),
          DSRS = as.numeric(r$DSRS),
          Season = as.numeric(season),
          Conf = unname(abbr_to_conf[[abbr]]),
          Div = unname(abbr_to_div[[abbr]]),
          stringsAsFactors = FALSE
        )
      })
      out <- do.call(rbind, rows)
      map <- c(
        "Washington Football Team" = "Washington Commanders",
        "Washington Redskins" = "Washington Commanders",
        "Oakland Raiders" = "Las Vegas Raiders"
      )
      out$Tm <- ifelse(out$Tm %in% names(map), unname(map[out$Tm]), out$Tm)
      out
    }
  )
)
