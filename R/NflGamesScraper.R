#' NFL games scraper (`nfl` dataset)
#'
#' Uses nflreadr schedules. Odds are filled from:
#' 1. Auto-downloaded AusSportsBetting workbook (live, then Wayback)
#' 2. nflreadr moneylines converted to decimal for **close** odds only
#'
#' Source workbook URL:
#' https://www.aussportsbetting.com/historical_data/nfl.xlsx
#'
#' @export
NflGamesScraper <- R6::R6Class(
  "NflGamesScraper",
  inherit = Scraper,
  public = list(
    #' @field cfg NFL config section
    cfg = NULL,

    #' @description Create NFL games scraper
    #' @param store DatasetStore
    initialize = function(store = NULL) {
      cfg <- tryCatch(load_app_config()$nfl, error = function(e) NULL)
      schema <- if (!is.null(cfg$schema)) unlist(cfg$schema, use.names = FALSE) else NULL
      super$initialize(
        name = cfg$object_name %||% "nfl",
        store = store,
        season_range = SeasonRange$new(start_month = 9L, label = "start_year"),
        season_col = cfg$season_col %||% "schedule_season",
        schema = schema,
        na_ok_cols = c(
          "home_odds_open", "away_odds_open",
          "home_odds_close", "away_odds_close",
          "stadium", "stadium_type", "stadium_location"
        )
      )
      self$cfg <- cfg
    },

    #' @description Fetch NFL games for finished seasons
    #' @param seasons Season start years
    fetch = function(seasons) {
      log_step("NflGamesScraper$fetch", paste("seasons", paste(seasons, collapse = ", ")))
      if (!requireNamespace("nflreadr", quietly = TRUE)) {
        stop("Package 'nflreadr' is required for NflGamesScraper", call. = FALSE)
      }
      logger::log_info("Loading baseline NFL dataset for stadium metadata")
      existing <- self$store$load(self$name, prefer_local = TRUE)
      logger::log_info("Loading nflreadr team dictionary")
      teams <- nflreadr::load_teams()
      abbr_to_name <- stats::setNames(teams$team_name, teams$team_abbr)
      logger::log_info("Team abbreviations mapped: {length(abbr_to_name)}")

      refresh <- isTRUE(self$cfg$auto_download_odds %||% TRUE)
      if (refresh) {
        log_step("Download AusSportsBetting odds workbook")
        download_nfl_odds_xlsx(
          dest = self$cfg$odds_xlsx,
          force = isTRUE(self$cfg$force_odds_download %||% FALSE)
        )
      }

      odds_book <- private$load_aussports_odds()
      seasons <- as.integer(seasons)
      parts <- vector("list", length(seasons))
      for (i in seq_along(seasons)) {
        log_progress(i, length(seasons), paste("NFL season", seasons[[i]]))
        parts[[i]] <- private$fetch_season(seasons[[i]], existing, abbr_to_name, odds_book)
      }
      out <- do.call(rbind, parts)
      rownames(out) <- NULL
      logger::log_info(
        "NflGamesScraper$fetch complete: {nrow(out)} rows across {length(seasons)} season(s)"
      )
      out
    }
  ),
  private = list(
    load_aussports_odds = function() {
      path <- self$cfg$odds_xlsx %||% file.path(project_root(), "datasets", "nfl", "nfl.xlsx")
      if (!grepl("^(/|[A-Za-z]:)", path)) {
        path <- file.path(project_root(), path)
      }
      if (!file.exists(path)) {
        logger::log_warn("AusSportsBetting xlsx not found at {path}; using nflreadr close odds only")
        return(NULL)
      }
      if (!requireNamespace("readxl", quietly = TRUE)) {
        logger::log_warn("Package 'readxl' missing; cannot read {path}")
        return(NULL)
      }
      logger::log_info("Loading NFL odds workbook {path}")
      d <- as.data.frame(readxl::read_excel(path, sheet = "Data"))
      logger::log_info("Odds workbook rows={nrow(d)}; columns={ncol(d)}")
      need <- c(
        "Date", "Home Team", "Away Team",
        "Home Odds Open", "Away Odds Open",
        "Home Odds Close", "Away Odds Close"
      )
      missing <- setdiff(need, names(d))
      if (length(missing) > 0) {
        logger::log_warn("Odds workbook missing columns: {paste(missing, collapse = ', ')}")
        return(NULL)
      }
      out <- data.frame(
        schedule_date = as.Date(d[["Date"]]),
        team_home = as.character(d[["Home Team"]]),
        team_away = as.character(d[["Away Team"]]),
        home_odds_open = format_decimal_odds(d[["Home Odds Open"]]),
        away_odds_open = format_decimal_odds(d[["Away Odds Open"]]),
        home_odds_close = format_decimal_odds(d[["Home Odds Close"]]),
        away_odds_close = format_decimal_odds(d[["Away Odds Close"]]),
        stringsAsFactors = FALSE
      )
      logger::log_info(
        "Odds workbook date range: {min(out$schedule_date, na.rm = TRUE)} .. {max(out$schedule_date, na.rm = TRUE)}"
      )
      out
    },

    fetch_season = function(season, existing, abbr_to_name, odds_book) {
      log_step("NFL season fetch", as.character(season))
      logger::log_info("Requesting nflreadr::load_schedules({season})")
      sched <- as.data.frame(nflreadr::load_schedules(season))
      logger::log_info("Raw schedule rows={nrow(sched)}")
      sched <- sched[!is.na(sched$home_score) & !is.na(sched$away_score), , drop = FALSE]
      logger::log_info("Completed games kept={nrow(sched)}")
      if (nrow(sched) == 0) {
        stop("No completed NFL games for season ", season, call. = FALSE)
      }

      team_home <- unname(abbr_to_name[sched$home_team])
      team_away <- unname(abbr_to_name[sched$away_team])
      if (any(is.na(team_home)) || any(is.na(team_away))) {
        missing <- unique(c(
          sched$home_team[is.na(team_home)],
          sched$away_team[is.na(team_away)]
        ))
        stop("Unmapped NFL team abbreviations: ", paste(missing, collapse = ", "), call. = FALSE)
      }

      score_home <- as.numeric(sched$home_score)
      score_away <- as.numeric(sched$away_score)
      result <- ifelse(score_home > score_away, "H",
                       ifelse(score_home < score_away, "A", "T"))

      logger::log_info("Building stadium metadata from prior seasons")
      prior <- existing[existing$schedule_season < season, , drop = FALSE]
      if (nrow(prior) == 0) {
        prior <- existing
      }
      prior <- prior[order(prior$schedule_season, decreasing = TRUE), , drop = FALSE]
      stadium_map <- prior[!duplicated(as.character(prior$team_home)),
                           c("team_home", "stadium", "stadium_type", "stadium_location"),
                           drop = FALSE]
      stadium_map$team_home <- as.character(stadium_map$team_home)

      home_close <- format_decimal_odds(american_to_decimal(sched$home_moneyline))
      away_close <- format_decimal_odds(american_to_decimal(sched$away_moneyline))
      logger::log_info(
        "nflreadr close-odds available for {sum(!is.na(home_close))}/{nrow(sched)} games"
      )

      out <- data.frame(
        schedule_season = as.numeric(season),
        schedule_week = as.character(sched$week),
        schedule_date = as.Date(sched$gameday),
        team_away = team_away,
        score_away = score_away,
        team_home = team_home,
        score_home = score_home,
        stadium = NA_character_,
        stadium_type = NA_character_,
        stadium_location = NA_character_,
        result = result,
        spread = score_away - score_home,
        home_odds_open = NA_character_,
        away_odds_open = NA_character_,
        home_odds_close = home_close,
        away_odds_close = away_close,
        stringsAsFactors = FALSE
      )

      idx <- match(out$team_home, stadium_map$team_home)
      out$stadium <- as.character(stadium_map$stadium[idx])
      out$stadium_type <- as.character(stadium_map$stadium_type[idx])
      out$stadium_location <- as.character(stadium_map$stadium_location[idx])

      if ("stadium" %in% names(sched)) {
        has_stad <- !is.na(sched$stadium) & nzchar(as.character(sched$stadium))
        out$stadium[has_stad] <- as.character(sched$stadium[has_stad])
      }
      if ("roof" %in% names(sched)) {
        roof <- as.character(sched$roof)
        out$stadium_type[roof %in% c("dome", "closed")] <- "indoor"
        out$stadium_type[roof %in% c("outdoors", "open", "retractable")] <- "outdoor"
      }

      if (!is.null(odds_book)) {
        logger::log_info("Joining AusSportsBetting open/close odds")
        out <- private$join_aussports_odds(out, odds_book)
      } else {
        logger::log_warn("Skipping AusSportsBetting join (workbook unavailable)")
      }

      n_close <- sum(!is.na(out$home_odds_close))
      n_open <- sum(!is.na(out$home_odds_open))
      logger::log_info(
        "Season {season} odds coverage: open={n_open}/{nrow(out)}, close={n_close}/{nrow(out)}"
      )
      logger::log_info(
        "Season {season} result mix: {paste(names(table(out$result)), table(out$result), sep = '=', collapse = ', ')}"
      )
      out
    },

    join_aussports_odds = function(games, odds_book) {
      key <- function(d) {
        paste(as.character(d$schedule_date), d$team_home, d$team_away, sep = "|")
      }
      gkey <- key(games)
      okey <- key(odds_book)
      m <- match(gkey, okey)
      hit <- !is.na(m)
      if (!any(hit)) {
        logger::log_warn("No AusSportsBetting odds rows matched this season")
        return(games)
      }
      games$home_odds_open[hit] <- odds_book$home_odds_open[m[hit]]
      games$away_odds_open[hit] <- odds_book$away_odds_open[m[hit]]
      close_ok <- hit & !is.na(odds_book$home_odds_close[m])
      games$home_odds_close[close_ok] <- odds_book$home_odds_close[m[close_ok]]
      games$away_odds_close[close_ok] <- odds_book$away_odds_close[m[close_ok]]
      logger::log_info("Joined AusSportsBetting odds for {sum(hit)}/{nrow(games)} games")
      games
    }
  )
)
