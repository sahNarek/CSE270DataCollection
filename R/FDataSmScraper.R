#' European football scraper (`f_data_sm` dataset)
#'
#' Prefers football-data.co.uk league CSVs (live, then Wayback, then local
#' `data-raw/f_data_sm/<seasoncode>/`) for results + Bet365 1X2 odds.
#' Falls back to openfootball JSON for results-only when CSVs are unavailable.
#'
#' @export
FDataSmScraper <- R6::R6Class(
  "FDataSmScraper",
  inherit = Scraper,
  public = list(
    #' @field cfg Config section
    cfg = NULL,

    #' @description Create f_data_sm scraper
    #' @param store DatasetStore
    initialize = function(store = NULL) {
      cfg_all <- load_app_config()
      cfg <- cfg_all$f_data_sm
      schema <- if (!is.null(cfg$schema)) unlist(cfg$schema, use.names = FALSE) else NULL
      super$initialize(
        name = cfg$object_name %||% "f_data_sm",
        store = store,
        season_range = SeasonRange$new(
          start_month = 7L, end_month = 5L, label = "end_year"
        ),
        season_col = cfg$season_col %||% "SEASON",
        schema = schema,
        na_ok_cols = c("H", "D", "A", "LEAGUE")
      )
      self$cfg <- cfg
    },

    #' @description Fetch multi-league results for finished seasons
    #' @param seasons Ending-year season labels
    fetch = function(seasons) {
      log_step("FDataSmScraper$fetch", paste(seasons, collapse = ", "))
      existing <- self$store$load(self$name, prefer_local = FALSE)
      league_map <- private$league_lookup(existing)
      logger::log_info("League lookup rows={nrow(league_map)}")
      seasons <- as.integer(seasons)
      parts <- vector("list", length(seasons))
      for (i in seq_along(seasons)) {
        log_progress(i, length(seasons), paste("f_data_sm season", seasons[[i]]))
        parts[[i]] <- private$fetch_season(seasons[[i]], league_map)
      }
      out <- do.call(rbind, parts)
      rownames(out) <- NULL
      logger::log_info("FDataSmScraper$fetch complete: {nrow(out)} rows")
      out
    }
  ),
  private = list(
    league_meta = function() {
      list(
        E0 = list(country = "England"),
        SC0 = list(country = "Scotland"),
        D1 = list(country = "Germany"),
        SP1 = list(country = "Spain"),
        I1 = list(country = "Italy"),
        F1 = list(country = "France"),
        B1 = list(country = "Belgium"),
        N1 = list(country = "Netherlands"),
        P1 = list(country = "Portugal"),
        T1 = list(country = "Turkey"),
        G1 = list(country = "Greece")
      )
    },

    openfootball_files = function() {
      list(
        E0 = "en.1.json", SC0 = "sco.1.json", D1 = "de.1.json",
        SP1 = "es.1.json", I1 = "it.1.json", F1 = "fr.1.json",
        B1 = "be.1.json", N1 = "nl.1.json", P1 = "pt.1.json",
        T1 = "tr.1.json", G1 = "gr.1.json"
      )
    },

    league_lookup = function(existing) {
      unique(existing[, c("COUNTRY", "LEAGUE"), drop = FALSE])
    },

    data_raw_dir = function() {
      raw <- self$cfg$data_raw_dir %||% file.path(project_root(), "data-raw", "f_data_sm")
      if (!grepl("^(/|[A-Za-z]:)", raw)) {
        raw <- file.path(project_root(), raw)
      }
      raw
    },

    parse_fd_date = function(x) {
      x <- as.character(x)
      # football-data uses dd/mm/yyyy or dd/mm/yy
      d <- as.Date(x, format = "%d/%m/%Y")
      miss <- is.na(d)
      if (any(miss)) {
        d[miss] <- as.Date(x[miss], format = "%d/%m/%y")
      }
      d
    },

    fetch_season = function(season, league_map) {
      log_step("f_data_sm season", as.character(season))
      meta <- private$league_meta()
      codes <- names(meta)
      chunks <- list()
      odds_n <- 0L
      total_n <- 0L

      for (i in seq_along(codes)) {
        code <- codes[[i]]
        country <- meta[[code]]$country
        log_progress(i, length(codes), paste0(country, " (", code, ")"))
        league_name <- league_map$LEAGUE[league_map$COUNTRY == country][1]
        fd <- fetch_football_data_csv(code, season, data_raw_dir = private$data_raw_dir())
        if (!is.null(fd) && nrow(fd) > 0) {
          logger::log_info("{code}: parsing football-data CSV ({nrow(fd)} raw rows)")
          rows <- private$from_football_data(fd, season, country, league_name)
        } else {
          logger::log_info("{code}: football-data unavailable; falling back to openfootball")
          rows <- private$from_openfootball(code, season, country, league_name)
        }
        if (!is.null(rows) && nrow(rows) > 0) {
          chunks[[code]] <- rows
          total_n <- total_n + nrow(rows)
          odds_n <- odds_n + sum(!is.na(rows$H))
          logger::log_info(
            "{code}: kept {nrow(rows)} matches ({sum(!is.na(rows$H))} with odds)"
          )
        } else {
          logger::log_warn("{code}: no rows produced")
        }
      }

      if (length(chunks) == 0) {
        stop("No f_data_sm matches fetched for season ", season, call. = FALSE)
      }
      logger::log_info(
        "Season {season}: {total_n} matches, {odds_n} with H/D/A odds across {length(chunks)} leagues"
      )
      do.call(rbind, chunks)
    },

    from_football_data = function(fd, season, country, league_name) {
      need <- c("Date", "HomeTeam", "AwayTeam", "FTHG", "FTAG", "FTR")
      if (!all(need %in% names(fd))) {
        logger::log_warn("football-data CSV missing required columns for {country}")
        return(NULL)
      }
      fthg <- as.numeric(fd$FTHG)
      ftag <- as.numeric(fd$FTAG)
      keep <- !is.na(fthg) & !is.na(ftag)
      fd <- fd[keep, , drop = FALSE]
      fthg <- fthg[keep]
      ftag <- ftag[keep]
      if (nrow(fd) == 0) {
        return(NULL)
      }

      ftr <- as.character(fd$FTR)
      ftr[!ftr %in% c("H", "D", "A")] <- ifelse(
        fthg[!ftr %in% c("H", "D", "A")] > ftag[!ftr %in% c("H", "D", "A")], "H",
        ifelse(fthg[!ftr %in% c("H", "D", "A")] < ftag[!ftr %in% c("H", "D", "A")], "A", "D")
      )

      h <- if ("B365H" %in% names(fd)) as.numeric(fd$B365H) else NA_real_
      d <- if ("B365D" %in% names(fd)) as.numeric(fd$B365D) else NA_real_
      a <- if ("B365A" %in% names(fd)) as.numeric(fd$B365A) else NA_real_

      data.frame(
        SEASON = as.numeric(season),
        COUNTRY = country,
        LEAGUE = if (is.na(league_name)) NA_character_ else as.character(league_name),
        DATE = as.POSIXct(private$parse_fd_date(fd$Date)),
        HOMETEAM = as.character(fd$HomeTeam),
        AWAYTEAM = as.character(fd$AwayTeam),
        FTSC = paste(fthg, ftag, sep = ":"),
        FTR = ftr,
        FTHG = fthg,
        FTAG = ftag,
        FTTG = fthg + ftag,
        H = h,
        D = d,
        A = a,
        stringsAsFactors = FALSE
      )
    },

    from_openfootball = function(code, season, country, league_name) {
      files <- private$openfootball_files()
      if (is.null(files[[code]])) {
        return(NULL)
      }
      label <- self$season_range$to_campaign_label(season)
      base <- self$cfg$openfootball_base_url %||%
        "https://raw.githubusercontent.com/openfootball/football.json/master"
      url <- paste0(base, "/", label, "/", files[[code]])
      logger::log_info("Fallback openfootball {country} ({code}) from {url}")
      raw <- tryCatch(
        jsonlite::fromJSON(url, simplifyVector = FALSE),
        error = function(e) {
          logger::log_warn("Skip {code}: {conditionMessage(e)}")
          NULL
        }
      )
      if (is.null(raw) || is.null(raw$matches)) {
        return(NULL)
      }
      rows <- lapply(raw$matches, function(m) {
        ft <- extract_ft_score(m$score)
        if (any(is.na(ft))) {
          return(NULL)
        }
        ftr <- if (ft[[1]] > ft[[2]]) "H" else if (ft[[1]] < ft[[2]]) "A" else "D"
        data.frame(
          SEASON = as.numeric(season),
          COUNTRY = country,
          LEAGUE = if (is.na(league_name)) NA_character_ else as.character(league_name),
          DATE = as.POSIXct(as.Date(m$date)),
          HOMETEAM = as.character(m$team1),
          AWAYTEAM = as.character(m$team2),
          FTSC = paste(ft[[1]], ft[[2]], sep = ":"),
          FTR = ftr,
          FTHG = as.numeric(ft[[1]]),
          FTAG = as.numeric(ft[[2]]),
          FTTG = as.numeric(ft[[1]] + ft[[2]]),
          H = NA_real_,
          D = NA_real_,
          A = NA_real_,
          stringsAsFactors = FALSE
        )
      })
      rows <- Filter(Negate(is.null), rows)
      if (length(rows) == 0) {
        return(NULL)
      }
      do.call(rbind, rows)
    }
  )
)
