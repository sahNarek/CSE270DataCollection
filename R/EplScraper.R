#' Normalize EPL team names to SportsAnalytics270 conventions
#'
#' @param names Character vector of team names
#' @param known_teams Optional known team names from existing data
#' @return Character vector of normalized names
#' @keywords internal
normalize_epl_teams <- function(names, known_teams = character()) {
  strip_suffix <- function(x) {
    sub(" (FC|AFC)$", "", x)
  }
  vapply(names, function(n) {
    if (length(known_teams) && n %in% known_teams) {
      return(n)
    }
    stripped <- strip_suffix(n)
    if (length(known_teams) && stripped %in% known_teams) {
      return(stripped)
    }
    # Prefer historical spelling when only suffix differs
    if (length(known_teams)) {
      candidates <- known_teams[strip_suffix(known_teams) == stripped]
      if (length(candidates) == 1) {
        return(candidates[[1]])
      }
    }
    for (sfx in c(" FC", " AFC")) {
      with_sfx <- paste0(stripped, sfx)
      if (length(known_teams) && with_sfx %in% known_teams) {
        return(with_sfx)
      }
    }
    n
  }, character(1), USE.NAMES = FALSE)
}

#' Extract full-time score from openfootball match score object
#' @keywords internal
extract_ft_score <- function(score) {
  if (is.null(score)) {
    return(c(NA_real_, NA_real_))
  }
  if (is.list(score) && !is.null(score$ft) && length(score$ft) >= 2) {
    return(c(as.numeric(score$ft[[1]]), as.numeric(score$ft[[2]])))
  }
  # Rare shape: bare two-element list/vector of FT goals
  if (is.list(score) && is.null(score$ft) && is.null(score$ht) && length(score) >= 2) {
    vals <- unlist(score, use.names = FALSE)
    if (length(vals) >= 2 && all(is.numeric(vals[1:2]))) {
      return(c(as.numeric(vals[[1]]), as.numeric(vals[[2]])))
    }
  }
  if (is.numeric(score) && length(score) >= 2) {
    return(c(as.numeric(score[[1]]), as.numeric(score[[2]])))
  }
  c(NA_real_, NA_real_)
}

#' EPL games scraper (SportsAnalytics270 `epl` schema)
#'
#' Default source is openfootball JSON (GitHub). worldfootball.net is kept as
#' an optional source but is often blocked by Cloudflare.
#'
#' @export
EplScraper <- R6::R6Class(
  "EplScraper",
  inherit = Scraper,
  public = list(
    #' @field cfg EPL section of config
    cfg = NULL,
    #' @field known_teams Team names from baseline data (set on first fetch)
    known_teams = NULL,

    #' @description Create EPL scraper
    #' @param store DatasetStore
    #' @param season_range SeasonRange
    initialize = function(store = NULL, season_range = NULL) {
      cfg_all <- load_app_config()
      cfg <- cfg_all$epl
      super$initialize(
        name = cfg$object_name %||% "epl",
        store = store,
        season_range = season_range %||% SeasonRange$new(
          start_month = 8L, end_month = 5L, label = "end_year"
        ),
        season_col = cfg$season_col %||% "Season",
        schema = unlist(cfg$schema, use.names = FALSE)
      )
      self$cfg <- cfg
      self$known_teams <- character()
    },

    #' @description Fetch EPL match rows for seasons
    #' @param seasons End-year seasons
    fetch = function(seasons) {
      log_step("EplScraper$fetch", paste(seasons, collapse = ", "))
      # Always normalize against published package names so local bad names
      # from a previous run cannot poison mapping.
      self$known_teams <- private$load_known_teams()
      logger::log_info("Known EPL team names for normalization: {length(self$known_teams)}")

      source <- self$cfg$source %||% "openfootball"
      logger::log_info("EPL source={source}")
      seasons <- as.integer(seasons)
      parts <- vector("list", length(seasons))
      for (i in seq_along(seasons)) {
        log_progress(i, length(seasons), paste("EPL season", seasons[[i]]))
        if (identical(source, "worldfootball")) {
          parts[[i]] <- private$fetch_worldfootball_season(seasons[[i]])
        } else {
          parts[[i]] <- private$fetch_openfootball_season(seasons[[i]])
        }
        logger::log_info("Season {seasons[[i]]}: {nrow(parts[[i]])} rows")
      }
      out <- do.call(rbind, parts)
      rownames(out) <- NULL
      logger::log_info("EplScraper$fetch complete: {nrow(out)} rows")
      out
    },

    #' @description Extra checks: rounds, goals, team coverage
    #' @param data New rows
    #' @param existing Existing rows
    validate_extra = function(data, existing) {
      if (any(data$HG < 0 | data$AG < 0, na.rm = TRUE)) {
        stop("Negative goals found", call. = FALSE)
      }
      rounds <- self$cfg$rounds %||% 38
      expected <- rounds * 10
      if (any(data$Round < 1 | data$Round > rounds, na.rm = TRUE)) {
        stop("Round out of expected range", call. = FALSE)
      }

      for (season in unique(data$Season)) {
        n <- sum(data$Season == season)
        if (n != expected) {
          stop(
            "Season ", season, " is incomplete or oversized: ", n,
            " rows (expected ", expected, " for a finished season)",
            call. = FALSE
          )
        }
      }
      invisible(TRUE)
    }
  ),
  private = list(
    load_known_teams = function() {
      pkg_data <- tryCatch(
        self$store$load(self$name, prefer_local = FALSE),
        error = function(e) NULL
      )
      if (!is.null(pkg_data)) {
        return(unique(c(pkg_data$Home, pkg_data$Away)))
      }
      local <- tryCatch(
        self$store$load(self$name, prefer_local = TRUE),
        error = function(e) NULL
      )
      if (is.null(local)) {
        return(character())
      }
      unique(c(local$Home, local$Away))
    },

    fetch_openfootball_season = function(season) {
      label <- self$season_range$to_campaign_label(season)
      base <- self$cfg$openfootball_base_url %||%
        "https://raw.githubusercontent.com/openfootball/football.json/master"
      url <- paste0(base, "/", label, "/en.1.json")
      logger::log_info("Fetching openfootball EPL {label} from {url}")

      raw <- tryCatch(
        jsonlite::fromJSON(url, simplifyVector = FALSE),
        error = function(e) {
          stop("Failed to download ", url, ": ", conditionMessage(e), call. = FALSE)
        }
      )

      rows <- lapply(raw$matches, function(m) {
        ft <- extract_ft_score(m$score)
        if (any(is.na(ft))) {
          return(NULL)
        }
        round_num <- as.numeric(stringr::str_match(m$round, "(\\d+)$")[, 2])
        data.frame(
          Home = normalize_epl_teams(m$team1, self$known_teams),
          Away = normalize_epl_teams(m$team2, self$known_teams),
          HG = ft[[1]],
          AG = ft[[2]],
          Round = round_num,
          Season = as.numeric(season),
          stringsAsFactors = FALSE
        )
      })
      rows <- Filter(Negate(is.null), rows)
      if (length(rows) == 0) {
        logger::log_warn("No completed matches for season {season}")
        return(data.frame(
          Home = character(), Away = character(),
          HG = numeric(), AG = numeric(),
          Round = numeric(), Season = numeric(),
          stringsAsFactors = FALSE
        ))
      }
      do.call(rbind, rows)
    },

    fetch_worldfootball_season = function(season) {
      rounds <- self$cfg$rounds %||% 38
      base <- self$cfg$worldfootball_base_url %||%
        "https://www.worldfootball.net/schedule/eng-premier-league-"
      season_url <- paste0(base, season - 1, "-", season, "-spieltag/")
      logger::log_info("Fetching worldfootball EPL {season} from {season_url}")

      season_games <- NULL
      for (game_round in seq_len(rounds)) {
        link <- paste0(season_url, game_round, "/")
        logger::log_debug("GET {link}")
        page <- tryCatch(
          rvest::read_html(link),
          error = function(e) {
            stop(
              "worldfootball fetch failed (", conditionMessage(e),
              "). Prefer source: openfootball in config.",
              call. = FALSE
            )
          }
        )
        round_games <- rvest::html_table(page)[[2]][, -c(1, 2, 4, 7)]
        round_games$Round <- game_round
        season_games <- rbind(season_games, round_games)
      }

      game_results <- stringr::str_split_fixed(season_games$X6, pattern = ":", n = 4)
      full_time_results <- stringr::str_split_fixed(game_results[, 2], pattern = "[(]", n = 2)
      scores <- data.frame(
        HG = as.numeric(game_results[, 1]),
        AG = as.numeric(full_time_results[, 1])
      )
      scoresheets <- season_games[, c(1, 2, 4)]
      colnames(scoresheets)[1:2] <- c("Home", "Away")
      scoresheets$Season <- as.numeric(season)
      scoresheets <- data.frame(scoresheets, scores, stringsAsFactors = FALSE)
      scoresheets[, c("Home", "Away", "HG", "AG", "Round", "Season")]
    }
  )
)
