# One Basketball-Reference season is shared by the East and West scrapers.
.nba_standings_cache <- new.env(parent = emptyenv())

#' Strip the Basketball-Reference playoff marker from a team name
#' @keywords internal
strip_bref_playoff_mark <- function(teams) {
  trimws(sub("[*]$", "", as.character(teams)))
}

#' Parse one Basketball-Reference table that may be wrapped in an HTML comment
#'
#' @param html League-page HTML
#' @param table_id Table id, such as `totals-team`
#' @return Data frame of `data-stat` columns
#' @keywords internal
parse_bref_table <- function(html, table_id) {
  html <- gsub("<!--", "", html, fixed = TRUE)
  html <- gsub("-->", "", html, fixed = TRUE)
  doc <- rvest::read_html(html)
  node <- rvest::html_element(doc, paste0("table#", table_id))
  if (inherits(node, "xml_missing")) {
    stop("Basketball-Reference table not found: ", table_id, call. = FALSE)
  }
  rows <- rvest::html_elements(node, "tbody > tr")
  cls <- rvest::html_attr(rows, "class")
  cls[is.na(cls)] <- ""
  rows <- rows[!grepl("thead", cls, fixed = TRUE)]
  if (length(rows) == 0) {
    stop("Basketball-Reference table ", table_id, " has no data rows", call. = FALSE)
  }

  parsed <- lapply(rows, function(row) {
    cells <- rvest::html_elements(row, "th, td")
    stats <- rvest::html_attr(cells, "data-stat")
    vals <- rvest::html_text2(cells)
    keep <- !is.na(stats) & stats != ""
    stats::setNames(vals[keep], stats[keep])
  })
  cols <- unique(unlist(lapply(parsed, names), use.names = FALSE))
  out <- as.data.frame(
    lapply(cols, function(col) {
      vapply(parsed, function(row) {
        if (col %in% names(row)) row[[col]] else NA_character_
      }, character(1))
    }),
    stringsAsFactors = FALSE
  )
  names(out) <- cols
  out
}

#' Build one conference standings table in the SportsAnalytics270 schema
#'
#' Rank follows Basketball-Reference conference order. Points scored and
#' allowed are season totals, not per-game rates.
#'
#' @param standings Conference standings (`team`, `wins`, `losses`,
#'   `win_loss_pct`, `gb`, `conference`)
#' @param totals Team season totals with `team` and `pts`
#' @param opponent Opponent season totals with `team` and `opp_pts`
#' @param conference `"E"` or `"W"`
#' @param season Ending calendar year of the campaign
#' @return Data frame with columns Rank, Team, W, L, Pct, GB, Season, PS, PA
#' @keywords internal
assemble_nba_conference_standings <- function(standings, totals, opponent,
                                              conference, season) {
  conference <- match.arg(conference, c("E", "W"))
  part <- standings[standings$conference == conference, , drop = FALSE]
  if (nrow(part) == 0) {
    stop("No ", conference, " standings for season ", season, call. = FALSE)
  }

  totals_team <- strip_bref_playoff_mark(totals$team)
  opponent_team <- strip_bref_playoff_mark(opponent$team)
  ps <- as.numeric(totals$pts)[match(part$team, totals_team)]
  pa <- as.numeric(opponent$opp_pts)[match(part$team, opponent_team)]
  missing <- part$team[is.na(ps) | is.na(pa)]
  if (length(missing) > 0) {
    stop(
      "Missing point totals for season ", season, ": ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  data.frame(
    Rank = seq_len(nrow(part)),
    Team = as.character(part$team),
    W = as.integer(part$wins),
    L = as.integer(part$losses),
    Pct = as.numeric(part$win_loss_pct),
    GB = as.character(part$gb),
    Season = as.numeric(season),
    PS = ps,
    PA = pa,
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

#' NBA conference standings scraper (`nba_east` / `nba_west`)
#'
#' Basketball-Reference final regular-season standings. Season labels match
#' SportsAnalytics270 (`Season` = ending calendar year; 2026 is the 2025-26
#' campaign). Wins, losses, winning percentage, and games behind come from the
#' conference standings page. Points scored and allowed are season totals from
#' the league team and opponent tables.
#'
#' The packaged baselines stop at 2024 (the 2023-24 season).
#'
#' @export
NbaStandingsScraper <- R6::R6Class(
  "NbaStandingsScraper",
  inherit = Scraper,
  public = list(
    #' @field conference Conference code, `"E"` or `"W"`
    conference = NULL,

    #' @description Create an East or West standings scraper
    #' @param conference `"east"` or `"west"`
    #' @param store DatasetStore
    initialize = function(conference = c("east", "west"), store = NULL) {
      conference <- match.arg(conference)
      cfg_name <- paste0("nba_", conference)
      cfg <- tryCatch(load_app_config()[[cfg_name]], error = function(e) NULL)
      schema <- if (!is.null(cfg$schema)) unlist(cfg$schema, use.names = FALSE) else NULL
      super$initialize(
        name = cfg$object_name %||% cfg_name,
        store = store,
        season_range = SeasonRange$new(
          start_month = 10L, end_month = 6L, label = "end_year"
        ),
        season_col = cfg$season_col %||% "Season",
        schema = schema
      )
      self$conference <- cfg$conference %||% if (conference == "east") "E" else "W"
    },

    #' @description Fetch final standings for finished seasons
    #' @param seasons Ending-year season labels (e.g. 2026 = 2025-26)
    fetch = function(seasons) {
      log_step(
        "NbaStandingsScraper$fetch",
        paste(self$name, paste(seasons, collapse = ", "))
      )
      if (!requireNamespace("hoopR", quietly = TRUE)) {
        stop("Package 'hoopR' is required for NbaStandingsScraper", call. = FALSE)
      }
      seasons <- as.integer(seasons)
      conf_key <- if (identical(self$conference, "E")) "east" else "west"
      parts <- vector("list", length(seasons))
      for (i in seq_along(seasons)) {
        log_progress(i, length(seasons), paste(self$name, seasons[[i]]))
        parts[[i]] <- private$load_season(seasons[[i]])[[conf_key]]
        logger::log_info("{self$name} {seasons[[i]]}: {nrow(parts[[i]])} teams")
      }
      out <- do.call(rbind, parts)
      rownames(out) <- NULL
      logger::log_info("NbaStandingsScraper$fetch complete: {nrow(out)} rows")
      out
    },

    #' @description Require 15 teams and a full 82-game schedule
    #' @param data New data
    #' @param existing Existing data
    validate_extra = function(data, existing) {
      for (season in unique(as.numeric(data$Season))) {
        rows <- data[as.numeric(data$Season) == season, , drop = FALSE]
        if (nrow(rows) != 15L) {
          stop(
            self$name, " season ", season, " has ", nrow(rows),
            " teams (expected 15)",
            call. = FALSE
          )
        }
        short <- rows$W + rows$L != 82L
        if (any(short)) {
          stop(
            self$name, " season ", season,
            " is not a full 82-game schedule for: ",
            paste(rows$Team[short], collapse = ", "),
            call. = FALSE
          )
        }
      }
      invisible(TRUE)
    }
  ),
  private = list(
    load_season = function(season) {
      key <- as.character(season)
      if (exists(key, envir = .nba_standings_cache, inherits = FALSE)) {
        logger::log_info("Using cached NBA standings for season {season}")
        return(get(key, envir = .nba_standings_cache, inherits = FALSE))
      }

      logger::log_info("Fetching NBA conference standings for season {season} via hoopR")
      standings <- as.data.frame(hoopR::bref_standings(season = season))
      if (nrow(standings) == 0) {
        stop("No Basketball-Reference standings for season ", season, call. = FALSE)
      }
      points <- private$fetch_point_tables(season)
      out <- list(
        east = assemble_nba_conference_standings(
          standings, points$totals, points$opponent, "E", season
        ),
        west = assemble_nba_conference_standings(
          standings, points$totals, points$opponent, "W", season
        )
      )
      assign(key, out, envir = .nba_standings_cache)
      out
    },

    fetch_point_tables = function(season) {
      url <- paste0(
        "https://www.basketball-reference.com/leagues/NBA_",
        season,
        ".html"
      )
      logger::log_info("Downloading NBA team and opponent totals: {url}")
      # Basketball-Reference throttles bursts of league-page requests
      Sys.sleep(1)
      resp <- httr2::request(url) |>
        httr2::req_user_agent(default_user_agent()) |>
        httr2::req_headers(Accept = "text/html") |>
        httr2::req_timeout(60) |>
        httr2::req_error(is_error = function(resp) FALSE) |>
        httr2::req_perform()
      status <- httr2::resp_status(resp)
      if (status >= 400) {
        stop(
          "Basketball-Reference HTTP ", status, " for season ", season,
          call. = FALSE
        )
      }
      html <- httr2::resp_body_string(resp)
      totals <- parse_bref_table(html, "totals-team")
      opponent <- parse_bref_table(html, "totals-opponent")
      if (!all(c("team", "pts") %in% names(totals))) {
        stop("Team totals table for season ", season, " is missing team/pts", call. = FALSE)
      }
      if (!all(c("team", "opp_pts") %in% names(opponent))) {
        stop(
          "Opponent totals table for season ", season, " is missing team/opp_pts",
          call. = FALSE
        )
      }
      list(totals = totals, opponent = opponent)
    }
  )
)
