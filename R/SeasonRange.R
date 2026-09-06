#' Season range helpers for sports seasons
#'
#' @description
#' Supports three labeling conventions:
#' - `end_year` (EPL/NBA/football): 2025-26 -> 2026
#' - `start_year` (NFL): 2025 season starts Sep 2025
#' - `calendar` (MLB): season year equals calendar year
#'
#' By default scrapers only request **finished** seasons
#' (`finished_season()`), never in-progress data.
#'
#' @export
SeasonRange <- R6::R6Class(
  "SeasonRange",
  public = list(
    #' @description Create a SeasonRange
    #' @param start_month Month (1-12) when a new season begins
    #' @param end_month Month when the season typically ends (for finished detection)
    #' @param label Season label convention
    initialize = function(start_month = 8L,
                          end_month = NULL,
                          label = c("end_year", "start_year", "calendar")) {
      private$start_month <- as.integer(start_month)
      private$end_month <- if (is.null(end_month)) NULL else as.integer(end_month)
      private$label <- match.arg(label)
    },

    #' @description Active (possibly in-progress) season label for a date
    #' @param date Date to evaluate (defaults to today)
    current_season = function(date = Sys.Date()) {
      date <- as.Date(date)
      y <- as.integer(format(date, "%Y"))
      m <- as.integer(format(date, "%m"))
      if (private$label == "calendar") {
        return(y)
      }
      if (private$label == "end_year") {
        if (m >= private$start_month) y + 1L else y
      } else {
        # start_year: NFL-style (season Y runs start_month Y through ~Feb Y+1)
        if (m >= private$start_month) {
          y
        } else if (m <= 2L) {
          y - 1L
        } else {
          y
        }
      }
    },

    #' @description Latest fully finished season (excludes in-progress)
    #' @param date Date to evaluate
    finished_season = function(date = Sys.Date()) {
      date <- as.Date(date)
      y <- as.integer(format(date, "%Y"))
      m <- as.integer(format(date, "%m"))

      if (private$label == "calendar") {
        end_m <- private$end_month %||% 10L
        if (m > end_m) y else y - 1L
      } else if (private$label == "start_year") {
        self$current_season(date) - 1L
      } else {
        # end_year with optional end_month for offseason gaps
        end_m <- private$end_month %||% (private$start_month - 3L)
        if (m >= private$start_month) {
          # New campaign started; previous end-year is y
          y
        } else if (m > end_m) {
          # Offseason after completion; campaign ending in y is done
          y
        } else {
          # Still inside the campaign that ends in y
          y - 1L
        }
      }
    },

    #' @description Seasons missing after the last collected finished season
    #' @param last_collected Max season already stored
    #' @param through Upper bound (defaults to finished_season())
    missing_seasons = function(last_collected, through = NULL) {
      through <- through %||% self$finished_season()
      last_collected <- as.integer(last_collected)
      through <- as.integer(through)
      if (is.na(last_collected) || length(last_collected) == 0) {
        return(through)
      }
      if (through <= last_collected) {
        return(integer(0))
      }
      seq.int(last_collected + 1L, through)
    },

    #' @description Convert end-year season to openfootball folder label
    #' @param season End-year season (e.g. 2026)
    to_campaign_label = function(season) {
      season <- as.integer(season)
      paste0(season - 1L, "-", substr(as.character(season), 3, 4))
    }
  ),
  private = list(
    start_month = 8L,
    end_month = NULL,
    label = "end_year"
  )
)
