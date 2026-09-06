#' Abstract R6 scraper with shared run/validate/save flow
#'
#' Subclasses implement `fetch(seasons)`.
#' Default behaviour scrapes only **finished** seasons.
#'
#' @export
Scraper <- R6::R6Class(
  "Scraper",
  public = list(
    #' @field name Dataset / scraper name
    name = NULL,
    #' @field store DatasetStore instance
    store = NULL,
    #' @field season_range SeasonRange instance
    season_range = NULL,
    #' @field season_col Name of season column
    season_col = NULL,
    #' @field schema Required column names
    schema = NULL,
    #' @field na_ok_cols Columns allowed to contain NA
    na_ok_cols = NULL,

    #' @description Create scraper
    #' @param name Dataset name
    #' @param store DatasetStore
    #' @param season_range SeasonRange
    #' @param season_col Season column
    #' @param schema Required columns
    #' @param na_ok_cols Columns exempt from NA checks
    initialize = function(name,
                          store = NULL,
                          season_range = NULL,
                          season_col = "Season",
                          schema = NULL,
                          na_ok_cols = character()) {
      self$name <- name
      self$store <- store %||% DatasetStore$new()
      self$season_range <- season_range %||% SeasonRange$new()
      self$season_col <- season_col
      self$schema <- schema
      self$na_ok_cols <- na_ok_cols
    },

    #' @description Fetch new rows for seasons (override in subclass)
    #' @param seasons Integer vector of season labels
    fetch = function(seasons) {
      stop("fetch() must be implemented by subclass", call. = FALSE)
    },

    #' @description Optional extra validation after schema checks
    #' @param data New data
    #' @param existing Existing data
    validate_extra = function(data, existing) {
      invisible(TRUE)
    },

    #' @description Run scrape for missing finished seasons and save
    #' @param seasons Optional explicit seasons
    #' @param save Whether to write the updated dataset
    #' @param prefer_local Prefer local staged data as baseline
    run = function(seasons = NULL, save = TRUE, prefer_local = TRUE) {
      log_step(paste0(self$name, "$run"), "start")
      logger::log_info(
        "{self$name}: prefer_local={prefer_local}, save={save}"
      )
      existing <- self$store$load(self$name, prefer_local = prefer_local)
      logger::log_info(
        "{self$name}: baseline rows={nrow(existing)}, cols={ncol(existing)}"
      )
      if (is.null(self$schema)) {
        self$schema <- names(existing)
      }

      last_collected <- max(as.numeric(existing[[self$season_col]]), na.rm = TRUE)
      finished <- self$season_range$finished_season()
      seasons <- seasons %||% self$season_range$missing_seasons(last_collected)

      seasons <- as.integer(seasons)
      seasons <- seasons[!is.na(seasons) & seasons <= finished]

      season_vals <- as.numeric(existing[[self$season_col]])
      has_in_progress <- any(season_vals > finished, na.rm = TRUE)

      logger::log_info(
        "{self$name}: last_collected={last_collected}, finished_season={finished}, requested=[{paste(seasons, collapse = ', ')}]"
      )

      if (length(seasons) == 0) {
        logger::log_info(
          "{self$name}: already up to date through finished season {finished} (last collected: {last_collected})"
        )
        if (isTRUE(has_in_progress)) {
          logger::log_warn(
            "{self$name}: removing in-progress seasons > {finished} from staged data"
          )
          existing <- existing[!is.na(season_vals) & season_vals <= finished, , drop = FALSE]
          rownames(existing) <- NULL
          if (isTRUE(save)) {
            self$store$save(self$name, existing)
          }
        }
        log_step(paste0(self$name, "$run"), "done (up to date)")
        return(invisible(existing))
      }

      logger::log_info(
        "{self$name}: scraping finished seasons {paste(seasons, collapse = ', ')} (last collected: {last_collected}, finished through: {finished})"
      )
      new_data <- self$fetch(seasons)
      if (is.null(new_data) || nrow(new_data) == 0) {
        logger::log_warn("{self$name}: fetch returned no rows")
        log_step(paste0(self$name, "$run"), "done (no new rows)")
        return(invisible(existing))
      }
      logger::log_info("{self$name}: fetched {nrow(new_data)} new rows")

      logger::log_info("{self$name}: aligning schema/types to baseline")
      new_data <- self$store$align_to(new_data, existing)
      logger::log_info("{self$name}: validating new rows")
      self$store$validate(
        new_data,
        schema = self$schema,
        season_col = self$season_col,
        na_ok_cols = self$na_ok_cols
      )
      logger::log_info("{self$name}: running extra validation")
      self$validate_extra(new_data, existing)

      existing <- existing[!is.na(season_vals) & season_vals <= finished, , drop = FALSE]

      overlap <- existing[[self$season_col]] %in% unique(new_data[[self$season_col]])
      if (any(overlap)) {
        logger::log_warn(
          "Replacing existing rows for seasons: {paste(unique(existing[[self$season_col]][overlap]), collapse = ', ')}"
        )
        existing <- existing[!overlap, , drop = FALSE]
      }

      updated <- rbind(existing, new_data)
      rownames(updated) <- NULL
      logger::log_info(
        "{self$name}: combined dataset rows={nrow(updated)} (baseline kept={nrow(existing)}, added={nrow(new_data)})"
      )

      if (isTRUE(save)) {
        self$store$save(self$name, updated)
      } else {
        logger::log_info("{self$name}: save=FALSE; skipping write")
      }
      log_step(paste0(self$name, "$run"), "done")
      invisible(updated)
    }
  )
)
