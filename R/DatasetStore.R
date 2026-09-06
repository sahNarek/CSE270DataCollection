#' Dataset load/save/validate for staged sports data
#'
#' Loads baseline data from SportsAnalytics270 (or local override),
#' saves updated objects under datasets/<name>/, and checks schema.
#'
#' @export
DatasetStore <- R6::R6Class(
  "DatasetStore",
  public = list(
    #' @field data_dir Root directory for staged datasets
    data_dir = NULL,
    #' @field package_name Package providing baseline datasets
    package_name = NULL,
    #' @field folder_map Optional object_name -> subfolder overrides
    folder_map = NULL,

    #' @description Create a DatasetStore
    #' @param data_dir Relative or absolute data directory
    #' @param package_name Baseline data package name
    #' @param folder_map Named character vector of folder overrides
    initialize = function(data_dir = NULL, package_name = NULL, folder_map = NULL) {
      cfg <- tryCatch(load_app_config(), error = function(e) list())
      data_dir <- data_dir %||% (cfg$data_dir %||% "datasets")
      package_name <- package_name %||% (cfg$package_data %||% "SportsAnalytics270")
      folder_map <- folder_map %||% cfg$folder_map

      if (!grepl("^(/|[A-Za-z]:)", data_dir)) {
        data_dir <- file.path(project_root(), data_dir)
      }
      self$data_dir <- data_dir
      self$package_name <- package_name
      self$folder_map <- folder_map
      dir.create(self$data_dir, recursive = TRUE, showWarnings = FALSE)
    },

    #' @description Path for a dataset object file
    #' @param name Dataset folder / object name
    path_for = function(name) {
      folder <- name
      if (!is.null(self$folder_map) && !is.null(self$folder_map[[name]])) {
        folder <- self$folder_map[[name]]
      }
      file.path(self$data_dir, folder, paste0(name, ".rda"))
    },

    #' @description Load dataset: local staged file if present, else package
    #' @param name Object / file name (e.g. "epl")
    #' @param prefer_local Prefer local staged .rda over package data
    load = function(name, prefer_local = TRUE) {
      local_path <- self$path_for(name)
      logger::log_info(
        "DatasetStore$load('{name}'): prefer_local={prefer_local}, path={local_path}"
      )
      if (prefer_local && file.exists(local_path)) {
        logger::log_info("Loading local dataset: {local_path}")
        env <- new.env(parent = emptyenv())
        load(local_path, envir = env)
        if (!exists(name, envir = env, inherits = FALSE)) {
          stop("File ", local_path, " does not contain object '", name, "'", call. = FALSE)
        }
        obj <- env[[name]]
        logger::log_info(
          "Loaded local '{name}': rows={nrow(obj)}, cols={ncol(obj)}"
        )
        return(obj)
      }

      logger::log_info("Loading '{name}' from package {self$package_name}")
      if (!requireNamespace(self$package_name, quietly = TRUE)) {
        stop("Package ", self$package_name, " is not installed", call. = FALSE)
      }
      env <- new.env(parent = emptyenv())
      utils::data(list = name, package = self$package_name, envir = env)
      if (!exists(name, envir = env, inherits = FALSE)) {
        stop("Package ", self$package_name, " has no dataset '", name, "'", call. = FALSE)
      }
      obj <- env[[name]]
      logger::log_info(
        "Loaded package '{name}': rows={nrow(obj)}, cols={ncol(obj)}"
      )
      obj
    },

    #' @description Save dataset as .rda under datasets/<name>/
    #' @param name Object name
    #' @param data Data frame to save
    save = function(name, data) {
      path <- self$path_for(name)
      logger::log_info("DatasetStore$save('{name}'): rows={nrow(data)} -> {path}")
      dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
      assign(name, data)
      save(list = name, file = path)
      size <- file.info(path)$size
      logger::log_info(
        "Saved {name} ({nrow(data)} rows, {round(size / 1024, 1)} KiB) -> {path}"
      )
      invisible(path)
    },

    #' @description Validate columns, types, and NA rates
    #' @param data Data frame
    #' @param schema Character vector of required columns (order matters for rbind)
    #' @param season_col Season column name
    #' @param max_na_rate Max allowed NA fraction per column (0-1)
    #' @param na_ok_cols Columns exempt from NA checks
    validate = function(data, schema, season_col = "Season",
                        max_na_rate = 0, na_ok_cols = character()) {
      if (!is.data.frame(data)) {
        stop("Expected a data.frame", call. = FALSE)
      }
      missing_cols <- setdiff(schema, names(data))
      if (length(missing_cols) > 0) {
        stop("Missing columns: ", paste(missing_cols, collapse = ", "), call. = FALSE)
      }

      extra <- setdiff(names(data), schema)
      if (length(extra) > 0) {
        logger::log_warn("Extra columns will be dropped for compatibility: {paste(extra, collapse = ', ')}")
      }

      check_cols <- setdiff(schema, na_ok_cols)
      na_rates <- vapply(check_cols, function(col) {
        mean(is.na(data[[col]]))
      }, numeric(1))
      bad <- names(na_rates)[na_rates > max_na_rate]
      if (length(bad) > 0) {
        detail <- paste(sprintf("%s=%.1f%%", bad, 100 * na_rates[bad]), collapse = ", ")
        stop("NA rate exceeds threshold (", max_na_rate, "): ", detail, call. = FALSE)
      }

      if (season_col %in% names(data) && any(is.na(data[[season_col]]))) {
        stop("Season column contains NA", call. = FALSE)
      }

      logger::log_info("Validation OK ({nrow(data)} rows, cols: {paste(schema, collapse = ', ')})")
      invisible(TRUE)
    },

    #' @description Align column order/types to an existing template
    #' @param new_data New rows
    #' @param template Existing dataset
    align_to = function(new_data, template) {
      cols <- names(template)
      missing <- setdiff(cols, names(new_data))
      if (length(missing) > 0) {
        stop("Cannot align; missing: ", paste(missing, collapse = ", "), call. = FALSE)
      }
      out <- new_data[, cols, drop = FALSE]
      for (col in cols) {
        target_class <- class(template[[col]])[1]
        if (target_class == "factor") {
          old_levels <- levels(template[[col]])
          vals <- as.character(out[[col]])
          out[[col]] <- factor(vals, levels = union(old_levels, unique(vals)))
        } else if (target_class == "numeric") {
          out[[col]] <- as.numeric(out[[col]])
        } else if (target_class == "integer") {
          out[[col]] <- as.integer(out[[col]])
        } else if (target_class == "character") {
          out[[col]] <- as.character(out[[col]])
        } else if (target_class == "Date") {
          out[[col]] <- as.Date(out[[col]])
        } else if (target_class == "POSIXct") {
          out[[col]] <- as.POSIXct(out[[col]])
        }
      }
      out
    }
  )
)
