#' Download a football-data.co.uk league CSV (live, then Wayback, then local)
#'
#' @param league_code e.g. "E0"
#' @param season End-year season (e.g. 2026 for 2025-26)
#' @param data_raw_dir Local fallback directory
#' @return data.frame or NULL
#' @keywords internal
fetch_football_data_csv <- function(league_code, season, data_raw_dir = NULL) {
  season <- as.integer(season)
  yy1 <- sprintf("%02d", (season - 1L) %% 100L)
  yy2 <- sprintf("%02d", season %% 100L)
  season_code <- paste0(yy1, yy2)
  rel_path <- paste0("mmz4281/", season_code, "/", league_code, ".csv")
  live_url <- paste0("https://www.football-data.co.uk/", rel_path)

  read_csv_url <- function(url) {
    req <- httr2::request(url) |>
      httr2::req_user_agent(
        "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/128.0.0.0 Safari/537.36"
      ) |>
      httr2::req_headers(
        Accept = "text/csv,text/plain,*/*",
        Referer = "https://www.football-data.co.uk/downloadm.php"
      ) |>
      httr2::req_timeout(30) |>
      httr2::req_error(is_error = function(resp) FALSE)
    resp <- httr2::req_perform(req)
    if (httr2::resp_status(resp) >= 400) {
      return(NULL)
    }
    txt <- httr2::resp_body_string(resp)
    if (!grepl("^Div,", txt) && !grepl("HomeTeam", txt)) {
      return(NULL)
    }
    utils::read.csv(text = txt, stringsAsFactors = FALSE, check.names = FALSE)
  }

  logger::log_info("Trying live football-data: {live_url}")
  df <- tryCatch(read_csv_url(live_url), error = function(e) NULL)
  if (!is.null(df) && nrow(df) > 0) {
    logger::log_info("Loaded {league_code} from live football-data ({nrow(df)} rows)")
    return(df)
  }

  # Wayback CDX -> latest 200 snapshot
  cdx <- paste0(
    "https://web.archive.org/cdx/search/cdx?url=www.football-data.co.uk/",
    rel_path,
    "&output=json&fl=timestamp,statuscode&filter=statuscode:200&limit=5"
  )
  logger::log_info("Trying Wayback CDX for {league_code}")
  snaps <- tryCatch(
    {
      raw <- jsonlite::fromJSON(cdx)
      if (is.null(dim(raw)) || nrow(raw) < 2) {
        NULL
      } else {
        # first row is header
        data.frame(timestamp = raw[-1, 1], status = raw[-1, 2], stringsAsFactors = FALSE)
      }
    },
    error = function(e) NULL
  )
  if (!is.null(snaps) && nrow(snaps) > 0) {
    ts <- snaps$timestamp[[nrow(snaps)]]
    wb_url <- paste0("https://web.archive.org/web/", ts, "id_/", live_url)
    logger::log_info("Trying Wayback snapshot {ts} for {league_code}")
    df <- tryCatch(read_csv_url(wb_url), error = function(e) NULL)
    if (!is.null(df) && nrow(df) > 0) {
      logger::log_info("Loaded {league_code} from Wayback ({nrow(df)} rows)")
      return(df)
    }
  }

  if (!is.null(data_raw_dir)) {
    local_path <- file.path(data_raw_dir, season_code, paste0(league_code, ".csv"))
    if (file.exists(local_path)) {
      logger::log_info("Loading local football-data file {local_path}")
      return(utils::read.csv(local_path, stringsAsFactors = FALSE, check.names = FALSE))
    }
  }

  logger::log_warn("No football-data CSV available for {league_code} season {season}")
  NULL
}
