#' Browser-like User-Agent for HTTP downloads
#' @keywords internal
default_user_agent <- function() {
  "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/128.0.0.0 Safari/537.36"
}

#' Download a binary URL to disk with progress logs
#'
#' @param url Source URL
#' @param dest Destination path
#' @param timeout Seconds
#' @return TRUE on success, FALSE otherwise
#' @keywords internal
download_binary <- function(url, dest, timeout = 60) {
  logger::log_info("Downloading: {url}")
  logger::log_info("Destination: {dest}")
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)

  req <- httr2::request(url) |>
    httr2::req_user_agent(default_user_agent()) |>
    httr2::req_headers(Accept = "*/*") |>
    httr2::req_timeout(timeout) |>
    httr2::req_error(is_error = function(resp) FALSE)

  resp <- tryCatch(
    httr2::req_perform(req, path = dest),
    error = function(e) {
      logger::log_warn("Download error for {url}: {conditionMessage(e)}")
      NULL
    }
  )
  if (is.null(resp)) {
    return(FALSE)
  }

  status <- httr2::resp_status(resp)
  size <- if (file.exists(dest)) file.info(dest)$size else 0
  logger::log_info("HTTP {status}; bytes written={size}")

  if (status >= 400 || is.na(size) || size < 1000) {
    if (file.exists(dest) && size < 1000) {
      unlink(dest)
    }
    logger::log_warn("Download failed or file too small for {url}")
    return(FALSE)
  }

  # Reject HTML challenge pages saved as the destination (xlsx is a ZIP: starts with PK)
  con <- file(dest, "rb")
  on.exit(close(con), add = TRUE)
  head_bytes <- readBin(con, what = "raw", n = 8)
  is_zip <- length(head_bytes) >= 2 && identical(head_bytes[1:2], charToRaw("PK"))
  is_html <- FALSE
  if (!is_zip) {
    head_txt <- tryCatch(
      rawToChar(head_bytes[head_bytes != as.raw(0)], multiple = FALSE),
      error = function(e) ""
    )
    is_html <- grepl("<!DOCTYPE|<html", head_txt, ignore.case = TRUE)
  }
  if (is_html || (!is_zip && grepl("\\.xlsx$", dest, ignore.case = TRUE))) {
    logger::log_warn("Download is not a valid Excel/ZIP payload; discarding {dest}")
    unlink(dest)
    return(FALSE)
  }

  logger::log_info("Download OK: {dest} ({round(size / 1024, 1)} KiB)")
  TRUE
}

#' Resolve latest Wayback snapshot URL for a live URL
#' @keywords internal
wayback_latest_url <- function(live_url) {
  bare <- sub("^https?://", "", live_url)
  # Prefer newest snapshot
  cdx <- paste0(
    "https://web.archive.org/cdx/search/cdx?url=",
    utils::URLencode(bare, reserved = TRUE),
    "&output=json&fl=timestamp,statuscode,original&filter=statuscode:200&limit=50"
  )
  logger::log_info("Querying Wayback CDX: {cdx}")
  snaps <- tryCatch(
    {
      raw <- jsonlite::fromJSON(cdx)
      if (is.null(dim(raw)) || nrow(raw) < 2) {
        return(NULL)
      }
      data.frame(
        timestamp = raw[-1, 1],
        status = raw[-1, 2],
        original = raw[-1, 3],
        stringsAsFactors = FALSE
      )
    },
    error = function(e) {
      logger::log_warn("Wayback CDX failed: {conditionMessage(e)}")
      NULL
    }
  )
  if (is.null(snaps) || nrow(snaps) == 0) {
    # Retry without scheme-sensitive host variants
    alt <- paste0(
      "https://web.archive.org/cdx/search/cdx?url=",
      utils::URLencode(paste0("*.aussportsbetting.com/historical_data/nfl.xlsx"), reserved = TRUE),
      "&output=json&fl=timestamp,statuscode,original&filter=statuscode:200&limit=50"
    )
    logger::log_info("Retrying Wayback wildcard CDX: {alt}")
    snaps <- tryCatch(
      {
        raw <- jsonlite::fromJSON(alt)
        if (is.null(dim(raw)) || nrow(raw) < 2) {
          return(NULL)
        }
        data.frame(
          timestamp = raw[-1, 1],
          status = raw[-1, 2],
          original = raw[-1, 3],
          stringsAsFactors = FALSE
        )
      },
      error = function(e) NULL
    )
  }
  if (is.null(snaps) || nrow(snaps) == 0) {
    logger::log_warn("No Wayback snapshots found for {live_url}")
    return(NULL)
  }
  # Pick newest timestamp
  ord <- order(snaps$timestamp, decreasing = TRUE)
  ts <- snaps$timestamp[[ord[[1]]]]
  orig <- snaps$original[[ord[[1]]]]
  # Normalize to https id_ URL
  if (!grepl("^https?://", orig)) {
    orig <- paste0("https://", orig)
  }
  wb <- paste0("https://web.archive.org/web/", ts, "id_/", orig)
  logger::log_info("Selected newest Wayback snapshot {ts} ({nrow(snaps)} candidates)")
  wb
}

#' Download AusSportsBetting NFL odds workbook
#'
#' Tries live download first; on Cloudflare/block falls back to the latest
#' Internet Archive snapshot. Writes to `datasets/nfl/nfl.xlsx` by default.
#'
#' @param dest Destination path (relative to project root or absolute)
#' @param force Re-download even if dest exists
#' @param live_url Primary download URL
#' @return Path to the workbook on success; NULL on failure
#' @export
download_nfl_odds_xlsx <- function(dest = NULL,
                                   force = FALSE,
                                   live_url = NULL) {
  cfg <- tryCatch(load_app_config()$nfl, error = function(e) list())
  dest <- dest %||% (cfg$odds_xlsx %||% "datasets/nfl/nfl.xlsx")
  live_url <- live_url %||%
    (cfg$odds_xlsx_url %||% "https://www.aussportsbetting.com/historical_data/nfl.xlsx")

  if (!grepl("^(/|[A-Za-z]:)", dest)) {
    dest <- file.path(project_root(), dest)
  }

  logger::log_info("=== NFL odds workbook refresh ===")
  logger::log_info("Target path: {dest}")
  logger::log_info("Live URL: {live_url}")

  if (file.exists(dest) && !isTRUE(force)) {
    info <- file.info(dest)
    logger::log_info(
      "Existing workbook found ({round(info$size / 1024, 1)} KiB, mtime={info$mtime}); attempting refresh"
    )
  }

  tmp <- tempfile(fileext = ".xlsx")
  on.exit({
    if (file.exists(tmp)) unlink(tmp)
  }, add = TRUE)

  ok <- download_binary(live_url, tmp)
  source_used <- "live"

  if (!ok) {
    logger::log_warn("Live AusSportsBetting download blocked or failed; trying Wayback")
    wb <- wayback_latest_url(live_url)
    if (!is.null(wb)) {
      ok <- download_binary(wb, tmp)
      source_used <- "wayback"
    }
  }

  if (!ok) {
    if (file.exists(dest)) {
      logger::log_warn("Could not refresh odds workbook; keeping existing file at {dest}")
      return(dest)
    }
    logger::log_error("Failed to download NFL odds workbook and no local file exists")
    return(NULL)
  }

  # Validate it's a readable Excel workbook when readxl is available
  if (requireNamespace("readxl", quietly = TRUE)) {
    sheets <- tryCatch(readxl::excel_sheets(tmp), error = function(e) NULL)
    if (is.null(sheets) || !"Data" %in% sheets) {
      logger::log_error("Downloaded file is not a valid AusSportsBetting workbook (missing Data sheet)")
      return(if (file.exists(dest)) dest else NULL)
    }
    npreview <- tryCatch(
      nrow(readxl::read_excel(tmp, sheet = "Data")),
      error = function(e) NA_integer_
    )
    logger::log_info("Workbook sheets: {paste(sheets, collapse = ', ')}; Data rows={npreview}")
  }

  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  file.copy(tmp, dest, overwrite = TRUE)
  logger::log_info("Saved NFL odds workbook via {source_used} -> {dest}")
  dest
}
