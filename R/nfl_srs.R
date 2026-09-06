#' Convert American moneyline odds to decimal
#' @param x Numeric American odds
#' @return Decimal odds
#' @keywords internal
american_to_decimal <- function(x) {
  x <- as.numeric(x)
  ifelse(
    is.na(x),
    NA_real_,
    ifelse(x > 0, 1 + x / 100, 1 + 100 / abs(x))
  )
}

#' Format decimal odds as character for SportsAnalytics270 nfl schema
#' @keywords internal
format_decimal_odds <- function(x, digits = 2L) {
  x <- as.numeric(x)
  ifelse(is.na(x), NA_character_, format(round(x, digits), nsmall = digits, trim = TRUE))
}

#' Compute NFL SRS / SoS / OSRS / DSRS from regular-season games
#'
#' Uses the PFR-style linear system for SRS and an iterative offense/defense
#' split for OSRS/DSRS. Values are rounded to 1 decimal to match package style.
#'
#' @param reg Data frame with home_team, away_team, home_score, away_score
#' @return Data frame keyed by team abbreviation
#' @keywords internal
compute_nfl_srs <- function(reg) {
  stopifnot(all(c("home_team", "away_team", "home_score", "away_score") %in% names(reg)))
  reg <- reg[!is.na(reg$home_score) & !is.na(reg$away_score), , drop = FALSE]
  teams <- sort(unique(c(reg$home_team, reg$away_team)))
  n <- length(teams)
  if (n < 2) {
    stop("Need at least 2 teams to compute SRS", call. = FALSE)
  }

  mov <- setNames(numeric(n), teams)
  pf <- setNames(numeric(n), teams)
  pa <- setNames(numeric(n), teams)
  games <- setNames(numeric(n), teams)

  for (i in seq_len(nrow(reg))) {
    h <- reg$home_team[[i]]
    a <- reg$away_team[[i]]
    hs <- as.numeric(reg$home_score[[i]])
    as_ <- as.numeric(reg$away_score[[i]])
    mov[[h]] <- mov[[h]] + (hs - as_)
    mov[[a]] <- mov[[a]] + (as_ - hs)
    pf[[h]] <- pf[[h]] + hs
    pf[[a]] <- pf[[a]] + as_
    pa[[h]] <- pa[[h]] + as_
    pa[[a]] <- pa[[a]] + hs
    games[[h]] <- games[[h]] + 1
    games[[a]] <- games[[a]] + 1
  }

  mov_avg <- mov / games
  pf_avg <- pf / games
  pa_avg <- pa / games
  league_ppg <- sum(pf) / sum(games)

  # SRS: R_i = MoV_i + mean(R_opponents)
  A <- diag(n)
  colnames(A) <- rownames(A) <- teams
  for (i in seq_len(nrow(reg))) {
    h <- reg$home_team[[i]]
    a <- reg$away_team[[i]]
    A[h, a] <- A[h, a] - 1 / games[[h]]
    A[a, h] <- A[a, h] - 1 / games[[a]]
  }
  A[n, ] <- 1
  b <- mov_avg
  b[[n]] <- 0
  srs <- as.numeric(solve(A, b))
  names(srs) <- teams
  sos <- srs - mov_avg

  # Offensive / defensive SRS via iteration (PFR-style)
  osrs <- pf_avg - league_ppg
  dsrs <- league_ppg - pa_avg
  # Build opponent lists
  opp_home <- split(reg$away_team, reg$home_team)
  opp_away <- split(reg$home_team, reg$away_team)

  for (iter in seq_len(50)) {
    osrs_new <- osrs
    dsrs_new <- dsrs
    for (t in teams) {
      opps <- c(opp_home[[t]], opp_away[[t]])
      opps <- opps[!is.na(opps)]
      if (length(opps) == 0) next
      osrs_new[[t]] <- (pf_avg[[t]] - league_ppg) + mean(dsrs[opps])
      dsrs_new[[t]] <- (league_ppg - pa_avg[[t]]) + mean(osrs[opps])
    }
    # Center components
    osrs_new <- osrs_new - mean(osrs_new)
    dsrs_new <- dsrs_new - mean(dsrs_new)
    if (max(abs(osrs_new - osrs), abs(dsrs_new - dsrs)) < 1e-8) {
      osrs <- osrs_new
      dsrs <- dsrs_new
      break
    }
    osrs <- osrs_new
    dsrs <- dsrs_new
  }

  # Rescale so OSRS + DSRS matches SRS (preserves ranking within components)
  comp <- osrs + dsrs
  # Avoid division by zero; align means
  shift <- mean(srs) - mean(comp)
  osrs <- osrs + shift / 2
  dsrs <- dsrs + shift / 2
  # Final tiny adjustment onto SRS
  residual <- srs - (osrs + dsrs)
  osrs <- osrs + residual / 2
  dsrs <- dsrs + residual / 2

  data.frame(
    abbr = teams,
    MoV = round(as.numeric(mov_avg), 1),
    SoS = round(as.numeric(sos), 1),
    SRS = round(as.numeric(srs), 1),
    OSRS = round(as.numeric(osrs), 1),
    DSRS = round(as.numeric(dsrs), 1),
    stringsAsFactors = FALSE
  )
}
