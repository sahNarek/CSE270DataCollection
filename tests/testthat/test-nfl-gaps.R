test_that("american_to_decimal converts moneylines", {
  expect_equal(Cse270DataCollection:::american_to_decimal(100), 2)
  expect_equal(Cse270DataCollection:::american_to_decimal(-200), 1.5)
  expect_true(is.na(Cse270DataCollection:::american_to_decimal(NA)))
})

test_that("compute_nfl_srs correlates with package 2024 when nflreadr available", {
  skip_if_not_installed("nflreadr")
  skip_if_not_installed("SportsAnalytics270")

  sched <- as.data.frame(nflreadr::load_schedules(2024))
  reg <- sched[sched$game_type == "REG" & !is.na(sched$home_score), ]
  ratings <- Cse270DataCollection:::compute_nfl_srs(reg)
  teams <- nflreadr::load_teams()
  ratings$Tm <- teams$team_name[match(ratings$abbr, teams$team_abbr)]

  env <- new.env(parent = emptyenv())
  utils::data("nfl_st", package = "SportsAnalytics270", envir = env)
  pkg <- env$nfl_st
  pkg <- pkg[pkg$Season == 2024, c("Tm", "SRS", "SoS", "MoV")]
  m <- merge(ratings, pkg, by = "Tm", suffixes = c("_c", "_p"))
  expect_gt(cor(m$SRS_c, m$SRS_p, use = "complete.obs"), 0.99)
  expect_gt(cor(m$SoS_c, m$SoS_p, use = "complete.obs"), 0.95)
  expect_equal(m$OSRS + m$DSRS, m$SRS_c, tolerance = 0.05)
})
