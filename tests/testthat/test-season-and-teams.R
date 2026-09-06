test_that("SeasonRange finished seasons exclude in-progress", {
  epl <- SeasonRange$new(start_month = 8L, end_month = 5L, label = "end_year")
  expect_equal(epl$finished_season(as.Date("2026-09-06")), 2026L)
  expect_equal(epl$finished_season(as.Date("2026-03-01")), 2025L)
  expect_equal(epl$missing_seasons(2025L, through = epl$finished_season(as.Date("2026-09-06"))), 2026L)

  nba <- SeasonRange$new(start_month = 10L, end_month = 6L, label = "end_year")
  expect_equal(nba$finished_season(as.Date("2026-09-06")), 2026L)

  nfl <- SeasonRange$new(start_month = 9L, label = "start_year")
  expect_equal(nfl$finished_season(as.Date("2026-09-06")), 2025L)
  expect_equal(nfl$current_season(as.Date("2026-09-06")), 2026L)

  mlb <- SeasonRange$new(start_month = 3L, end_month = 10L, label = "calendar")
  expect_equal(mlb$finished_season(as.Date("2026-09-06")), 2025L)
})

test_that("normalize_epl_teams matches package conventions", {
  known <- c("Aston Villa", "Arsenal FC", "Leeds United", "Burnley FC", "Hull City")
  expect_equal(
    Cse270DataCollection:::normalize_epl_teams(
      c("Aston Villa FC", "Arsenal FC", "Leeds United FC", "Burnley FC", "Hull City AFC"),
      known
    ),
    c("Aston Villa", "Arsenal FC", "Leeds United", "Burnley FC", "Hull City")
  )
})
