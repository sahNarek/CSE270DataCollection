make_tm_con <- function() {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  DBI::dbWriteTable(
    con,
    "appearances",
    data.frame(
      player_id = c(1L, 1L, 2L),
      player_name = c("A", "A", "B"),
      player_club_id = c(10L, 10L, 20L),
      game_id = c(100L, 101L, 100L),
      goals = c(1L, 0L, 0L),
      assists = c(0L, 1L, 0L),
      minutes_played = c(90L, 90L, 45L),
      competition_id = c("GB1", "GB1", "GB1"),
      stringsAsFactors = FALSE
    )
  )
  DBI::dbWriteTable(
    con,
    "games",
    data.frame(
      game_id = c(100L, 101L),
      season = c(2012L, 2012L),
      competition_id = c("GB1", "GB1"),
      stringsAsFactors = FALSE
    )
  )
  DBI::dbWriteTable(
    con,
    "club_games",
    data.frame(
      game_id = c(100L, 100L, 101L, 101L),
      club_id = c(10L, 20L, 10L, 30L),
      is_win = c(TRUE, FALSE, FALSE, FALSE),
      own_goals = c(2L, 1L, 1L, 1L),
      opponent_goals = c(1L, 2L, 1L, 1L),
      stringsAsFactors = FALSE
    )
  )
  DBI::dbWriteTable(
    con,
    "players",
    data.frame(
      name = c("A", "B", "C"),
      height_in_cm = c(180, 175, NA_real_),
      stringsAsFactors = FALSE
    )
  )
  con
}

test_that("GoatFootballScraper builds PPG as 3/1/0 from club_games", {
  con <- make_tm_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  store <- DatasetStore$new(
    data_dir = tempfile("goat-store-"),
    package_name = "PackageThatDoesNotExist"
  )
  scraper <- GoatFootballScraper$new(store = store, con = con)
  out <- scraper$fetch(2012L)
  a <- out[out$PlayerName == "A", ]
  expect_equal(a$Appearances, 2L)
  expect_equal(a$MinutesPlayed, 180)
  expect_equal(a$Goals, 1L)
  expect_equal(a$Assists, 1L)
  expect_equal(a$GamesWon, 1L)
  expect_equal(a$PPG, 2)
  b <- out[out$PlayerName == "B", ]
  expect_equal(b$Appearances, 1L)
  expect_equal(b$GamesWon, 0L)
  expect_equal(b$PPG, 0)
})

test_that("GoatFootballScraper$run starts from empty and writes seasons", {
  con <- make_tm_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  store <- DatasetStore$new(
    data_dir = tempfile("goat-store-"),
    package_name = "PackageThatDoesNotExist"
  )
  scraper <- GoatFootballScraper$new(store = store, con = con)
  updated <- scraper$run(seasons = 2012L, save = TRUE, prefer_local = TRUE)
  expect_equal(nrow(updated), 2)
  loaded <- store$load("tm_player_seasons", prefer_local = TRUE)
  expect_equal(nrow(loaded), 2)

  career <- aggregate_goat_football_career(loaded)
  a <- career[career$PlayerName == "A", ]
  expect_equal(a$GoalContributions, 2)
  expect_equal(a$GCPer90, 2 / (180 / 90))
})

test_that("GoatHeightsScraper drops missing heights", {
  con <- make_tm_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  store <- DatasetStore$new(
    data_dir = tempfile("goat-store-"),
    package_name = "PackageThatDoesNotExist"
  )
  heights <- GoatHeightsScraper$new(store = store, con = con)$run(save = FALSE)
  expect_equal(sort(heights$player), c("A", "B"))
  expect_true(all(heights$height > 0))
})

test_that("concentration and greatness weights are defined for a tail", {
  x <- c(50, 10, 10, 10, 10, 10)
  conc <- concentration(x)
  expect_equal(unname(conc[["c5"]]), 100 * 90 / 100)
  expect_equal(unname(conc[["hhi"]]), (0.5)^2 + 5 * (0.1)^2)

  df <- data.frame(
    MinutesPlayed = c(100, 200, 300, 400, 500, 600),
    Goals = x,
    stringsAsFactors = FALSE
  )
  scored <- add_greatness(df, "Goals")
  expect_true("greatness_score" %in% names(scored))
  expect_equal(which.max(scored$greatness_score), which.max(x))
})
