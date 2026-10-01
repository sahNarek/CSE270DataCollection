test_that("assemble_nba_conference_standings matches the course schema", {
  standings <- data.frame(
    team = c("Boston Celtics", "New York Knicks", "Oklahoma City Thunder"),
    wins = c(64L, 50L, 57L),
    losses = c(18L, 32L, 25L),
    win_loss_pct = c(0.780, 0.610, 0.695),
    gb = c("—", "14.0", "—"),
    conference = c("E", "E", "W"),
    stringsAsFactors = FALSE
  )
  totals <- data.frame(
    team = c("Boston Celtics*", "New York Knicks*", "Oklahoma City Thunder*"),
    pts = c("9887", "9249", "9847"),
    stringsAsFactors = FALSE
  )
  opponent <- data.frame(
    team = c("Boston Celtics*", "New York Knicks", "Oklahoma City Thunder*"),
    opp_pts = c("8957", "8873", "9239"),
    stringsAsFactors = FALSE
  )

  east <- Cse270DataCollection:::assemble_nba_conference_standings(
    standings, totals, opponent, "E", 2024
  )
  expect_equal(nrow(east), 2)
  expect_equal(
    names(east),
    c("Rank", "Team", "W", "L", "Pct", "GB", "Season", "PS", "PA")
  )
  expect_equal(east$Rank, 1:2)
  expect_equal(east$Team, c("Boston Celtics", "New York Knicks"))
  expect_equal(east$W, c(64L, 50L))
  expect_equal(east$PS, c(9887, 9249))
  expect_equal(east$PA, c(8957, 8873))
  expect_equal(east$GB, c("—", "14.0"))
  expect_equal(east$Season, c(2024, 2024))

  west <- Cse270DataCollection:::assemble_nba_conference_standings(
    standings, totals, opponent, "W", 2024
  )
  expect_equal(west$Team, "Oklahoma City Thunder")
  expect_equal(west$Rank, 1L)
  expect_equal(west$PA, 9239)
})

test_that("assemble_nba_conference_standings refuses missing point totals", {
  standings <- data.frame(
    team = "Boston Celtics",
    wins = 64L,
    losses = 18L,
    win_loss_pct = 0.780,
    gb = "—",
    conference = "E",
    stringsAsFactors = FALSE
  )
  totals <- data.frame(team = "Boston Celtics", pts = "9887", stringsAsFactors = FALSE)
  opponent <- data.frame(team = "New York Knicks", opp_pts = "8873", stringsAsFactors = FALSE)
  expect_error(
    Cse270DataCollection:::assemble_nba_conference_standings(
      standings, totals, opponent, "E", 2024
    ),
    "Missing point totals"
  )
})
