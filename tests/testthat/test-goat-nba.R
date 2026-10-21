test_that("add_nba_efficiency matches the lecture EFF formula", {
  df <- data.frame(
    Player = "LeBron James*",
    PTS = 2000,
    AST = 500,
    STL = 100,
    BLK = 50,
    FGA = 1500,
    FG = 800,
    FTA = 400,
    FT = 300,
    TOV = 200,
    stringsAsFactors = FALSE
  )
  out <- add_nba_efficiency(df)
  expect_equal(out$Player, "LeBron James")
  expect_equal(out$MFG, 700)
  expect_equal(out$MFT, 100)
  expect_equal(out$EFF, 2000 + 500 + 100 + 50 - 700 - 100 - 200)
})

test_that("GoatNbaPlayerScraper empty_frame matches schema", {
  scraper <- GoatNbaPlayerScraper$new(
    store = DatasetStore$new(
      data_dir = tempfile("nba-goat-"),
      package_name = "PackageThatDoesNotExist"
    )
  )
  empty <- scraper$empty_frame()
  expect_equal(names(empty), Cse270DataCollection:::goat_nba_schema())
  expect_equal(nrow(empty), 0)
})
