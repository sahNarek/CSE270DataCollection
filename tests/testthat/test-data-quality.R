test_that("na_report counts NAs and blank strings", {
  df <- data.frame(
    a = c(1, NA, 3),
    b = c("x", "", "z"),
    stringsAsFactors = FALSE
  )
  rep <- na_report(df)
  expect_equal(rep$n_na[rep$column == "a"], 1)
  expect_equal(rep$n_na[rep$column == "b"], 1)
  expect_equal(rep$n[1], 3)
})

test_that("assess_data_quality flags introduced required NAs", {
  baseline <- data.frame(Season = 2024, x = 1, y = 2)
  staged <- rbind(
    baseline,
    data.frame(Season = 2025, x = NA_real_, y = 3)
  )
  bad <- assess_data_quality(staged, baseline, "Season", allowed_na_new = character())
  expect_false(bad$ok)
  expect_true(any(grepl("required column 'x'", bad$problems)))
  expect_equal(bad$new_seasons, 2025)
  expect_equal(bad$introduced$n_na[bad$introduced$column == "x"], 1)

  good <- assess_data_quality(staged, baseline, "Season", allowed_na_new = "x")
  expect_true(good$ok)
})

test_that("assess_data_quality detects historical NA inflation", {
  baseline <- data.frame(Season = c(2023, 2024), x = c(1, 2))
  staged <- data.frame(Season = c(2023, 2024, 2025), x = c(NA, 2, 3))
  res <- assess_data_quality(staged, baseline, "Season")
  expect_false(res$ok)
  expect_true(any(grepl("historical NA count increased", res$problems)))
  expect_equal(res$hist_inflation$delta[res$hist_inflation$column == "x"], 1)
})

test_that("staged datasets pass quality gates vs SportsAnalytics270", {
  skip_if_not_installed("SportsAnalytics270")

  names_to_check <- c(
    "epl", "nfl", "nfl_st", "nba_games", "nba_east", "nba_west",
    "mlb_standings", "f_data_sm"
  )
  store <- DatasetStore$new()

  for (nm in names_to_check) {
    path <- store$path_for(nm)
    if (!file.exists(path)) {
      skip(paste("staged dataset missing:", path))
    }

    res <- check_dataset_quality(nm, store = store)
    expect_true(
      res$ok,
      info = paste0(nm, " quality problems:\n- ", paste(res$problems, collapse = "\n- "))
    )

    # New seasons should be reported when staged is ahead of package
    expect_true(is.numeric(res$new_seasons) || length(res$new_seasons) == 0)

    # Overall report always present
    expect_true(nrow(res$overall) >= 1)

    # If there are introduced NAs, they must be in allowed columns only
    if (nrow(res$introduced) > 0) {
      cfg <- load_app_config()
      allowed <- unlist(cfg$quality[[nm]]$allowed_na_new, use.names = FALSE) %||% character()
      unexpected <- setdiff(res$introduced$column, allowed)
      expect_equal(unexpected, character(), info = paste(nm, "unexpected introduced NA cols"))
    }
  }
})
