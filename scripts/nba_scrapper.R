library(SportsAnalytics270)
library(glue)
library(logger)
library(rvest)
library(stringr)
library(nbastatR)
library(reshape)
library(reshape2)

data("nba_games")
last_collected_season <- max(as.numeric(nba_games$SEASON_ID))
current_season <- last_collected_season + 1

schedule <- seasons_schedule(seasons = (current_season))
ids <- schedule$idGame

last_season_games <- game_logs(seasons = (current_season),result_types = 'team')
columns <- c("yearSeason", "dateGame", "nameTeam", 'locationGame', 'slugTeam', "outcomeGame", 'ptsTeam', "idGame")
last_season_games <- last_season_games[, columns]
last_season_games <- as.data.frame(last_season_games)

# last_season_games <- last_season_games[, columns]
last_season_games <- reshape(last_season_games, timevar = "locationGame", idvar = "idGame", direction = "wide")
columns_after <- c("yearSeason.H", "dateGame.H", "slugTeam.H", "nameTeam.H", "ptsTeam.H", "slugTeam.A",
                   "nameTeam.A", "ptsTeam.A", "outcomeGame.H")
last_season_games <- last_season_games[, columns_after]
colnames(last_season_games) <- colnames(nba_games)
nba_games <- rbind(nba_games, last_season_games)
save(nba_games, file = "./datasets/nba/nba_games.rda")
