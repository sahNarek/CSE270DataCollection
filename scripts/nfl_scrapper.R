library(SportsAnalytics270)
library(glue)
library(logger)
library(dplyr)
odds_url <- "http://www.aussportsbetting.com/data/"
weekdata_url <- "https://www.pro-football-reference.com/years/2024/games.htm"
# Download the odds data and use the csv before the playoffs line
data("nfl")
# Website to fetch data from: https://www.football-data.co.uk/downloadm.php
last_collected_season <- max(nfl$schedule_season)
current_season <- last_collected_season + 1
last_season_path <- glue(
  "./datasets/nfl/nfl_{current_season}.csv"
)
log_info(glue("Reading data from {last_season_path}"))
nfl_data <- read.csv(last_season_path, stringsAsFactors = FALSE, sep = ",", header=F)
nfl_data <- nfl_data[2:nrow(nfl_data), ]
colnames(nfl_data) <- nfl_data[1,]
nfl_data <- nfl_data[2:nrow(nfl_data), ]
nfl_colnames <- c('Week','Day','Date','Time','Winner/tie','At','Loser/tie','bosxcore','PtsW','PtsL','YdsW','TOW','YdsL','TOL')
colnames(nfl_data) <- make.names(nfl_colnames)

nfl_data <- nfl_data %>%
  mutate(team_home = ifelse(At == "@", Loser.tie, Winner.tie),
         team_away = ifelse(At == "@", Winner.tie, Loser.tie),
         score_away = as.numeric(ifelse(Winner.tie == team_away, PtsW, PtsL)),
         score_home = as.numeric(ifelse(Winner.tie == team_home, PtsW, PtsL)),
         schedule_date = as.Date(Date, format = "%Y-%m-%d"),
         result = ifelse(score_home > score_away, "H", ifelse(score_home < score_away, "A", "T")),
         spread = score_away - score_home,
         schedule_season = last_collected_season)

nfl_data <- nfl_data[,c("schedule_season", "Week","schedule_date","team_away", "score_away", "team_home",  "score_home",  "result", "spread")]

team_data <- nfl %>% filter(schedule_season == last_collected_season) %>%
  select(team_home, stadium, stadium_type, stadium_location) %>% 
  unique()

nfl_data <- nfl_data %>%
  left_join(team_data, by = c("team_home" = "team_home"))
save(updated_data, file = glue("./datasets/nfl/nfl_update.rda"))

# TODO: Fill in the odds for the last season as well

nfl_data <- nfl_data %>% 
  mutate(
    home_odds_open = NA,
    home_odds_close = NA,
    away_odds_open = NA,
    away_odds_close = NA,
  )
nfl_data <- nfl_data[,c("schedule_season", "Week","schedule_date","team_away", "score_away", "team_home",  "score_home", "stadium", "stadium_type", "stadium_location", "result", "spread", "home_odds_open", "home_odds_close","away_odds_open", "away_odds_close")]
colnames(nfl_data) <- colnames(nfl)

nfl <- rbind(nfl, nfl_data)
log_info(glue("Saving updated NFL data to nfl.rda"))
save(nfl, file = "./datasets/nfl/nfl.rda")
     