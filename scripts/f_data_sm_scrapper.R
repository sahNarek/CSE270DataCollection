library(SportsAnalytics270)
library(glue)
library(logger)
library(readxl)
library(stringr)
library(lubridate)
library(dplyr)
library(purrr)
library(plyr)
data("f_data_sm")
# Website to fetch data from: https://www.football-data.co.uk/downloadm.php
last_collected_season <- max(f_data_sm$SEASON)
current_season <- last_collected_season + 1
#TODO: add global path
#TODO: add automation to download this file
getwd()
current_season_file_path <- glue(
  "./datasets/f_data_sm/all-euro-data-{last_collected_season}-{current_season}.xlsx"
)
log_info(glue("Reading data from {current_season_file_path}"))
last_season_games <- current_season_file_path %>%
  excel_sheets() %>%
  set_names() %>%
  map(read_excel, path = current_season_file_path)
# At the end we get a list of dfs, where last_season_games[[1]] is the first sheet[[1]] is a df

games_df <- data.frame()
for (league_games in last_season_games) {
  games_df <- plyr::rbind.fill(games_df, league_games)  
}

leagues_used <- c("E0","SC0","D1","SP1","I1","F1",
                            "B1","N1","P1","T1","G1")

games_df <- games_df %>% 
  filter(Div %in% leagues_used)

columns_used <- c(
  "Div","Date","HomeTeam","AwayTeam",
  "FTHG","FTAG","FTR",
  "B365H","B365D","B365A"
)

games_df <- games_df[, columns_used]


replacements <- c(
  "E0" = "England",
  "D1" = "Germany",
  "SP1" = "Spain",
  "I1" = "Italy",
  "F1" = "France",
  "N1" = "Netherlands",
  "SC0" = "Scotland",
  "P1" = "Portugal",
  "T1" = "Turkey",
  "G1" = "Greece",
  "B1" = "Belgium"
)

games_df$Div <- str_replace_all(games_df$Div, pattern = replacements)
# Getting a map of country: league names to add to the dataframe
countries_leagues <- unique(f_data_sm %>% select(COUNTRY, LEAGUE))
games_df <- games_df %>%
  left_join(countries_leagues, by = c("Div" = "COUNTRY")) %>%
  mutate(
    Date = as.Date(Date, format = "%d/%m/%Y"),
    FTHG = as.numeric(FTHG),
    FTAG = as.numeric(FTAG),
    FTR = factor(FTR, levels = c("H", "D", "A"), labels = c("H", "D", "A")),
    FTSC = paste(FTHG, FTAG, sep = ":"),
    FTTG = FTHG + FTAG,
    B365H = as.numeric(B365H),
    B365D = as.numeric(B365D),
    B365A = as.numeric(B365A),
    SEASON = current_season
  )

games_df <- games_df %>%
  select(
    SEASON, Div, LEAGUE, Date, HomeTeam, AwayTeam,
    FTSC, FTR, FTHG, FTAG, FTTG, B365H, B365D, B365A
  )

colnames(games_df) <- colnames(f_data_sm)
# Save the new data frame
f_data_sm <- rbind(f_data_sm, games_df)
f_data_sm$FTR <- factor(f_data_sm$FTR, levels = c("H", "D", "A"), labels = c("H", "D", "A"))
# TODO: Check for NAs
save(f_data_sm, file = "./datasets/f_data_sm/f_data_sm.rda")
