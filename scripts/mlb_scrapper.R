library(SportsAnalytics270)
library(glue)
library(logger)
library(rvest)
library(stringr)
# Standings scrapper

# Standings URL:
# Download Teams.csv
# https://sabr.org/lahman-database/
# TODO: consider using the library seanlahman/baseballR

data("mlb_standings")
last_collected_season <- max(mlb_standings$Season)
current_season <- last_collected_season + 1

teams <- read.csv("./datasets/mlb/Teams.csv", stringsAsFactors = FALSE, sep = ",", header = TRUE)
teams <- teams[teams$yearID>1998,]

mlb_standings <- teams[,c("yearID", "lgID",  "divID", "name", "W","L", "G", "R", "RA", "Rank")]
colnames(mlb_standings) <- c("Season", "Lig",  "Div", "Team", "W","L", "G", "R", "RA", "Rank")
rownames(mlb_standings) <- NULL
save(mlb_standings, file = "./datasets/mlb/mlb_standings.rda")
