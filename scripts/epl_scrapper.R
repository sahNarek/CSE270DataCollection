library(SportsAnalytics270)
library(glue)
library(logger)
library(rvest)
library(stringr)


data("epl")
last_collected_season <- max(epl$Season)
current_season <- last_collected_season + 1
current_season_link <- glue("http://www.worldfootball.net/schedule/eng-premier-league-{last_collected_season}-{current_season}-spieltag/")

#TODO: Research R folder structures
#TODO: Improve logging
#TODO: Store logs in a debug.log file
#TODO: Add coloring for the logs
#TODO: Configure logging in one place
#TODO: Add environmental variables
#TODO: Add pre requesites download script or automation for the package
base_url <- "http://www.worldfootball.net/schedule/eng-premier-league-"

collect_games_data <- function(base_url, seasons, rounds = 38){
  # 38 rounds, getting the link for each round
  for (season in seasons){
    season_url <- paste0(base_url, season - 1, "-", season, "-spieltag/")
    log_info(glue("Fetching data for season {season} from {season_url}"))
    links <- paste(season_url, 1:rounds, sep="")
    season_games <- c()
    season_scoresheets <- c()
    game_round <- 1
    for (link in links){
      log_info(glue("Fetching data from {link}"))
      url <- read_html(link)
      round_games <- html_table(url)[[2]][,-c(1,2,4,7)]
      round_games$Round <- game_round
      game_round <- game_round + 1
      season_games <- rbind(season_games, round_games)
    }
    game_results <- str_split_fixed(season_games$X6, pattern=":",n=4)
    full_time_results <- str_split_fixed(game_results[,2], pattern="[(]",n=2)
    scores<-data.frame(HG=as.numeric(game_results[,1]), AG=as.numeric(full_time_results[,1]))
    scoresheets <- season_games[,c(1,2,4)]
    colnames(scoresheets)[1:2] <- c("Home", "Away")
    scoresheets$Season <- season
    scoresheets <- data.frame(scoresheets, scores)
    scoresheets <- scoresheets[,c("Home","Away","HG","AG", "Round","Season")]
    season_scoresheets <- rbind(season_scoresheets, scoresheets)
  }
  return(season_scoresheets)
}

games_data <- collect_games_data(base_url, seasons = current_season)
epl <- rbind(epl, games_data)
# TODO: use dynamic paths
save(epl, file = "datasets/epl/epl.rda")
