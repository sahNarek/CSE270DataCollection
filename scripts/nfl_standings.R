library(SportsAnalytics270)
library(glue)
library(logger)
library(rvest)
library(stringr)
library(reshape2)
library(rvest)
library(dplyr)

#TODO: Consider downloading csv files here
#TODO: Globally convert all scripts to use a range of seasons rather than one season
#TODO: Can use the year from current date to get the diff between the last season and the current season
data("nfl_st")
last_collected_season <- max(nfl_st$Season)
current_season <- last_collected_season + 1

source_url <- "https://www.pro-football-reference.com/years/"

current_season_url <- paste(source_url,current_season, "/index.htm", sep="")

parse_standings_data <- function(url, season, nfl_colnames){
  html <- read_html(url)
  tables <- html_table(html)
  # AFC = American Football Conference
  # NFC = National Football Conference
  afc_standings <- tables[[1]]
  afc_standings[,2:12] <- apply(afc_standings[,2:12], 2, as.numeric)
  for (i in 1:nrow(afc_standings)){
    afc_standings$Conf[i] <- ifelse(is.na(afc_standings$W[i]), afc_standings$Tm[i], afc_standings$Conf[i-1])
  }
  nfc_standings <- tables[[2]]
  nfc_standings[,2:12] <- apply(nfc_standings[,2:12], 2, as.numeric)
  for (i in 1:nrow(nfc_standings)){
    nfc_standings$Conf[i] <- ifelse(is.na(nfc_standings$W[i]), nfc_standings$Tm[i], nfc_standings$Conf[i-1])
  }
  conferences_combined <- rbind(afc_standings, nfc_standings)
  conferences_combined <- conferences_combined %>%
    mutate(
      T = 16 - W - L,
      Season = season,
      Tm = str_remove_all(Tm, pattern = "\\*"),
      Tm = str_remove_all(Tm, pattern = "\\+"),
      DSRS = as.numeric(DSRS),
    ) %>% 
    na.omit()
  variable_names <- colnames(conferences_combined)
  variable_names[variable_names == "W-L%"] <- "Wpct"
  colnames(conferences_combined) <- variable_names
  rownames(conferences_combined) <- NULL
  team_mapping <- c(
    "Washington Football Team" = "Washington Commanders",
    "Washington Redskins"      = "Washington Commanders",
    "Oakland Raiders"          = "Las Vegas Raiders"
  )
  conferences_combined$Tm <- recode(conferences_combined$Tm, !!!team_mapping)
  conf_div_seperated <- str_split(conferences_combined$Conf, pattern = " ", simplify = T)
  conferences_combined$Conf <- conf_div_seperated[,1]
  conferences_combined$Div <- conf_div_seperated[,2]
  conferences_combined <- conferences_combined[nfl_colnames]
  return (conferences_combined)
}

current_season_standings <- parse_standings_data(
  current_season_url, 
  current_season, 
  colnames(nfl_st)
)
nfl_st <- rbind(nfl_st, current_season_standings)
save(nfl_st, file = "./datasets/nfl/nfl_st.rda")
