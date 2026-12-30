# PURPOSE: Gather roster data for every team during playoff era, recording
#          how many players are returning, transfers, or new

library(tidyverse)
library(cfbfastR)

# Load rosters going back to 2013 -----------------------------------------

cfb_rosters <- map_dfr(2013:2025,
                       function(year_i) {
                         load_cfb_rosters(year_i) |>
                           mutate(season = year_i)
                       })

# Save for access later:
write_csv(cfb_rosters,
          "data/rosters/cfb_rosters_1325.csv")

# Create a summary of each team's roster turnover -------------------------

# Load already saved roster information:
cfb_rosters <- read_csv("data/rosters/cfb_rosters_1325.csv")

# Create a new position grouping variable - since the number of positions is 
# fairly high (can see WRs dominate the number of transfers) - just using the 
# position groups from Wikipedia: https://en.wikipedia.org/wiki/American_football_positions
cfb_rosters <- cfb_rosters |>
  mutate(position_group = case_match(
    position,
    "QB" ~ "QB",
    "WR" ~ "WR",
    c("RB", "HB", "FB") ~ "Backs",
    "TE" ~ "TE",
    c("C", "G", "OG", "OT", "OL") ~ "OL",
    c("DT", "NT", "DE", "EDGE", "DL") ~ "DL",
    c("MLB", "ILB", "OLB", "LB") ~ "LB",
    c("DB", "CB", "S") ~ "DB",
    c("K", "P", "H", "LS", "PR", "PK", "KR") ~ "ST",
    .default = "Other"
  ))

unique_position_groups <- unique(cfb_rosters$position_group)

# First get the unique teams:
teams <- unique(cfb_rosters$team)

# Loop through each team accessing the necessary info:
team_roster_summary <-
  map_dfr(teams,
          function(team_i) {
            #browser()
            team_i_rosters <- cfb_rosters |>
              filter(team == team_i)
            other_rosters <- cfb_rosters |>
              filter(team != team_i)
            
            # Find the first and last season for the school:
            first_season = min(team_i_rosters$season)
            last_season = max(team_i_rosters$season)
            
            # Will only proceed to create the dataset summary if the first
            # and last season are NOT equal to each other:
            if (first_season != last_season) {
              
              team_summary <- 
                map_dfr((first_season + 1):last_season,
                        function(season_i) {
                          
                          # Set-up the rosters to compare
                          team_season_i_roster <- team_i_rosters |>
                            filter(season == season_i)
                          other_season_i_roster <- other_rosters |>
                            filter(season == season_i)
                          team_lag_season_roster <- team_i_rosters |>
                            filter(season == (season_i - 1))
                          other_lag_season_rosters <- other_rosters |>
                            filter(season == (season_i - 1))
                          
                          
                          # Find the returning players:
                          returning_players <- 
                            intersect(unique(team_lag_season_roster$athlete_id),
                                      unique(team_season_i_roster$athlete_id))
                          # Incoming transfers:
                          inc_transfer_players <- 
                            intersect(unique(other_lag_season_rosters$athlete_id),
                                      unique(team_season_i_roster$athlete_id))
                          # Departing transfers: 
                          dep_transfer_players <-
                            intersect(unique(team_lag_season_roster$athlete_id),
                                      unique(other_season_i_roster$athlete_id))
                      
                          
                          team_summary <- 
                            tibble(school = team_i,
                                   season = season_i,
                                   roster_size = nrow(team_season_i_roster),
                                   n_return = length(returning_players),
                                   n_transfer = length(inc_transfer_players),
                                   n_dep_transfer = length(dep_transfer_players)) |>
                            mutate(n_freshmen = roster_size - n_return - 
                                     n_transfer)

                        })
              
            } else {
              # Just return a dataset with NAs
              team_summary <- tibble(school = team_i,
                                     season = first_season,
                                     roster_size = nrow(team_i_rosters),
                                     n_return = NA,
                                     n_transfer = NA,
                                     n_dep_transfer = NA,
                                     n_freshmen = NA)
            }
            
            return(team_summary)
            
          })

write_csv(team_roster_summary,
          "data/rosters/team_roster_summary_1325.csv")

# Repeat for the different position groups --------------------------------

position_transfer_summary <- 
  map_dfr(unique_position_groups,
          function(position_i) {
            
            map_dfr(teams,
                    function(team_i) {
                      
                      team_i_rosters <- cfb_rosters |>
                        filter(team == team_i)
                      other_rosters <- cfb_rosters |>
                        filter(team != team_i)
                      
                      # Find the first and last season for the school:
                      first_season = min(team_i_rosters$season)
                      last_season = max(team_i_rosters$season)
                      
                      # Will only proceed to create the dataset summary if the first
                      # and last season are NOT equal to each other:
                      if (first_season != last_season) {
                        
                        team_summary <- 
                          map_dfr((first_season + 1):last_season,
                                  function(season_i) {
                                    
                                    # Set-up the position rosters to compare
                                    team_season_i_roster <- team_i_rosters |>
                                      filter(season == season_i,
                                             position_group == position_i)
                                    other_season_i_roster <- other_rosters |>
                                      filter(season == season_i,
                                             position_group == position_i)
                                    team_lag_season_roster <- team_i_rosters |>
                                      filter(season == (season_i - 1),
                                             position_group == position_i)
                                    other_lag_season_rosters <- other_rosters |>
                                      filter(season == (season_i - 1),
                                             position_group == position_i)
                                    
                                    
                                    # Find the returning players:
                                    returning_players <- 
                                      intersect(unique(team_lag_season_roster$athlete_id),
                                                unique(team_season_i_roster$athlete_id))
                                    # Incoming transfers:
                                    inc_transfer_players <- 
                                      intersect(unique(other_lag_season_rosters$athlete_id),
                                                unique(team_season_i_roster$athlete_id))
                                    # Departing transfers: 
                                    dep_transfer_players <-
                                      intersect(unique(team_lag_season_roster$athlete_id),
                                                unique(other_season_i_roster$athlete_id))
                                    
                                    
                                    team_summary <- 
                                      tibble(school = team_i,
                                             season = season_i,
                                             roster_size = nrow(team_season_i_roster),
                                             n_return = length(returning_players),
                                             n_transfer = length(inc_transfer_players),
                                             n_dep_transfer = length(dep_transfer_players)) |>
                                      mutate(n_freshmen = roster_size - n_return - 
                                               n_transfer)
                                    
                                  })
                        
                      } else {
                        # Just return a dataset with NAs
                        team_summary <- tibble(school = team_i,
                                               season = first_season,
                                               roster_size = nrow(team_i_rosters),
                                               n_return = NA,
                                               n_transfer = NA,
                                               n_dep_transfer = NA,
                                               n_freshmen = NA)
                      }
                      
                      
                      return(mutate(team_summary, position_group = position_i))
                      
                    })
          })

sum(team_roster_summary$n_transfer, na.rm = TRUE)
# [1] 14030
sum(position_transfer_summary$n_transfer, na.rm = TRUE)
# [1] 14030
# BOOM - they match

position_transfer_summary |>
  group_by(position_group) |>
  summarize(n_transfers = sum(n_transfer, na.rm = TRUE)) |>
  arrange(desc(n_transfers))
# # A tibble: 10 × 2
#     position_group n_transfers
#     <chr>                <int>
# 1 DB                    2813
# 2 WR                    2270
# 3 DL                    2032
# 4 LB                    1467
# 5 OL                    1375
# 6 QB                    1155
# 7 Backs                 1140
# 8 ST                     914
# 9 TE                     787
# 10 Other                   77

# Save this dataset:
write_csv(position_transfer_summary,
          "data/rosters/team_position_summary_1325.csv")

