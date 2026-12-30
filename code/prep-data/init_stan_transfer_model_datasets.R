# PURPOSE: Initialize input datasets for Stan models

library(tidyverse)

# Load the model list data ------------------------------------------------

# The games dataset constructed for the baseline model 
bayes_state_space_data <- read_rds("data/stan_model/input/fbs_201425_state_space.rds")

# Create the team level transfer data -------------------------------------

games_data <- read_csv("data/games/fbs_201425_model_data.csv")

game_teams <- games_data |>
  dplyr::select(-c(season, week, game_id, is_home_field, 
                   score_diff, season_index)) |>
  colnames()

team_roster_summary <- read_csv("data/rosters/team_roster_summary_1325.csv")

# Which teams are not in the roster summary:
setdiff(game_teams, team_roster_summary$school)
# [1] "FCS"


# No longer needed to fix these! Convenient!
# # Manually fix these:
# team_roster_summary <- team_roster_summary |>
#   mutate(school = case_when(
#     school == "Appalachian State" ~ "App State",
#     school == "Louisiana Monroe" ~ "UL Monroe",
#     school == "Connecticut" ~ "UConn",
#     school == "UMass" ~ "Massachusetts",
#     school == "UT San Antonio" ~ "UTSA",
#     school == "Southern Mississippi" ~ "Southern Miss",
#     school == "Sam Houston State" ~ "Sam Houston",
#     .default = school
#   ))
#setdiff(game_teams, team_roster_summary$school)
# [1] "FCS"

# Now convert all FCS teams to simply FCS with the simplest thing to be an 
# average of the number of transfers (that way it tries to be representative
# of the average FCS team)

# Need the original data for this:
cfb_games <- read_csv("data/games/fbs_201425.csv")
fcs_teams <- unique(c(cfb_games |>
                        filter(away_division == "fcs") |>
                        pull(away_team) |>
                        unique(),
                      cfb_games |>
                        filter(home_division == "fcs") |>
                        pull(home_team) |>
                        unique()))

setdiff(fcs_teams, team_roster_summary$school)
# character(0)

# no longer needed to do this!
# # Manually fix these:
# team_roster_summary <- team_roster_summary |>
#   mutate(school = case_when(
#     school == "Presbyterian College" ~ "Presbyterian",
#     school == "Savannah State" ~ "Savannah St",
#     school == "Southeastern Louisiana" ~ "SE Louisiana",
#     school == "Albany" ~ "UAlbany",
#     school == "Prairie View" ~ "Prairie View A&M",
#     school == "St Francis (PA)" ~ "St. Francis (PA)",
#     # Had to check this one, no idea this existed
#     school == "Texas A&M-Commerce" ~ "East Texas A&M",
#     .default = school
#   ))
# setdiff(fcs_teams, team_roster_summary$school)
# # character(0)
# # Woo nice!

# Create the FCS team summary that is based on the averages
fcs_roster_summary <- team_roster_summary |>
  filter(school %in% fcs_teams) |>
  # Just so I don't need to add this later
  mutate(school = "FCS") |>
  group_by(school, season) |>
  summarize(roster_size = mean(roster_size, na.rm = TRUE),
            n_return = mean(n_return, na.rm = TRUE),
            n_transfer = mean(n_transfer, na.rm = TRUE),
            n_freshmen = mean(n_freshmen, na.rm = TRUE),
            .groups = "drop")
# Nice looking....

# Create the wide matrix version of this:
team_transfer_season <- team_roster_summary |>
  filter(school %in% game_teams) |>
  bind_rows(fcs_roster_summary) |>
  dplyr::select(school, season, n_transfer) |>
  pivot_wider(id_cols = c("season"),
              names_from = school,
              values_from = n_transfer,
              values_fill = 0) |>
  arrange(season)

# Make the matrix version of this:
transfer_matrix <- team_transfer_season |>
  # Drop the first row since starting with transfers going into 2015:
  filter(season > 2014) |>
  # Get the columns in the right order:
  dplyr::select(all_of(game_teams)) |>
  as.matrix()

# Add the transfer_matrix to the model data list:
transfer_state_space_data <- bayes_state_space_data
transfer_state_space_data$X_transfers <- transfer_matrix

# And an indicator vector denoting if the year falls in the NIL era:
transfer_state_space_data$X_nil_era <- team_transfer_season |>
  filter(season > 2014) |>
  mutate(is_nil_era = as.numeric(season >= 2021)) |>
  pull(is_nil_era)

# Save the input data:
write_rds(transfer_state_space_data, 
          file = "data/stan_model/input/fbs_transfer_201425.rds")


# Now create position level version ---------------------------------------

team_position_summary <- read_csv("data/rosters/team_position_summary_1325.csv")

# Which teams are not in the roster summary:
setdiff(game_teams, team_position_summary$school)
# [1] "FCS"

# Don't have to do this again!
# # Manually fix these:
# team_position_summary <- team_position_summary |>
#   mutate(school = case_when(
#     school == "Appalachian State" ~ "App State",
#     school == "Louisiana Monroe" ~ "UL Monroe",
#     school == "Connecticut" ~ "UConn",
#     school == "UMass" ~ "Massachusetts",
#     school == "UT San Antonio" ~ "UTSA",
#     school == "Southern Mississippi" ~ "Southern Miss",
#     school == "Sam Houston State" ~ "Sam Houston",
#     .default = school
#   ))
# setdiff(game_teams, team_position_summary$school)
# # [1] "FCS"

# Now convert all FCS teams to simply FCS with the simplest thing to be an 
# average of the number of transfers (that way it tries to be representative
# of the average FCS team)

setdiff(fcs_teams, team_position_summary$school)
# [1] character(0)
 
# Again - already fixed!
# # Manually fix these:
# team_position_summary <- team_position_summary |>
#   mutate(school = case_when(
#     school == "Presbyterian College" ~ "Presbyterian",
#     school == "Savannah State" ~ "Savannah St",
#     school == "Southeastern Louisiana" ~ "SE Louisiana",
#     school == "Albany" ~ "UAlbany",
#     school == "Prairie View" ~ "Prairie View A&M",
#     school == "St Francis (PA)" ~ "St. Francis (PA)",
#     # Had to check this one, no idea this existed
#     school == "Texas A&M-Commerce" ~ "East Texas A&M",
#     .default = school
#   ))
# setdiff(fcs_teams, team_position_summary$school)
# # character(0)
# # Woo nice!

# Create the FCS team summary that is based on the averages
fcs_position_summary <- team_position_summary |>
  filter(school %in% fcs_teams) |>
  # Just so I don't need to add this later
  mutate(school = "FCS") |>
  group_by(school, season, position_group) |>
  summarize(roster_size = mean(roster_size, na.rm = TRUE),
            n_return = mean(n_return, na.rm = TRUE),
            n_transfer = mean(n_transfer, na.rm = TRUE),
            n_freshmen = mean(n_freshmen, na.rm = TRUE),
            .groups = "drop")
# Nice looking....

# Create the wide matrix version of this for each position:
position_transfer_list <- 
  map(unique(team_position_summary$position_group),
      function(position_i) {
        position_transfer_season <- team_position_summary |>
          filter(school %in% game_teams,
                 position_group == position_i) |>
          bind_rows(filter(fcs_position_summary,
                           position_group == position_i)) |>
          dplyr::select(school, season, n_transfer) |>
          pivot_wider(id_cols = c("season"),
                      names_from = school,
                      values_from = n_transfer,
                      values_fill = 0) |>
          arrange(season)
        
        # Return the matrix version of this:
        position_transfer_season |>
          # Drop the first row since starting with transfers going into 2015:
          filter(season > 2014) |>
          # Get the columns in the right order:
          dplyr::select(all_of(game_teams)) |>
          as.matrix()
      })
names(position_transfer_list) <- unique(team_position_summary$position_group)

# Add the matrices to the new data list:
position_transfer_state_space_data <- transfer_state_space_data
position_transfer_state_space_data$X_qb <- position_transfer_list$QB
position_transfer_state_space_data$X_rb <- position_transfer_list$Backs
position_transfer_state_space_data$X_wr <- position_transfer_list$WR
position_transfer_state_space_data$X_te <- position_transfer_list$TE
position_transfer_state_space_data$X_ol <- position_transfer_list$OL
position_transfer_state_space_data$X_dl <- position_transfer_list$DL
position_transfer_state_space_data$X_db <- position_transfer_list$DB
position_transfer_state_space_data$X_lb <- position_transfer_list$LB
position_transfer_state_space_data$X_st <- position_transfer_list$ST

# Save the input data:
write_rds(position_transfer_state_space_data, 
          file = "data/stan_model/input/fbs_position_transfer_201425.rds")
