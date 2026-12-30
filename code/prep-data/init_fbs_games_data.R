# PURPOSE: Initialize the data for reading in the college football game scores

library(tidyverse)
library(cfbfastR)

# Load game outcome data --------------------------------------------------

# Gather game data going back to 2014 (first year of playoff)
cfb_games <- 
  map_dfr(2014:2025,
          function(year) {
            
            cfbd_game_info(year, season_type = "both") |>
              dplyr::select(season, game_id, season_type, week, 
                            # Keep some additional context that may be useful
                            neutral_site, conference_game, 
                            home_team, home_conference, home_division,
                            away_team, away_conference, away_division,
                            home_points, away_points) |>
              filter(home_division == "fbs" | away_division == "fbs") |>
              mutate(game_outcome = case_when(
                home_points > away_points ~ 1,
                home_points == away_points ~ 0.5,
                .default = 0),
                # score diff wrt home team
                score_diff = home_points - away_points)
          }) |>
  # Remove any games with missing score info:
  filter(!is.na(score_diff))

# Save this dataset:
write_csv(cfb_games, "data/games/fbs_201425.csv")

# Inspect FCS games -------------------------------------------------------

# Just glanced at the the conferences and it doesn't look like the names change
# at all - which makes this easy to work with (eg Pac 12 is still labeled that
# in despite the drop in teams)

# How to handle FCS though? Lump them all together? 
table(cfb_games$home_division)
# fbs  fcs 
# 10370     3 
# ie when they play, it's mostly at home for FBS
table(cfb_games$away_division)
# fbs  fcs 
# 9088 1285 
# Ah - thats a decent amount of FCS teams...

# View the score differential by the away team division:
cfb_games |>
  ggplot(aes(x = score_diff, color = away_division)) +
  geom_density(fill = NA) +
  ggthemes::scale_color_colorblind() +
  theme_light()
# Okay - so there is a big shift here, meaning on average FBS teams dominate
# FCS teams...

# How many unique FCS teams are in the data?
cfb_games |>
  filter(away_division == "fcs") |>
  pull(away_team) |>
  unique() |>
  length()
# [1] 117
# okay so there is repetition here...

# Find these FCS schools and see how many games they have each year...
fcs_teams <- unique(c(cfb_games |>
                        filter(away_division == "fcs") |>
                        pull(away_team) |>
                        unique(),
                      cfb_games |>
                        filter(home_division == "fcs") |>
                        pull(home_team) |>
                        unique()))

# Get the team counts in each year...
fcs_game_counts <- map_dfr(fcs_teams,
                           function(team_i) {
                             cfb_games |>
                               # Need to make sure the division is FCS since
                               # some schools/conferences changed
                               # (eg Jacksonville State is now FBS)
                               filter((away_team == team_i &
                                         away_division == "fcs") |
                                        (home_team == team_i &
                                           home_division == "fcs")) |>
                               mutate(fcs_team = team_i) |>
                               group_by(fcs_team, season) |>
                               summarize(n_games = length(unique(game_id)),
                                         .groups = "drop")
                           })
fcs_game_counts |>
  ggplot(aes(x = n_games)) +
  geom_histogram(binwidth = 1) +
  facet_wrap(~season, ncol = 4) +
  theme_light()
# Okay so the most only have 1 game a year... good motivation for just 
# collapsing FCS together (only odd year is 2020 due to COVID)


# Create the target version of data to use --------------------------------

target_cfb_games <- cfb_games |>
  # Only focus on regular season games, drop bowls and playoffs due to players
  # deciding to not play... could decide to use playoffs but that is still
  # potentially problematic...
  filter(season_type == "regular") |>
  # Create new team columns such that if the school is FCS then it is replaced 
  # with the FCS label:
  mutate(clean_home_team = ifelse(home_division == "fcs", "FCS", home_team),
         clean_away_team = ifelse(away_division == "fcs", "FCS", away_team),
         # Create a home field indicator
         is_home_field = as.numeric(!neutral_site)) |>
  dplyr::select(-home_team, -away_team) |>
  rename(home_team = clean_home_team,
         away_team = clean_away_team)

# Create data for initial state-space model -------------------------------

# First just get the context:
games_context <- target_cfb_games |>
  dplyr::select(season, week, game_id, is_home_field, score_diff) |>
  # Make a season index that will be used in Stan:
  mutate(season_index = season - min(season) + 1)

# Next set-up indicators for home teams:
home_teams <- target_cfb_games |>
  dplyr::select(game_id, home_team) |>
  mutate(is_home = 1) |>
  pivot_wider(id_cols = c("game_id"),
              names_from = home_team,
              values_from = is_home,
              values_fill = 0)

# And now indicators for away teams:
away_teams <- target_cfb_games |>
  dplyr::select(game_id, away_team) |>
  mutate(is_away = -1) |>
  pivot_wider(id_cols = c("game_id"),
              names_from = away_team,
              values_from = is_away,
              values_fill = 0)

# Stack the home and away together, take the sum so that we get one row for 
# each game, where home teams are 1 and away teams are -1:
games_data <- home_teams |>
  bind_rows(away_teams) |>
  group_by(game_id) |>
  summarize(across(everything(), ~ sum(.x, na.rm = TRUE)),
            .groups = "drop")

# Join this back to the context :
games_data <- games_context |>
  inner_join(games_data, by = c("game_id"))

# Get the team indicators as a matrix:
team_matrix <- games_data |>
  dplyr::select(-c(season, week, game_id, is_home_field, 
                   score_diff, season_index)) |>
  as.matrix()

# Set-up the data list for the model:
bayes_state_space_data <- list(N_games = nrow(games_data),
                               N_teams = ncol(team_matrix),
                               N_seasons = max(games_data$season_index),
                               y = games_data$score_diff,
                               X_teams = team_matrix,
                               X_home_field = games_data$is_home_field,
                               season = games_data$season_index)

write_rds(bayes_state_space_data, 
          file = "data/stan_model/input/fbs_201425_state_space.rds")
