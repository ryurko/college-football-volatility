# PURPOSE: Save separate games data file for ease in setting up additional steps

library(tidyverse)


# Read in the saved CFBD data ---------------------------------------------

cfb_games <- read_csv("data/games/fbs_201425.csv")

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

write_csv(games_data, "data/games/fbs_201425_model_data.csv")

