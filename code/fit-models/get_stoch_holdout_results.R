# PURPOSE: Generate the out-of-sample results with the stochastic volatility model

library(tidyverse)
library(rstan)

# Load the data -----------------------------------------------------------

games_data <- read_csv("data/games/fbs_201425_model_data.csv")

# Iterate through holdout seasons, saving output --------------------------

# Use 2023 through 2025 as holdout
walk(2023:2025,
     function(test_season) {
       
       # Training and test data:
       train_data <- games_data |>
         filter(season < test_season)
       test_data <- games_data |>
         filter(season == test_season)
       
       # Initialize the data:
       train_matrix <- train_data |>
         filter(season < test_season) %>%
         dplyr::select(-c(season, week, game_id, is_home_field, 
                          score_diff, season_index)) |>
         as.matrix()
       test_matrix <- test_data |>
         filter(season == test_season) %>%
         dplyr::select(-c(season, week, game_id, is_home_field, 
                          score_diff, season_index)) |>
         as.matrix()
       
       # Set up the data list:
       stan_model_data <- list(N_games_train = nrow(train_data),
                               N_games_test = nrow(test_data),
                               N_teams = ncol(train_matrix),
                               N_seasons = max(train_data$season_index),
                               y_train = train_data$score_diff,
                               y_test = test_data$score_diff,
                               X_train_teams = train_matrix,
                               X_test_teams = test_matrix,
                               X_train_home_field = train_data$is_home_field,
                               X_test_home_field = test_data$is_home_field,
                               season = train_data$season_index)
       
       # Sample!
       bayes_fit <- stan(file = "code/sandbox/ryurko/stochastic_ext_state_space_w_pred.stan", 
                         data = stan_model_data, 
                         chains = 4, iter = 2500 * 2, 
                         cores = 4,
                         seed = 2025)
       
       write_rds(bayes_fit, 
                 paste0("data/holdout_results/stoch_vol/test", test_season ,"_upd.rds"),
                 compress = "gz")
       
     })
