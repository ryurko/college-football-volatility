# PURPOSE: Generate the out-of-sample results with the transfer-based model
#          that also includes the stoch volatility extension piece

library(tidyverse)
library(rstan)

# Load the data -----------------------------------------------------------

# Load the input data:
transfer_state_space_data <- 
  read_rds("data/stan_model/input/fbs_transfer_201425.rds")
games_data <- read_csv("data/games/fbs_201425_model_data.csv")

# Get the season / season-index table:
season_index_tbl <- games_data |>
  dplyr::select(season, season_index) |>
  distinct()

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
       
       # Get the index to use for the transfer data:
       test_transfer_season_index <- (season_index_tbl |>
         filter(season == test_season) |>
         pull(season_index)) - 1
       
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
                               season = train_data$season_index,
                               # Get the transfer data set-up:
                               X_train_transfers = transfer_state_space_data$X_transfers[1:(test_transfer_season_index - 1),],
                               X_test_transfers = transfer_state_space_data$X_transfers[test_transfer_season_index,, drop = FALSE])
       # Sample!
       bayes_fit <- stan(file = "code/sandbox/ryurko/fbs_transfers_stoch_vol_w_preds.stan", 
                         data = stan_model_data, 
                         chains = 4, iter = 2500 * 2, 
                         cores = 4,
                         seed = 2021)
       
       write_rds(bayes_fit, 
                 paste0("data/holdout_results/transfers_stoch_vol/test", test_season ,"_upd.rds"),
                 compress = "gz")
       
     })


# Centered version --------------------------------------------------------

# Can re-use the same model script since temporal dynamics should be captured
# via the stoch volatility model itself...
transfer_state_space_data <- 
  read_rds("data/stan_model/input/fbs_centered_transfer_201425.rds")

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
       
       # Get the index to use for the transfer data:
       test_transfer_season_index <- (season_index_tbl |>
                                        filter(season == test_season) |>
                                        pull(season_index)) - 1
       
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
                               season = train_data$season_index,
                               # Get the transfer data set-up:
                               X_train_transfers = transfer_state_space_data$X_transfers[1:(test_transfer_season_index - 1),],
                               X_test_transfers = transfer_state_space_data$X_transfers[test_transfer_season_index,, drop = FALSE])
       # Sample!
       bayes_fit <- stan(file = "code/sandbox/ryurko/fbs_transfers_stoch_vol_w_preds.stan", 
                         data = stan_model_data, 
                         chains = 4, iter = 2500 * 2, 
                         cores = 4,
                         seed = 2021)
       
       write_rds(bayes_fit, 
                 paste0("data/holdout_results/centered_transfers_stoch_vol/test", 
                        test_season ,"_upd.rds"),
                 compress = "gz")
       
     })

