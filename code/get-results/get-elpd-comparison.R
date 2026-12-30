# PURPOSE: Get the ELPD comparison results between the four main models

library(tidyverse)

# Load the data -----------------------------------------------------------

games_data <- read_csv("data/games/fbs_201425_model_data.csv")
TEST_YEARS <- c(2023, 2024, 2025)

# Model 1 - classic -------------------------------------------------------

simple_sample_results <- 
  map_dfr(TEST_YEARS,
          function(test_season) {
            
            test_data <- games_data |>
              filter(season == test_season)
            
            # Read in the results:
            bayes_fit <- read_rds(paste0("data/holdout_results/simple/test", 
                                         test_season ,"_upd.rds"))
            
            fit_samples <- as.data.frame(bayes_fit, 
                                         pars = "lp__", include = FALSE) |>
              as_tibble()
            
            # Get the log-lik posterior means:
            post_mean_log_lik_values <- fit_samples |>
              dplyr::select(starts_with("log_lik")) |>
              as.matrix() |>
              colMeans() |>
              as.numeric()
            
            # Extract the posterior mean of the predictions and collapse into RMSE
            pred_error <- fit_samples |>
              dplyr::select(starts_with("mu")) |>
              as.matrix() |>
              sweep(MARGIN = 2, test_data$score_diff)
            # get the rmse values:
            rmse_values <- sqrt(colMeans(pred_error^2))
            
            # Return the table of both RMSE and log lik values:
            tibble(game_id = test_data$game_id,
                   post_rmse = rmse_values,
                   post_log_lik = post_mean_log_lik_values) |>
              mutate(holdout_year = test_season,
                     game_index = 1:n())
            
            
          })


# Model 2 - stoch vol -----------------------------------------------------

stoch_sample_results <- 
  map_dfr(TEST_YEARS,
          function(test_season) {
            
            test_data <- games_data |>
              filter(season == test_season)
            
            # Read in the results:
            bayes_fit <- read_rds(paste0("data/holdout_results/stoch_vol/test", 
                                         test_season ,"_upd.rds"))
            
            fit_samples <- as.data.frame(bayes_fit, 
                                         pars = "lp__", include = FALSE) |>
              as_tibble()
            
            # Get the log-lik posterior means:
            post_mean_log_lik_values <- fit_samples |>
              dplyr::select(starts_with("log_lik")) |>
              as.matrix() |>
              colMeans() |>
              as.numeric()
            
            # Extract the posterior mean of the predictions and collapse into RMSE
            pred_error <- fit_samples |>
              dplyr::select(starts_with("mu")) |>
              as.matrix() |>
              sweep(MARGIN = 2, test_data$score_diff)
            # get the rmse values:
            rmse_values <- sqrt(colMeans(pred_error^2))
            
            # Return the table of both RMSE and log lik values:
            tibble(game_id = test_data$game_id,
                   post_rmse = rmse_values,
                   post_log_lik = post_mean_log_lik_values) |>
              mutate(holdout_year = test_season,
                     game_index = 1:n())
            
            
          })


# Model 3 - transfers + NIL -----------------------------------------------

transfers_sample_results <- 
  map_dfr(TEST_YEARS,
          function(test_season) {
            
            test_data <- games_data |>
              filter(season == test_season)
            
            # Read in the results:
            bayes_fit <- read_rds(paste0("data/holdout_results/transfers/test", 
                                         test_season ,"_upd.rds"))
            
            fit_samples <- as.data.frame(bayes_fit, 
                                         pars = "lp__", include = FALSE) |>
              as_tibble()
            
            # Get the log-lik posterior means:
            post_mean_log_lik_values <- fit_samples |>
              dplyr::select(starts_with("log_lik")) |>
              as.matrix() |>
              colMeans() |>
              as.numeric()
            
            # Extract the posterior mean of the predictions and collapse into RMSE
            pred_error <- fit_samples |>
              dplyr::select(starts_with("mu")) |>
              as.matrix() |>
              sweep(MARGIN = 2, test_data$score_diff)
            # get the rmse values:
            rmse_values <- sqrt(colMeans(pred_error^2))
            
            # Return the table of both RMSE and log lik values:
            tibble(game_id = test_data$game_id,
                   post_rmse = rmse_values,
                   post_log_lik = post_mean_log_lik_values) |>
              mutate(holdout_year = test_season,
                     game_index = 1:n())
            
            
          })


# Model 4 - stoch vol + transfers -----------------------------------------


stoch_transfers_sample_results <- 
  map_dfr(TEST_YEARS,
          function(test_season) {
            
            test_data <- games_data |>
              filter(season == test_season)
            
            # Read in the results:
            bayes_fit <- read_rds(paste0("data/holdout_results/transfers_stoch_vol/test", 
                                         test_season ,"_upd.rds"))
            
            fit_samples <- as.data.frame(bayes_fit, 
                                         pars = "lp__", include = FALSE) |>
              as_tibble()
            
            # Get the log-lik posterior means:
            post_mean_log_lik_values <- fit_samples |>
              dplyr::select(starts_with("log_lik")) |>
              as.matrix() |>
              colMeans() |>
              as.numeric()
            
            # Extract the posterior mean of the predictions and collapse into RMSE
            pred_error <- fit_samples |>
              dplyr::select(starts_with("mu")) |>
              as.matrix() |>
              sweep(MARGIN = 2, test_data$score_diff)
            # get the rmse values:
            rmse_values <- sqrt(colMeans(pred_error^2))
            
            # Return the table of both RMSE and log lik values:
            tibble(game_id = test_data$game_id,
                   post_rmse = rmse_values,
                   post_log_lik = post_mean_log_lik_values) |>
              mutate(holdout_year = test_season,
                     game_index = 1:n())
            
            
          })



# Figure out the best ELPD for each season --------------------------------

# Model 1
simple_sample_results |>
  group_by(holdout_year) |>
  summarize(n_games = n(),
            mean_rmse = mean(post_rmse),
            elpd = sum(post_log_lik),
            .groups = "drop")
# # A tibble: 3 × 4
#   holdout_year n_games mean_rmse   elpd
#   <dbl>   <int>     <dbl>  <dbl>
#   1         2023     868      18.4 -3924.
#   2         2024     873      19.2 -4040.
#   3         2025     888      18.7 -4065.

# Model 2
stoch_sample_results |>
  group_by(holdout_year) |>
  summarize(n_games = n(),
            mean_rmse = mean(post_rmse),
            elpd = sum(post_log_lik),
            .groups = "drop")
# # A tibble: 3 × 4
#   holdout_year n_games mean_rmse   elpd
#   <dbl>   <int>     <dbl>  <dbl>
#   1         2023     868      31.4 -5099.
#   2         2024     873      27.2 -4696.
#   3         2025     888      26.6 -4707.

# Model 3
transfers_sample_results |>
  group_by(holdout_year) |>
  summarize(n_games = n(),
            mean_rmse = mean(post_rmse),
            elpd = sum(post_log_lik),
            .groups = "drop")
# # A tibble: 3 × 4
#   holdout_year n_games mean_rmse   elpd
#   <dbl>   <int>     <dbl>  <dbl>
#   1         2023     868      19.7 -4051.
#   2         2024     873      19.2 -4041.
#   3         2025     888      19.9 -4147.

# Model 4:
stoch_transfers_sample_results |>
  group_by(holdout_year) |>
  summarize(n_games = n(),
            mean_rmse = mean(post_rmse),
            elpd = sum(post_log_lik),
            .groups = "drop")
# # A tibble: 3 × 4
#   holdout_year n_games mean_rmse   elpd
#   <dbl>   <int>     <dbl>  <dbl>
#   1         2023     868      39.5 -6616.
#   2         2024     873      26.2 -4600.
#   3         2025     888      30.9 -5221.

# Unsurprisingly, Model 1 is best across all three seasons


# Compute the differences and SE relative to Model 1 ----------------------

# Model 1 versus Model 2
model12_vs <- simple_sample_results |>
  rename(simple_post_log_lik = post_log_lik) |>
  inner_join(dplyr::select(stoch_sample_results,
                           game_id, game_index, post_log_lik),
             by = c("game_id", "game_index")) |>
  group_by(holdout_year) |>
  summarize(n_games = n(),
            elpd_diff = sum(post_log_lik - simple_post_log_lik),
            elpd_se = sd(post_log_lik - simple_post_log_lik) * sqrt(n_games),
            .groups = "drop") |>
  mutate(n_ses = abs(elpd_diff) / elpd_se)
model12_vs
#   # A tibble: 3 × 5
#      holdout_year n_games elpd_diff elpd_se n_ses
#             <dbl>   <int>     <dbl>   <dbl> <dbl>
#   1         2023     868    -1175.   12.3   95.4
#   2         2024     873     -656.    7.89  83.1
#   3         2025     888     -642.    2.03 316. 

# Model 1 versus Model 3
model13_vs <- simple_sample_results |>
  rename(simple_post_log_lik = post_log_lik) |>
  inner_join(dplyr::select(transfers_sample_results,
                           game_id, game_index, post_log_lik),
             by = c("game_id", "game_index")) |>
  group_by(holdout_year) |>
  summarize(n_games = n(),
            elpd_diff = sum(post_log_lik - simple_post_log_lik),
            elpd_se = sd(post_log_lik - simple_post_log_lik) * sqrt(n_games),
            .groups = "drop") |>
  mutate(n_ses = abs(elpd_diff) / elpd_se)
model13_vs
# # A tibble: 3 × 5
#      holdout_year n_games elpd_diff elpd_se  n_ses
#             <dbl>   <int>     <dbl>   <dbl>  <dbl>
#   1         2023     868  -127.      18.0   7.03 
#   2         2024     873    -0.490    2.11  0.232
#   3         2025     888   -81.8      4.60 17.8  

# Model 1 versus Model 4
model14_vs <- simple_sample_results |>
  rename(simple_post_log_lik = post_log_lik) |>
  inner_join(dplyr::select(stoch_transfers_sample_results,
                           game_id, game_index, post_log_lik),
             by = c("game_id", "game_index")) |>
  group_by(holdout_year) |>
  summarize(n_games = n(),
            elpd_diff = sum(post_log_lik - simple_post_log_lik),
            elpd_se = sd(post_log_lik - simple_post_log_lik) * sqrt(n_games),
            .groups = "drop") |>
  mutate(n_ses = abs(elpd_diff) / elpd_se)
model14_vs
# # A tibble: 3 × 5
#       holdout_year n_games elpd_diff elpd_se n_ses
#             <dbl>   <int>     <dbl>   <dbl> <dbl>
#   1         2023     868    -2692.    150.    17.9
#   2         2024     873     -560.    8.28  67.6
#   3         2025     888    -1156.   20.0   57.9




