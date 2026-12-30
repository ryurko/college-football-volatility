# PURPOSE: Get the ELPD comparison results between the centered and non-centered
#          versions of Models 3 and 4

library(tidyverse)

# Load the data -----------------------------------------------------------

games_data <- read_csv("data/games/fbs_201425_model_data.csv")
TEST_YEARS <- c(2023, 2024, 2025)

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




# Centered Model 3 --------------------------------------------------------

centered_transfers_sample_results <- 
  map_dfr(TEST_YEARS,
          function(test_season) {
            
            test_data <- games_data |>
              filter(season == test_season)
            
            # Read in the results:
            bayes_fit <- read_rds(paste0("data/holdout_results/centered_transfers/test", 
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

centered_transfers_sample_results |>
  group_by(holdout_year) |>
  summarize(n_games = n(),
            mean_rmse = mean(post_rmse),
            elpd = sum(post_log_lik),
            .groups = "drop")
# # A tibble: 3 × 4
#     holdout_year n_games mean_rmse   elpd
#             <dbl>   <int>     <dbl>  <dbl>
#   1         2023     868      18.6 -3996.
#   2         2024     873      18.5 -3999.
#   3         2025     888      19.3 -4110.

# Compare the Model 3 versions --------------------------------------------

model3_comp <- transfers_sample_results |>
  rename(noncentered_post_log_lik = post_log_lik) |>
  inner_join(dplyr::select(centered_transfers_sample_results,
                           game_id, game_index, post_log_lik),
             by = c("game_id", "game_index")) |>
  group_by(holdout_year) |>
  summarize(n_games = n(),
            elpd_diff = sum(post_log_lik - noncentered_post_log_lik),
            elpd_se = sd(post_log_lik - noncentered_post_log_lik) * sqrt(n_games),
            .groups = "drop") |>
  mutate(n_ses = abs(elpd_diff) / elpd_se)
model3_comp
# # A tibble: 3 × 5
#     holdout_year n_games elpd_diff elpd_se n_ses
#             <dbl>   <int>     <dbl>   <dbl> <dbl>
#   1         2023     868      55.3   3.74   14.8
#   2         2024     873      41.8   0.893  46.8
#   3         2025     888      37.7   0.648  58.2
# So based on ELPD, the centered model is better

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


# Centered Model 4 --------------------------------------------------------

centered_stoch_transfers_sample_results <- 
  map_dfr(TEST_YEARS,
          function(test_season) {
            
            test_data <- games_data |>
              filter(season == test_season)
            
            # Read in the results:
            bayes_fit <- read_rds(paste0("data/holdout_results/centered_transfers_stoch_vol/test", 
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

# Compare the Model 4 versions --------------------------------------------

model4_comp <- stoch_transfers_sample_results |>
  rename(noncentered_post_log_lik = post_log_lik) |>
  inner_join(dplyr::select(centered_stoch_transfers_sample_results,
                           game_id, game_index, post_log_lik),
             by = c("game_id", "game_index")) |>
  group_by(holdout_year) |>
  summarize(n_games = n(),
            elpd_diff = sum(post_log_lik - noncentered_post_log_lik),
            elpd_se = sd(post_log_lik - noncentered_post_log_lik) * sqrt(n_games),
            .groups = "drop") |>
  mutate(n_ses = abs(elpd_diff) / elpd_se)
model4_comp
# # A tibble: 3 × 5
#     holdout_year n_games elpd_diff elpd_se  n_ses
#             <dbl>   <int>     <dbl>   <dbl>  <dbl>
#   1         2023     868     -83.4    90.3  0.924
#   2         2024     873    -746.     31.1 24.0  
#   3         2025     888     267.     11.1 24.1  
# In this case, the centered version is only better in 2025...
