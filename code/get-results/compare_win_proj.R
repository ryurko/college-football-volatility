# PURPOSE: Compare the performance in forecasting the number of wins for each
#          FBS team, in each of the seasons based on the holdout predictions

library(tidyverse)

# Load the data -----------------------------------------------------------

games_data <- read_csv("data/games/fbs_201425_model_data.csv")
TEST_YEARS <- c(2023, 2024, 2025)

# The long version with the matchups:
game_schedule_data <- read_csv("data/games/fbs_201425.csv") |>
  filter(season_type == "regular") |>
  mutate(clean_home_team = ifelse(home_division == "fcs", "FCS", home_team),
         clean_away_team = ifelse(away_division == "fcs", "FCS", away_team),
         # Create a home field indicator
         is_home_field = as.numeric(!neutral_site)) |>
  dplyr::select(-home_team, -away_team) |>
  rename(home_team = clean_home_team,
         away_team = clean_away_team)

# Get the teams (excluding FCS)
fbs_teams <- setdiff(unique(c(game_schedule_data$home_team,
                              game_schedule_data$away_team)), "FCS")

# Summarize each teams number of wins in each year (just regular season)
team_win_summary <- 
  map_dfr(fbs_teams,
          function(team_i) {
            game_schedule_data |>
              filter(home_team == team_i | away_team == team_i) |>
              mutate(is_win = case_when(
                home_team == team_i & score_diff > 0 ~ 1,
                away_team == team_i & score_diff < 0 ~ 1,
                .default = 0
              )) |>
              group_by(season) |>
              summarize(n_games = n(), n_wins = sum(is_win)) |>
              mutate(team = team_i)
          })

# Generate holdout win projections ----------------------------------------

# Basically - for the number of games that each team plays, get the posterior
# probability for that number of wins. ie each posterior draw for mu is a sim
# of the season (rather than getting the full posterior predictive for ease)

# Set-up a version of the games data that is in the same order as the model
# dataset for ease:
model_games_data <- games_data |>
  dplyr::select(season, game_id) |>
  left_join(dplyr::select(game_schedule_data, season, game_id, home_team, away_team),
            by = c("season", "game_id"))

# Load and aggregate simple model -----------------------------------------

simple_sample_results <- 
  map_dfr(TEST_YEARS,
          function(test_season) {
            
            test_data <- model_games_data |>
              filter(season == test_season)
            
            # Read in the results:
            bayes_fit <- read_rds(paste0("data/holdout_results/simple/test", 
                                         test_season ,"_upd.rds"))
            
            fit_samples <- as.data.frame(bayes_fit, 
                                         pars = "lp__", include = FALSE) |>
              as_tibble()
            
            # Extract the posterior mean of the predictions
            posterior_mu <- fit_samples |>
              dplyr::select(starts_with("mu")) 
            
            # Loop through each of these posterior draws to get forecasts
            # for the number of wins:
            season_sims <- 
              map_dfr(1:nrow(posterior_mu),
                function(sim_i) {
                test_sim_data <- test_data |>
                  mutate(pred_score_diff = as.numeric(posterior_mu[sim_i,]))
                
                team_sim_summary <- 
                  map_dfr(fbs_teams,
                          function(team_i) {
                            test_sim_data |>
                              filter(home_team == team_i | away_team == team_i) |>
                              mutate(is_win = case_when(
                                home_team == team_i & pred_score_diff > 0 ~ 1,
                                away_team == team_i & pred_score_diff < 0 ~ 1,
                                .default = 0
                              )) |>
                              summarize(n_games = n(), n_wins = sum(is_win)) |>
                              mutate(team = team_i)
                          })
                team_sim_summary |>
                  mutate(sim_index = sim_i)
              })
            
            season_sims |>
              group_by(team, n_wins) |>
              summarize(n_sims = n(), .groups = "drop") |>
              mutate(prop_sims = n_sims / nrow(posterior_mu),
                     holdout_year = test_season)

          })


team_color_info <- cfbfastR::cfbd_team_info(only_fbs = FALSE) |>
  filter(!is.na(conference)) |>
  dplyr::select(school, conference, color)
ind_color <- team_color_info |>
  filter(school == "Indiana") |>
  pull(color)

simple_sample_results |>
  filter(team == "Indiana", holdout_year == 2024) |>
  mutate(is_right = n_wins == 11) |>
  ggplot(aes(x = n_wins, y = prop_sims, 
             fill = is_right)) +
  geom_bar(stat = "identity") +
  scale_y_continuous(limits = c(0, .18)) +
  scale_fill_manual(values = c("gray", ind_color)) +
  labs(x = "Number of wins", y = "Estimated probability") +
  theme_bw() +
  theme(legend.position = "none")
# Nice...

# Save this:
write_csv(simple_sample_results, "data/holdout_results/simple/win_pred.csv")

# Repeat for transfers ----------------------------------------------------

transfers_sample_results <- 
  map_dfr(TEST_YEARS,
          function(test_season) {
            
            test_data <- model_games_data |>
              filter(season == test_season)
            
            # Read in the results:
            bayes_fit <- read_rds(paste0("data/holdout_results/transfers/test", 
                                         test_season ,"_upd.rds"))
            
            fit_samples <- as.data.frame(bayes_fit, 
                                         pars = "lp__", include = FALSE) |>
              as_tibble()
            
            # Extract the posterior mean of the predictions
            posterior_mu <- fit_samples |>
              dplyr::select(starts_with("mu")) 
            
            # Loop through each of these posterior draws to get forecasts
            # for the number of wins:
            season_sims <- 
              map_dfr(1:nrow(posterior_mu),
                      function(sim_i) {
                        test_sim_data <- test_data |>
                          mutate(pred_score_diff = as.numeric(posterior_mu[sim_i,]))
                        
                        team_sim_summary <- 
                          map_dfr(fbs_teams,
                                  function(team_i) {
                                    test_sim_data |>
                                      filter(home_team == team_i | away_team == team_i) |>
                                      mutate(is_win = case_when(
                                        home_team == team_i & pred_score_diff > 0 ~ 1,
                                        away_team == team_i & pred_score_diff < 0 ~ 1,
                                        .default = 0
                                      )) |>
                                      summarize(n_games = n(), n_wins = sum(is_win)) |>
                                      mutate(team = team_i)
                                  })
                        team_sim_summary |>
                          mutate(sim_index = sim_i)
                      })
            
            season_sims |>
              group_by(team, n_wins) |>
              summarize(n_sims = n(), .groups = "drop") |>
              mutate(prop_sims = n_sims / nrow(posterior_mu),
                     holdout_year = test_season)
            
            
            
          })

# Save this:
write_csv(transfers_sample_results, "data/holdout_results/transfers/win_pred.csv")

transfers_sample_results |>
  filter(team == "Indiana", holdout_year == 2024) |>
  mutate(is_right = n_wins == 11) |>
  ggplot(aes(x = n_wins, y = prop_sims, 
             fill = is_right)) +
  geom_bar(stat = "identity") +
  scale_y_continuous(limits = c(0, .18)) +
  scale_fill_manual(values = c("gray", ind_color)) +
  labs(x = "Number of wins", y = "Estimated probability") +
  theme_bw() +
  theme(legend.position = "none")
# Nice...


# Repeat for centered transfers -------------------------------------------

centered_transfers_sample_results <- 
  map_dfr(TEST_YEARS,
          function(test_season) {
            
            test_data <- model_games_data |>
              filter(season == test_season)
            
            # Read in the results:
            bayes_fit <- read_rds(paste0("data/holdout_results/centered_transfers/test", 
                                         test_season ,"_upd.rds"))
            
            fit_samples <- as.data.frame(bayes_fit, 
                                         pars = "lp__", include = FALSE) |>
              as_tibble()
            
            # Extract the posterior mean of the predictions
            posterior_mu <- fit_samples |>
              dplyr::select(starts_with("mu")) 
            
            # Loop through each of these posterior draws to get forecasts
            # for the number of wins:
            season_sims <- 
              map_dfr(1:nrow(posterior_mu),
                      function(sim_i) {
                        test_sim_data <- test_data |>
                          mutate(pred_score_diff = as.numeric(posterior_mu[sim_i,]))
                        
                        team_sim_summary <- 
                          map_dfr(fbs_teams,
                                  function(team_i) {
                                    test_sim_data |>
                                      filter(home_team == team_i | away_team == team_i) |>
                                      mutate(is_win = case_when(
                                        home_team == team_i & pred_score_diff > 0 ~ 1,
                                        away_team == team_i & pred_score_diff < 0 ~ 1,
                                        .default = 0
                                      )) |>
                                      summarize(n_games = n(), n_wins = sum(is_win)) |>
                                      mutate(team = team_i)
                                  })
                        team_sim_summary |>
                          mutate(sim_index = sim_i)
                      })
            
            season_sims |>
              group_by(team, n_wins) |>
              summarize(n_sims = n(), .groups = "drop") |>
              mutate(prop_sims = n_sims / nrow(posterior_mu),
                     holdout_year = test_season)
            
            
            
          })

# Save this:
write_csv(centered_transfers_sample_results, "data/holdout_results/centered_transfers/win_pred.csv")

centered_transfers_sample_results |>
  filter(team == "Indiana", holdout_year == 2024) |>
  mutate(is_right = n_wins == 11) |>
  ggplot(aes(x = n_wins, y = prop_sims, 
             fill = is_right)) +
  geom_bar(stat = "identity") +
  scale_y_continuous(limits = c(0, .18)) +
  scale_fill_manual(values = c("gray", ind_color)) +
  labs(x = "Number of wins", y = "Estimated probability") +
  theme_bw() +
  theme(legend.position = "none")

# Repeat for rating ----------------------------------------------------

rating_sample_results <- 
  map_dfr(TEST_YEARS,
          function(test_season) {
            
            test_data <- model_games_data |>
              filter(season == test_season)
            
            # Read in the results:
            bayes_fit <- read_rds(paste0("data/holdout_results/rating/test", 
                                         test_season ,"_upd.rds"))
            
            fit_samples <- as.data.frame(bayes_fit, 
                                         pars = "lp__", include = FALSE) |>
              as_tibble()
            
            # Extract the posterior mean of the predictions
            posterior_mu <- fit_samples |>
              dplyr::select(starts_with("mu")) 
            
            # Loop through each of these posterior draws to get forecasts
            # for the number of wins:
            season_sims <- 
              map_dfr(1:nrow(posterior_mu),
                      function(sim_i) {
                        test_sim_data <- test_data |>
                          mutate(pred_score_diff = as.numeric(posterior_mu[sim_i,]))
                        
                        team_sim_summary <- 
                          map_dfr(fbs_teams,
                                  function(team_i) {
                                    test_sim_data |>
                                      filter(home_team == team_i | away_team == team_i) |>
                                      mutate(is_win = case_when(
                                        home_team == team_i & pred_score_diff > 0 ~ 1,
                                        away_team == team_i & pred_score_diff < 0 ~ 1,
                                        .default = 0
                                      )) |>
                                      summarize(n_games = n(), n_wins = sum(is_win)) |>
                                      mutate(team = team_i)
                                  })
                        team_sim_summary |>
                          mutate(sim_index = sim_i)
                      })
            
            season_sims |>
              group_by(team, n_wins) |>
              summarize(n_sims = n(), .groups = "drop") |>
              mutate(prop_sims = n_sims / nrow(posterior_mu),
                     holdout_year = test_season)
            
            
            
          })

# Save this:
write_csv(rating_sample_results, "data/holdout_results/rating/win_pred.csv")

rating_sample_results |>
  filter(team == "Indiana", holdout_year == 2024) |>
  ggplot(aes(x = n_wins, y = prop_sims)) +
  geom_bar(stat = "identity") +
  theme_bw()

# Repeat for rating NIL interaction -----------------------------------------

rating_nil_sample_results <- 
  map_dfr(TEST_YEARS,
          function(test_season) {
            
            test_data <- model_games_data |>
              filter(season == test_season)
            
            # Read in the results:
            bayes_fit <- read_rds(paste0("data/holdout_results/rating_nil/test", 
                                         test_season ,"_upd.rds"))
            
            fit_samples <- as.data.frame(bayes_fit, 
                                         pars = "lp__", include = FALSE) |>
              as_tibble()
            
            # Extract the posterior mean of the predictions
            posterior_mu <- fit_samples |>
              dplyr::select(starts_with("mu")) 
            
            # Loop through each of these posterior draws to get forecasts
            # for the number of wins:
            season_sims <- 
              map_dfr(1:nrow(posterior_mu),
                      function(sim_i) {
                        test_sim_data <- test_data |>
                          mutate(pred_score_diff = as.numeric(posterior_mu[sim_i,]))
                        
                        team_sim_summary <- 
                          map_dfr(fbs_teams,
                                  function(team_i) {
                                    test_sim_data |>
                                      filter(home_team == team_i | away_team == team_i) |>
                                      mutate(is_win = case_when(
                                        home_team == team_i & pred_score_diff > 0 ~ 1,
                                        away_team == team_i & pred_score_diff < 0 ~ 1,
                                        .default = 0
                                      )) |>
                                      summarize(n_games = n(), n_wins = sum(is_win)) |>
                                      mutate(team = team_i)
                                  })
                        team_sim_summary |>
                          mutate(sim_index = sim_i)
                      })
            
            season_sims |>
              group_by(team, n_wins) |>
              summarize(n_sims = n(), .groups = "drop") |>
              mutate(prop_sims = n_sims / nrow(posterior_mu),
                     holdout_year = test_season)
            
            
            
          })

# Save this:
write_csv(rating_nil_sample_results, "data/holdout_results/rating_nil/win_pred.csv")

rating_nil_sample_results |>
  filter(team == "Indiana", holdout_year == 2024) |>
  ggplot(aes(x = n_wins, y = prop_sims)) +
  geom_bar(stat = "identity") +
  theme_bw()

# Repeat for stoch vol -----------------------------------------

stoch_vol_sample_results <- 
  map_dfr(TEST_YEARS,
          function(test_season) {
            
            test_data <- model_games_data |>
              filter(season == test_season)
            
            # Read in the results:
            bayes_fit <- read_rds(paste0("data/holdout_results/stoch_vol/test", 
                                         test_season ,"_upd.rds"))
            
            fit_samples <- as.data.frame(bayes_fit, 
                                         pars = "lp__", include = FALSE) |>
              as_tibble()
            
            # Extract the posterior mean of the predictions
            posterior_mu <- fit_samples |>
              dplyr::select(starts_with("mu")) 
            
            # Loop through each of these posterior draws to get forecasts
            # for the number of wins:
            season_sims <- 
              map_dfr(1:nrow(posterior_mu),
                      function(sim_i) {
                        test_sim_data <- test_data |>
                          mutate(pred_score_diff = as.numeric(posterior_mu[sim_i,]))
                        
                        team_sim_summary <- 
                          map_dfr(fbs_teams,
                                  function(team_i) {
                                    test_sim_data |>
                                      filter(home_team == team_i | away_team == team_i) |>
                                      mutate(is_win = case_when(
                                        home_team == team_i & pred_score_diff > 0 ~ 1,
                                        away_team == team_i & pred_score_diff < 0 ~ 1,
                                        .default = 0
                                      )) |>
                                      summarize(n_games = n(), n_wins = sum(is_win)) |>
                                      mutate(team = team_i)
                                  })
                        team_sim_summary |>
                          mutate(sim_index = sim_i)
                      })
            
            season_sims |>
              group_by(team, n_wins) |>
              summarize(n_sims = n(), .groups = "drop") |>
              mutate(prop_sims = n_sims / nrow(posterior_mu),
                     holdout_year = test_season)
            
            
            
          })

# Save this:
write_csv(stoch_vol_sample_results, "data/holdout_results/stoch_vol/win_pred.csv")

stoch_vol_sample_results |>
  filter(team == "Indiana", holdout_year == 2024) |>
  ggplot(aes(x = n_wins, y = prop_sims)) +
  geom_bar(stat = "identity") +
  theme_bw()

# Repeat for transfers + stoch vol -----------------------------------------

transfers_stoch_vol_sample_results <- 
  map_dfr(TEST_YEARS,
          function(test_season) {
            
            test_data <- model_games_data |>
              filter(season == test_season)
            
            # Read in the results:
            bayes_fit <- read_rds(paste0("data/holdout_results/transfers_stoch_vol/test", 
                                         test_season ,"_upd.rds"))
            
            fit_samples <- as.data.frame(bayes_fit, 
                                         pars = "lp__", include = FALSE) |>
              as_tibble()
            
            # Extract the posterior mean of the predictions
            posterior_mu <- fit_samples |>
              dplyr::select(starts_with("mu")) 
            
            # Loop through each of these posterior draws to get forecasts
            # for the number of wins:
            season_sims <- 
              map_dfr(1:nrow(posterior_mu),
                      function(sim_i) {
                        test_sim_data <- test_data |>
                          mutate(pred_score_diff = as.numeric(posterior_mu[sim_i,]))
                        
                        team_sim_summary <- 
                          map_dfr(fbs_teams,
                                  function(team_i) {
                                    test_sim_data |>
                                      filter(home_team == team_i | away_team == team_i) |>
                                      mutate(is_win = case_when(
                                        home_team == team_i & pred_score_diff > 0 ~ 1,
                                        away_team == team_i & pred_score_diff < 0 ~ 1,
                                        .default = 0
                                      )) |>
                                      summarize(n_games = n(), n_wins = sum(is_win)) |>
                                      mutate(team = team_i)
                                  })
                        team_sim_summary |>
                          mutate(sim_index = sim_i)
                      })
            
            season_sims |>
              group_by(team, n_wins) |>
              summarize(n_sims = n(), .groups = "drop") |>
              mutate(prop_sims = n_sims / nrow(posterior_mu),
                     holdout_year = test_season)
            
            
            
          })

# Save this:
write_csv(transfers_stoch_vol_sample_results, "data/holdout_results/transfers_stoch_vol/win_pred.csv")

transfers_stoch_vol_sample_results |>
  filter(team == "Indiana", holdout_year == 2024) |>
  ggplot(aes(x = n_wins, y = prop_sims)) +
  geom_bar(stat = "identity") +
  theme_bw()

# Repeat for centered transfers + stoch vol --------------------------------

centered_transfers_stoch_vol_sample_results <- 
  map_dfr(TEST_YEARS,
          function(test_season) {
            
            test_data <- model_games_data |>
              filter(season == test_season)
            
            # Read in the results:
            bayes_fit <- read_rds(paste0("data/holdout_results/centered_transfers_stoch_vol/test", 
                                         test_season ,"_upd.rds"))
            
            fit_samples <- as.data.frame(bayes_fit, 
                                         pars = "lp__", include = FALSE) |>
              as_tibble()
            
            # Extract the posterior mean of the predictions
            posterior_mu <- fit_samples |>
              dplyr::select(starts_with("mu")) 
            
            # Loop through each of these posterior draws to get forecasts
            # for the number of wins:
            season_sims <- 
              map_dfr(1:nrow(posterior_mu),
                      function(sim_i) {
                        test_sim_data <- test_data |>
                          mutate(pred_score_diff = as.numeric(posterior_mu[sim_i,]))
                        
                        team_sim_summary <- 
                          map_dfr(fbs_teams,
                                  function(team_i) {
                                    test_sim_data |>
                                      filter(home_team == team_i | away_team == team_i) |>
                                      mutate(is_win = case_when(
                                        home_team == team_i & pred_score_diff > 0 ~ 1,
                                        away_team == team_i & pred_score_diff < 0 ~ 1,
                                        .default = 0
                                      )) |>
                                      summarize(n_games = n(), n_wins = sum(is_win)) |>
                                      mutate(team = team_i)
                                  })
                        team_sim_summary |>
                          mutate(sim_index = sim_i)
                      })
            
            season_sims |>
              group_by(team, n_wins) |>
              summarize(n_sims = n(), .groups = "drop") |>
              mutate(prop_sims = n_sims / nrow(posterior_mu),
                     holdout_year = test_season)
            
            
            
          })

# Save this:
write_csv(centered_transfers_stoch_vol_sample_results, 
          "data/holdout_results/centered_transfers_stoch_vol/win_pred.csv")

centered_transfers_stoch_vol_sample_results |>
  filter(team == "Indiana", holdout_year == 2024) |>
  ggplot(aes(x = n_wins, y = prop_sims)) +
  geom_bar(stat = "identity") +
  theme_bw()


# Compare the performances of the models ----------------------------------

# Load previously saved ones:
simple_sample_results <- read_csv("data/holdout_results/simple/win_pred.csv")
transfers_sample_results <- read_csv("data/holdout_results/transfers/win_pred.csv")
centered_transfers_sample_results <- read_csv("data/holdout_results/centered_transfers/win_pred.csv")
rating_sample_results <- read_csv("data/holdout_results/rating/win_pred.csv")
rating_nil_sample_results <- read_csv("data/holdout_results/rating_nil/win_pred.csv")
stoch_vol_sample_results <- read_csv("data/holdout_results/stoch_vol/win_pred.csv")
transfers_stoch_vol_sample_results <- 
  read_csv("data/holdout_results/transfers_stoch_vol/win_pred.csv")
centered_transfers_stoch_vol_sample_results <-
  read_csv("data/holdout_results/centered_transfers_stoch_vol/win_pred.csv")

# Stack each of these together, then create relevant summaries about the performance:
# - expected number of wins for each team, RMSE with that
# - some version of CRPS since log loss treats all wrong as equal (not what we want)

# Need to also fill in the missing win probabilities, probably easiest to do with 
# pivot and pivot back
fill_in_missing_wins <- \(.) . |>
  dplyr::select(-n_sims) |>
  pivot_wider(names_from = n_wins, values_from = prop_sims, values_fill = 0) |>
  pivot_longer(cols = -c(team, holdout_year), 
               names_to = "n_wins", values_to = "prob_est")

# Apply this to each and stack with appropriate labels, followed by joining
# true number of wins for each team

proj_win_results <- simple_sample_results |> 
  fill_in_missing_wins() |>
  mutate(model_type = "simple") |>
  bind_rows({transfers_sample_results |>
               fill_in_missing_wins() |>
               mutate(model_type = "transfers")},
            {centered_transfers_sample_results |>
                fill_in_missing_wins() |>
                mutate(model_type = "centered_transfers")},
            {rating_sample_results |>
                fill_in_missing_wins() |>
                mutate(model_type = "rating")},
            {rating_nil_sample_results |>
                fill_in_missing_wins() |>
                mutate(model_type = "rating_nil")},
            {stoch_vol_sample_results |>
                fill_in_missing_wins() |>
                mutate(model_type = "stoch_vol")},
            {transfers_stoch_vol_sample_results |>
                fill_in_missing_wins() |>
                mutate(model_type = "transfers_stoch_vol")},
            {centered_transfers_stoch_vol_sample_results |>
                fill_in_missing_wins() |>
                mutate(model_type = "centered_transfers_stoch_vol")}) |>
  mutate(n_wins = as.numeric(n_wins))

# Join the truth:
proj_win_results <- proj_win_results |>
  left_join(rename(team_win_summary, actual_wins = n_wins), 
            by = c("holdout_year" = "season", "team"))

# Calculate the summaries for each team in each holdout year

# Function to compute discrete CRPS
calc_crps_discrete <- function(prob_vector, y_obs) {
  K <- length(prob_vector)
  wins_grid <- 0:(K - 1)
  
  F_k <- cumsum(prob_vector)
  H_k <- as.numeric(wins_grid >= y_obs)
  
  sum((F_k - H_k)^2)
}

team_year_forecast_summary <- proj_win_results |>
  group_by(model_type, holdout_year, team) |>
  arrange(n_wins) |>
  summarize(crps = calc_crps_discrete(prob_est, actual_wins),
            pred_wins = sum(n_wins * prob_est),
            actual_wins = first(actual_wins), .groups = "drop") |>
  mutate(squared_resid = (pred_wins - actual_wins)^2) |>
  filter(!is.na(crps))

# Visualize the CRPS team values for each model by year:
team_year_forecast_summary |>
  ggplot(aes(x = crps, color = model_type)) +
  geom_density(fill = NA) +
  ggthemes::scale_color_colorblind() +
  facet_wrap(~holdout_year) +
  theme_light() +
  theme(legend.position = "bottom")
# Can somewhat see a tilt towards the transfer based models...

# Summarize across all teams in each year, computing the standard errors across
# the teams within a year:
year_forecast_summary <- team_year_forecast_summary |>
  group_by(model_type, holdout_year) |>
  summarize(mean_crps = mean(crps), 
            se_crps = sd(crps) / sqrt(n()),
            rmse = sqrt(mean(squared_resid)),
            .groups = "drop") |>
  mutate(upper_crps = mean_crps + se_crps,
         lower_crps = mean_crps - se_crps)


year_forecast_summary |>
  ggplot(aes(x = model_type, y = mean_crps)) +
  geom_errorbar(aes(ymin = lower_crps, ymax = upper_crps)) +
  coord_flip() +
  facet_wrap(~holdout_year) +
  theme_light()

# So this is getting at the interpretation that the transfers is helping 
# with the forecasts... but averaging over the teams is a bit goofy... i really
# want the difference in CRPS for each team (analogous to the RMSE type example)

# I can technically do this with what I have already...

# Start with simple vs transfers:
wide_crps_summary <- team_year_forecast_summary |>
  dplyr::select(model_type, holdout_year, team, crps) |>
  pivot_wider(names_from = model_type, values_from = crps)

wide_crps_summary |>
  mutate(transfers_diff = simple - transfers) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(transfers_diff),
            se_diff = sd(transfers_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(lower_interval = mean_diff - 1 * se_diff,
         upper_interval = mean_diff + 1 * se_diff) |>
  ggplot(aes(x = holdout_year, y = mean_diff)) +
  geom_point() +
  geom_errorbar(aes(ymin = lower_interval, ymax = upper_interval)) +
  geom_hline(yintercept = 0, color = "red") +
  labs(x = "Holdout season", y = "CRPS difference: simple - transfers") +
  theme_light()

# FINALLY - WE HAVE SOMETHING!!!! Since positive means that simple CRPS is higher
# ie worse than the transfers one!

# Difference w/ centered?
wide_crps_summary |>
  mutate(transfers_diff = simple - centered_transfers) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(transfers_diff),
            se_diff = sd(transfers_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(lower_interval = mean_diff - 1 * se_diff,
         upper_interval = mean_diff + 1 * se_diff) |>
  ggplot(aes(x = holdout_year, y = mean_diff)) +
  geom_point() +
  geom_errorbar(aes(ymin = lower_interval, ymax = upper_interval)) +
  geom_hline(yintercept = 0, color = "red") +
  labs(x = "Holdout season", y = "CRPS difference: simple - centered_transfers") +
  theme_light()
# Oh interesting - the non-centered version is better! which would indicate
# that the trend over time is not that meaningful, versus NIL era just being different

# take the direct difference between the centered versions
wide_crps_summary |>
  mutate(transfers_diff = centered_transfers - transfers) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(transfers_diff),
            se_diff = sd(transfers_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(lower_interval = mean_diff - 1 * se_diff,
         upper_interval = mean_diff + 1 * se_diff) |>
  ggplot(aes(x = holdout_year, y = mean_diff)) +
  geom_point() +
  geom_errorbar(aes(ymin = lower_interval, ymax = upper_interval)) +
  geom_hline(yintercept = 0, color = "red") +
  labs(x = "Holdout season", y = "CRPS difference: centered_transfers - transfers") +
  theme_light()
# boom, non centered version is better every year!!!

wide_crps_summary |>
  mutate(rating_diff = simple - rating) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(rating_diff),
            se_diff = sd(rating_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(lower_interval = mean_diff - 1 * se_diff,
         upper_interval = mean_diff + 1 * se_diff) |>
  ggplot(aes(x = holdout_year, y = mean_diff)) +
  geom_point() +
  geom_errorbar(aes(ymin = lower_interval, ymax = upper_interval)) +
  geom_hline(yintercept = 0, color = "red") +
  labs(x = "Holdout season", y = "CRPS difference: simple - rating") +
  theme_light()

wide_crps_summary |>
  mutate(rating_diff = transfers - rating) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(rating_diff),
            se_diff = sd(rating_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(lower_interval = mean_diff - 1 * se_diff,
         upper_interval = mean_diff + 1 * se_diff) |>
  ggplot(aes(x = holdout_year, y = mean_diff)) +
  geom_point() +
  geom_errorbar(aes(ymin = lower_interval, ymax = upper_interval)) +
  geom_hline(yintercept = 0, color = "red") +
  labs(x = "Holdout season", y = "CRPS difference: transfers - rating") +
  theme_light()
# So this one doesn't appear better than just including transfers

wide_crps_summary |>
  mutate(rating_diff = transfers - rating_nil) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(rating_diff),
            se_diff = sd(rating_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(lower_interval = mean_diff - 1 * se_diff,
         upper_interval = mean_diff + 1 * se_diff) |>
  ggplot(aes(x = holdout_year, y = mean_diff)) +
  geom_point() +
  geom_errorbar(aes(ymin = lower_interval, ymax = upper_interval)) +
  geom_hline(yintercept = 0, color = "red") +
  labs(x = "Holdout season", y = "CRPS difference: transfers - rating_nil") +
  theme_light()
# Same here, except it looks like the interaction one is even worse in 2023

team_year_forecast_summary |>
  filter(team == "Indiana")
# Nice - Indiana is a great example for this!


wide_crps_summary |>
  mutate(rating_diff = transfers - stoch_vol) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(rating_diff),
            se_diff = sd(rating_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(lower_interval = mean_diff - 1 * se_diff,
         upper_interval = mean_diff + 1 * se_diff) |>
  ggplot(aes(x = holdout_year, y = mean_diff)) +
  geom_point() +
  geom_errorbar(aes(ymin = lower_interval, ymax = upper_interval)) +
  geom_hline(yintercept = 0, color = "red") +
  labs(x = "Holdout season", y = "CRPS difference: transfers - stoch vol") +
  theme_light()
# Interesting stoch vol is just as good in 23/25 but worse in 24


wide_crps_summary |>
  mutate(rating_diff = transfers - transfers_stoch_vol) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(rating_diff),
            se_diff = sd(rating_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(lower_interval = mean_diff - 1 * se_diff,
         upper_interval = mean_diff + 1 * se_diff) |>
  ggplot(aes(x = holdout_year, y = mean_diff)) +
  geom_point() +
  geom_errorbar(aes(ymin = lower_interval, ymax = upper_interval)) +
  geom_hline(yintercept = 0, color = "red") +
  labs(x = "Holdout season", y = "CRPS difference: transfers - (transfers + stoch vol)") +
  theme_light()
# Okay great - the transfers with single thing and NIL indicator wins versus
# stochastic volatility version

# What about centered stoch vol?
wide_crps_summary |>
  mutate(rating_diff = transfers - centered_transfers_stoch_vol) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(rating_diff),
            se_diff = sd(rating_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(lower_interval = mean_diff - 1 * se_diff,
         upper_interval = mean_diff + 1 * se_diff) |>
  ggplot(aes(x = holdout_year, y = mean_diff)) +
  geom_point() +
  geom_errorbar(aes(ymin = lower_interval, ymax = upper_interval)) +
  geom_hline(yintercept = 0, color = "red") +
  labs(x = "Holdout season", y = "CRPS difference: transfers - (centered transfers + stoch vol)") +
  theme_light()
# looks like centering doesn't help w/ stoch vol as well!

wide_crps_summary |>
  mutate(rating_diff = transfers_stoch_vol - centered_transfers_stoch_vol) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(rating_diff),
            se_diff = sd(rating_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(lower_interval = mean_diff - 1 * se_diff,
         upper_interval = mean_diff + 1 * se_diff) |>
  ggplot(aes(x = holdout_year, y = mean_diff)) +
  geom_point() +
  geom_errorbar(aes(ymin = lower_interval, ymax = upper_interval)) +
  geom_hline(yintercept = 0, color = "red") +
  labs(x = "Holdout season", y = "CRPS difference: (transfers + stoch vol) - (centered transfers + stoch vol)") +
  theme_light()

# so non-centered stoch vol version is strictly better across all three years!


wide_crps_summary |>
  mutate(rating_diff = stoch_vol - transfers_stoch_vol) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(rating_diff),
            se_diff = sd(rating_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(lower_interval = mean_diff - 1 * se_diff,
         upper_interval = mean_diff + 1 * se_diff) |>
  ggplot(aes(x = holdout_year, y = mean_diff)) +
  geom_point() +
  geom_errorbar(aes(ymin = lower_interval, ymax = upper_interval)) +
  geom_hline(yintercept = 0, color = "red") +
  labs(x = "Holdout season", y = "CRPS difference: stoch vol - (transfers + stoch vol)") +
  theme_light()
# Again - adding transfers wins
