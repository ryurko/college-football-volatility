# PURPOSE: Get the CRPS comparison results between the centered and non-centered
#          versions of Models 3 and 4

library(tidyverse)

# Get the team win data ---------------------------------------------------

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

# Load the generated win projections --------------------------------------

# Model 3
transfers_sample_results <- read_csv("data/holdout_results/transfers/win_pred.csv")

# Centered Model 3
centered_transfers_sample_results <- read_csv("data/holdout_results/centered_transfers/win_pred.csv")

# Model 4
transfers_stoch_vol_sample_results <- 
  read_csv("data/holdout_results/transfers_stoch_vol/win_pred.csv")

# Centered Model 4
centered_transfers_stoch_vol_sample_results <- 
  read_csv("data/holdout_results/centered_transfers_stoch_vol/win_pred.csv")


# Generate the comparisons ------------------------------------------------

# Need to also fill in the missing win probabilities, probably easiest to do with 
# pivot and pivot back
fill_in_missing_wins <- \(.) . |>
  dplyr::select(-n_sims) |>
  pivot_wider(names_from = n_wins, values_from = prop_sims, values_fill = 0) |>
  pivot_longer(cols = -c(team, holdout_year), 
               names_to = "n_wins", values_to = "prob_est")

# Apply this to each and stack with appropriate labels, followed by joining
# true number of wins for each team

proj_win_results <- transfers_sample_results |> 
  fill_in_missing_wins() |>
  mutate(model_type = "Model 3") |>
  bind_rows({centered_transfers_sample_results |>
      fill_in_missing_wins() |>
      mutate(model_type = "Model 3 Centered")},
      {transfers_stoch_vol_sample_results |>
          fill_in_missing_wins() |>
          mutate(model_type = "Model 4")},
      {centered_transfers_stoch_vol_sample_results |>
          fill_in_missing_wins() |>
          mutate(model_type = "Model 4 Centered")}) |>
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
  filter(!is.na(crps))

year_forecast_summary <- team_year_forecast_summary |>
  group_by(model_type, holdout_year) |>
  summarize(mean_crps = mean(crps), 
            se_crps = sd(crps) / sqrt(n()),
            .groups = "drop") |>
  mutate(upper_crps = mean_crps + se_crps,
         lower_crps = mean_crps - se_crps)

# The uncentered versions of the models work best!

wide_crps_summary <- team_year_forecast_summary |>
  dplyr::select(model_type, holdout_year, team, crps) |>
  pivot_wider(names_from = model_type, values_from = crps)

# Model 3 comp
model3_crps_comp <- wide_crps_summary |>
  mutate(centered_diff = `Model 3 Centered` - `Model 3`) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(centered_diff),
            se_diff = sd(centered_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(n_ses = abs(mean_diff) / se_diff)
model3_crps_comp
# # A tibble: 3 × 4
#     holdout_year mean_diff se_diff n_ses
#             <dbl>     <dbl>   <dbl> <dbl>
#   1         2023    0.0252 0.0119   2.12
#   2         2024    0.0297 0.00820  3.62
#   3         2025    0.0123 0.00565  2.17
# Yup, non-centered version wins across all three years

# Model 4 comp
model4_crps_comp <- wide_crps_summary |>
  mutate(centered_diff = `Model 4 Centered` - `Model 4`) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(centered_diff),
            se_diff = sd(centered_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(n_ses = abs(mean_diff) / se_diff)
model4_crps_comp
# # A tibble: 3 × 4
#     holdout_year mean_diff se_diff n_ses
#            <dbl>     <dbl>   <dbl> <dbl>
#   1         2023   0.0101  0.00670  1.51
#   2         2024   0.00634 0.00357  1.77
#   3         2025   0.00984 0.00547  1.80
# Nice - non-centered wins again (although very close here)


