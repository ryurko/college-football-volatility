# PURPOSE: Get the CRPS comparison between the four models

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

# Model 1
simple_sample_results <- read_csv("data/holdout_results/simple/win_pred.csv")

# Model 2
stoch_vol_sample_results <- read_csv("data/holdout_results/stoch_vol/win_pred.csv")

# Model 3
transfers_sample_results <- read_csv("data/holdout_results/transfers/win_pred.csv")

# Model 4
transfers_stoch_vol_sample_results <- 
  read_csv("data/holdout_results/transfers_stoch_vol/win_pred.csv")


# Figure out the best CRPS for each season --------------------------------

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
      {stoch_vol_sample_results |>
          fill_in_missing_wins() |>
          mutate(model_type = "stoch_vol")},
      {transfers_stoch_vol_sample_results |>
          fill_in_missing_wins() |>
          mutate(model_type = "transfers_stoch_vol")}) |>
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

# Now it turns out that Model 3 is best across the three years

# Compute differences and SE relative to Model 3 --------------------------

wide_crps_summary <- team_year_forecast_summary |>
  dplyr::select(model_type, holdout_year, team, crps) |>
  pivot_wider(names_from = model_type, values_from = crps)

# Model 3 versus Model 1
model31_vs <- wide_crps_summary |>
  mutate(transfers_diff = simple - transfers) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(transfers_diff),
            se_diff = sd(transfers_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(n_ses = abs(mean_diff) / se_diff)
model31_vs
# # A tibble: 3 × 4
#     holdout_year mean_diff se_diff n_ses
#             <dbl>     <dbl>   <dbl> <dbl>
#   1         2023   0.00925  0.0120 0.773
#   2         2024   0.0162   0.0121 1.34 
#   3         2025   0.0258   0.0160 1.61 

# Model 3 versus Model 2
model32_vs <- wide_crps_summary |>
  mutate(transfers_diff = stoch_vol - transfers) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(transfers_diff),
            se_diff = sd(transfers_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(n_ses = abs(mean_diff) / se_diff)
model32_vs
# # A tibble: 3 × 4
#     holdout_year mean_diff se_diff n_ses
#             <dbl>     <dbl>   <dbl> <dbl>
#   1         2023   0.00702  0.0120 0.587
#   2         2024   0.0262   0.0134 1.95 
#   3         2025   0.00692  0.0130 0.532

# Model 3 versus Model 4
model34_vs <- wide_crps_summary |>
  mutate(transfers_diff = transfers_stoch_vol - transfers) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(transfers_diff),
            se_diff = sd(transfers_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(n_ses = abs(mean_diff) / se_diff)
model34_vs
# # A tibble: 3 × 4
#     holdout_year mean_diff se_diff n_ses
#            <dbl>     <dbl>   <dbl> <dbl>
#   1         2023   0.00151 0.00530 0.286
#   2         2024   0.00919 0.00668 1.38 
#   3         2025  -0.00501 0.00630 0.795

# How does Model 4 compare to Model 1?
model41_vs <- wide_crps_summary |>
  mutate(transfers_diff = simple - transfers_stoch_vol) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(transfers_diff),
            se_diff = sd(transfers_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(n_ses = abs(mean_diff) / se_diff)
model41_vs
# # A tibble: 3 × 4
#     holdout_year mean_diff se_diff n_ses
#            <dbl>     <dbl>   <dbl> <dbl>
#   1         2023   0.00773  0.0103 0.747
#   2         2024   0.00704  0.0117 0.603
#   3         2025   0.0308   0.0160 1.93 

# What about Model 2?
# How does Model 2 compare to Model 1?
model21_vs <- wide_crps_summary |>
  mutate(transfers_diff = simple - stoch_vol) |>
  group_by(holdout_year) |>
  summarize(mean_diff = mean(transfers_diff),
            se_diff = sd(transfers_diff) / sqrt(n()),
            .groups = "drop") |>
  mutate(n_ses = abs(mean_diff) / se_diff)
model21_vs
# # A tibble: 3 × 4
#     holdout_year mean_diff se_diff n_ses
#            <dbl>     <dbl>   <dbl> <dbl>
#   1         2023   0.00223 0.00526 0.423
#   2         2024  -0.00993 0.00686 1.45 
#   3         2025   0.0189  0.00884 2.14 

# Create visual comparing the distributions for Indiana -------------------

# Pull the info for Indiana
team_color_info <- cfbfastR::cfbd_team_info(only_fbs = FALSE) |>
  filter(!is.na(conference)) |>
  dplyr::select(school, conference, color)
ind_color <- team_color_info |>
  filter(school == "Indiana") |>
  pull(color)

# Create the facetted display:
indiana_comp_chart <- proj_win_results |>
  filter(team == "Indiana", holdout_year == 2024) |>
  mutate(is_right = (n_wins == 11),
         model_label = recode_values(model_type,
           "simple" ~ "Model 1",
           "stoch_vol" ~ "Model 2",
           "transfers" ~ "Model 3",
           "transfers_stoch_vol" ~ "Model 4")) |>
  ggplot(aes(x = n_wins, y = prob_est, 
             fill = is_right)) +
  geom_bar(stat = "identity") +
  #scale_y_continuous(limits = c(0, .18)) +
  scale_fill_manual(values = c("gray", ind_color)) +
  facet_wrap(~model_label, ncol = 2) +
  labs(x = "Number of wins", y = "Estimated probability") +
  theme_bw() +
  theme(legend.position = "none",
        strip.background = element_blank(),
        strip.text = element_text(size = 18),
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 18))
cowplot::save_plot("figs/indiana-win-distr.pdf", indiana_comp_chart,
                   ncol = 2, nrow = 2)



