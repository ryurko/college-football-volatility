# PURPOSE: Generate the parameter posterior summaries for Models 3 and 4

library(tidyverse)

# Load the model results --------------------------------------------------

# Model 3
transfer_state_space_fit <- 
  read_rds("data/stan_model/output/fbs_transfers_fit_25.rds")

# Model 4
transfer_stoch_vol_fit <- 
  read_rds("data/stan_model/output/fbs_transfers_stoch_vol_fit_25.rds")


# Process posteriors and grab relevant parameters -------------------------

transfer_model_samples <- as.data.frame(transfer_state_space_fit, 
                                        pars = "lp__", include = FALSE) |>
  as_tibble() |>
  dplyr::select(matches("(alpha)|(beta)|(sigma)|(gamma)"))

transfer_stoch_vol_samples <- as.data.frame(transfer_stoch_vol_fit, 
                                        pars = "lp__", include = FALSE) |>
  as_tibble() |>
  dplyr::select(matches("(alpha)|(beta)|(sigma)|(gamma)"))

# Create summary:
transfer_model_samples |>
  pivot_longer(cols = everything(),
               names_to = "term",
               values_to = "value") |>
  group_by(term) |>
  summarize(posterior_mean = mean(value), 
            posterior_median = median(value),
            # 80% credible interval:
            lower_10 = quantile(value, 0.1),
            upper_90 = quantile(value, 0.9),
            .groups = "drop") 

# # A tibble: 8 × 5
#     term            posterior_mean posterior_median lower_10 upper_90
#     <chr>                    <dbl>            <dbl>    <dbl>    <dbl>
#   1 alpha                   3.81             3.81     3.70     3.92  
#   2 alpha_nil              -0.731           -0.730   -0.955   -0.509 
#   3 alpha_transfers         0.0435           0.0434   0.0306   0.0566
#   4 beta_home               2.47             2.47     2.26     2.69  
#   5 gamma                   0.859            0.859    0.839    0.879 
#   6 sigma_games            14.9             14.9     14.8     15.1   
#   7 sigma_home              4.11             3.53     1.66     7.39  
#   8 sigma_teams            12.1             12.0     11.0     13.2 


transfer_stoch_vol_samples |>
  pivot_longer(cols = everything(),
               names_to = "term",
               values_to = "value") |>
  group_by(term) |>
  summarize(posterior_mean = mean(value), 
            posterior_median = median(value),
            # 80% credible interval:
            lower_10 = quantile(value, 0.1),
            upper_90 = quantile(value, 0.9),
            .groups = "drop") 
# # A tibble: 7 × 5
#     term                posterior_mean posterior_median lower_10 upper_90
#     <chr>                        <dbl>            <dbl>    <dbl>    <dbl>
#   1 alpha_transfers             0.0379           0.0378   0.0221   0.0538
#   2 beta_home                   2.47             2.47     2.25     2.69  
#   3 gamma                       0.857            0.857    0.836    0.878 
#   4 sigma_games                14.9             14.9     14.8     15.1   
#   5 sigma_home                  4.10             3.50     1.67     7.39  
#   6 sigma_season_change         1.40             1.33     1.00     1.86  
#   7 sigma_teams                12.1             12.0     11.0     13.1 


# Create stoch volatility extension plot ----------------------------------

inno_var_posterior_samples <- as.data.frame(transfer_stoch_vol_fit, 
                                              pars = "lp__", include = FALSE) |>
  as_tibble() |>
  dplyr::select(contains("inno_var_seasons"))

stoch_vol_plot <- inno_var_posterior_samples |>
  pivot_longer(cols = everything(),
               names_to = "variance_type",
               values_to = "value") |>
  mutate(season_index = as.numeric(str_remove_all(variance_type, 
                                                  "inno_var_seasons\\[|\\]"))) |>
  mutate(season = season_index + 2014,
         sigma_val = sqrt(value)) |>
  group_by(season) |>
  summarize(posterior_mean = mean(sigma_val), 
            posterior_median = median(sigma_val),
            # 80% credible interval:
            lower_10 = quantile(sigma_val, 0.1),
            upper_90 = quantile(sigma_val, 0.9),
            .groups = "drop") |>
  ggplot(aes(x = season)) +
  geom_line(aes(y = posterior_median)) +
  geom_ribbon(aes(ymin = lower_10, ymax = upper_90), alpha = 0.25) +
  scale_x_continuous(breaks = c(2015:2025), labels = c(2015:2025)) +
  labs(x = "Incoming season",
       y = "Innovation standard deviation") +
  theme_light()
cowplot::save_plot("figs/stoch-vol-timeline.pdf", stoch_vol_plot)


# Create team leaderboard figures -----------------------------------------

# Need the model data:
transfer_state_space_data <- 
  read_rds("data/stan_model/input/fbs_transfer_201425.rds")

# Start with Model 3
transfer_var_season_samples <- as.data.frame(transfer_state_space_fit, 
                                             pars = "lp__", include = FALSE) |>
  as_tibble() |>
  dplyr::select(contains("var_seasons"))
# Index is such that the row is the season (starting w/ 2015) and the column
# is the team index

team_ids <- 
  tibble(team_id = as.character(1:ncol(transfer_state_space_data$X_teams)),
         team_name = colnames(transfer_state_space_data$X_teams))

transfer_team_variance_samples <- transfer_var_season_samples |>
  pivot_longer(cols = everything(),
               names_to = "variance_index",
               values_to = "value") |>
  mutate(season_team_index = str_remove_all(variance_index, 
                                            "(var_seasons\\[)|(\\])")) |>
  separate_wider_delim(season_team_index, delim = ",",
                       names = c("season", "team_id")) |>
  # Convert the season back 
  mutate(season = as.numeric(season) + 2014) |>
  left_join(team_ids, by = "team_id") |>
  dplyr::select(-c(variance_index, team_id))

# Create a display of the top 10 and bottom 10 intervals (put on the sd scale)
top_school_inno_var <- transfer_team_variance_samples |>
  filter(team_name != "FCS") |>
  mutate(value = sqrt(value)) |>
  group_by(season, team_name) |>
  summarize(posterior_mean = mean(value), 
            posterior_median = median(value),
            # 80% credible interval:
            lower_10 = quantile(value, 0.1),
            upper_90 = quantile(value, 0.9),
            .groups = "drop") |>
  slice_max(order_by = posterior_median, n = 10) |>
  mutate(team_season = paste0(team_name, " (", season, ")"),
         team_season = fct_reorder(team_season, posterior_median)) |>
  ggplot(aes(x = team_season)) +
  geom_point(aes(y = posterior_median)) +
  geom_errorbar(aes(ymin = lower_10, ymax = upper_90)) +
  coord_flip() +
  labs(y = "Team-level innovation standard deviation") +
  theme_light() +
  theme(axis.title.y = element_blank())
cowplot::save_plot("figs/transfer-model-leaders.pdf", 
                   top_school_inno_var)

# Schools at the bottom:
transfer_team_variance_samples |>
  filter(team_name != "FCS") |>
  mutate(value = sqrt(value)) |>
  group_by(season, team_name) |>
  summarize(posterior_mean = mean(value), 
            posterior_median = median(value),
            # 80% credible interval:
            lower_10 = quantile(value, 0.1),
            upper_90 = quantile(value, 0.9),
            .groups = "drop") |>
  slice_min(order_by = posterior_median, n = 25) |>
  print(n = 25)
# # A tibble: 30 × 6
# season team_name        posterior_mean posterior_median lower_10 upper_90
# <dbl> <chr>                     <dbl>            <dbl>    <dbl>    <dbl>
#   1   2021 Air Force                  4.68             4.67     4.16     5.22
# 2   2021 Army                       4.68             4.67     4.16     5.22
# 3   2021 Iowa                       4.68             4.67     4.16     5.22
# 4   2021 James Madison              4.68             4.67     4.16     5.22
# 5   2021 Navy                       4.68             4.67     4.16     5.22
# 6   2021 Sam Houston                4.68             4.67     4.16     5.22
# 7   2021 Stanford                   4.68             4.67     4.16     5.22
# 8   2022 Air Force                  4.68             4.67     4.16     5.22
# 9   2022 Army                       4.68             4.67     4.16     5.22
# 10   2022 Iowa                       4.68             4.67     4.16     5.22
# 11   2022 Navy                       4.68             4.67     4.16     5.22
# 12   2023 Air Force                  4.68             4.67     4.16     5.22
# 13   2023 Navy                       4.68             4.67     4.16     5.22
# 14   2024 Air Force                  4.68             4.67     4.16     5.22
# 15   2024 Army                       4.68             4.67     4.16     5.22
# 16   2024 Clemson                    4.68             4.67     4.16     5.22
# 17   2024 Navy                       4.68             4.67     4.16     5.22
# 18   2025 Air Force                  4.68             4.67     4.16     5.22
# 19   2025 Army                       4.68             4.67     4.16     5.22
# 20   2025 Navy                       4.68             4.67     4.16     5.22
# 21   2021 Delaware                   4.79             4.77     4.27     5.31
# 22   2021 New Mexico State           4.79             4.77     4.27     5.31
# 23   2021 North Carolina             4.79             4.77     4.27     5.31
# 24   2021 Oregon                     4.79             4.77     4.27     5.31
# 25   2021 Wyoming                    4.79             4.77     4.27     5.31

# Create the supplemental leaderboard figure for the stoch vol model
stoch_vol_var_season_samples <- as.data.frame(transfer_stoch_vol_fit, 
                                             pars = "lp__", include = FALSE) |>
  as_tibble() |>
  dplyr::select(matches("^var_seasons"))

stoch_vol_team_variance_samples <- stoch_vol_var_season_samples |>
  pivot_longer(cols = everything(),
               names_to = "variance_index",
               values_to = "value") |>
  mutate(season_team_index = str_remove_all(variance_index, 
                                            "(var_seasons\\[)|(\\])")) |>
  separate_wider_delim(season_team_index, delim = ",",
                       names = c("season", "team_id")) |>
  # Convert the season back 
  mutate(season = as.numeric(season) + 2014) |>
  left_join(team_ids, by = "team_id") |>
  dplyr::select(-c(variance_index, team_id))

stoch_vol_top_school_inno_var <- stoch_vol_team_variance_samples |>
  filter(team_name != "FCS") |>
  mutate(value = sqrt(value)) |>
  group_by(season, team_name) |>
  summarize(posterior_mean = mean(value), 
            posterior_median = median(value),
            # 80% credible interval:
            lower_10 = quantile(value, 0.1),
            upper_90 = quantile(value, 0.9),
            .groups = "drop") |>
  slice_max(order_by = posterior_median, n = 10) |>
  mutate(team_season = paste0(team_name, " (", season, ")"),
         team_season = fct_reorder(team_season, posterior_median)) |>
  ggplot(aes(x = team_season)) +
  geom_point(aes(y = posterior_median)) +
  geom_errorbar(aes(ymin = lower_10, ymax = upper_90)) +
  coord_flip() +
  labs(y = "Team-level innovation standard deviation") +
  theme_light() +
  theme(axis.title.y = element_blank())
cowplot::save_plot("figs/stoch-vol-transfer-model-leaders.pdf", 
                   stoch_vol_top_school_inno_var)

