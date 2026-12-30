# PURPOSE: Create the figure illustrating the difference between 
#          Clemson and Indiana entering the 2024 season

library(tidyverse)

# Load the aggregate results first ----------------------------------------

# Need the model data:
transfer_state_space_data <- 
  read_rds("data/stan_model/input/fbs_transfer_201425.rds")

# Now the model results:
transfer_state_space_fit <- 
  read_rds("data/stan_model/output/fbs_transfers_fit_25.rds")

# Process and examine posteriors ------------------------------------------

transfer_model_samples <- as.data.frame(transfer_state_space_fit, 
                                        pars = "lp__", include = FALSE) |>
  as_tibble()

# Now look at the school-level parameters
transfer_var_season_samples <- transfer_model_samples |>
  dplyr::select(contains("var_seasons"))
# Index is such that the row is the season (starting w/ 2015) and the column
# is the team index

# Follow the same code as the ratings example:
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
  # Convert the season back (hard code for now)
  mutate(season = as.numeric(season) - 1 + 2015) |>
  left_join(team_ids, by = "team_id") |>
  dplyr::select(-c(variance_index, team_id))


# Visualize the impact of variance difference -----------------------------

# Want a plot that shows that shows the difference between Clemson and 
# Indiana entering 2024

example_school_sd <- transfer_team_variance_samples |>
  filter(team_name %in% c("Indiana", "Clemson"),
         season == 2024) |>
  mutate(value = sqrt(value)) |>
  group_by(season, team_name) |>
  summarize(posterior_mean = mean(value), 
            posterior_median = median(value),
            # 80% credible interval:
            lower_10 = quantile(value, 0.1),
            upper_90 = quantile(value, 0.9),
            .groups = "drop")
# # A tibble: 2 × 6
#     season team_name posterior_mean posterior_median lower_10 upper_90
#       <dbl> <chr>              <dbl>            <dbl>    <dbl>    <dbl>
#   1   2024 Clemson             4.68             4.67     4.16     5.22
#   2   2024 Indiana             9.00             8.94     7.97    10.1 

transfer_gamma_val <- transfer_model_samples |>
  dplyr::select(contains("gamma"))  |>
  summarize(posterior_mean = mean(gamma), 
            posterior_median = median(gamma),
            # 80% credible interval:
            lower_10 = quantile(gamma, 0.1),
            upper_90 = quantile(gamma, 0.9),
            .groups = "drop")

ex_team_ratings <- transfer_model_samples |>
  dplyr::select(contains("thetas")) |>
  pivot_longer(cols = everything(),
               names_to = "parameter_index",
               values_to = "value") |>
  mutate(season_team_index = str_remove_all(parameter_index, 
                                            "(thetas\\[)|(\\])")) |>
  separate_wider_delim(season_team_index, delim = ",",
                       names = c("season", "team_id")) |>
  # Convert the season back (hard code for now)
  mutate(season = as.numeric(season) - 1 + 2014) |>
  left_join(team_ids, by = "team_id") |>
  dplyr::select(-c(parameter_index, team_id)) |>
  filter(team_name %in% c("Clemson", "Indiana"),
         # Use their 2023 ratings:
         season == 2023) |>
  group_by(team_name) |>
  summarize(posterior_mean = mean(value), 
            posterior_median = median(value),
            # 80% credible interval:
            lower_10 = quantile(value, 0.1),
            upper_90 = quantile(value, 0.9),
            .groups = "drop")
ex_team_ratings
# A tibble: 2 × 5
  # team_name posterior_mean posterior_median lower_10 upper_90
  #   <chr>              <dbl>            <dbl>    <dbl>    <dbl>
  # 1 Clemson            14.2             14.2      9.88    18.3 
  # 2 Indiana             1.05             1.04    -3.89     6.05

# Create a graph displaying the impact in a few steps:

# Get the colors for indiana and clemson:
team_color_info <- cfbfastR::cfbd_team_info(only_fbs = FALSE) |>
  filter(!is.na(conference)) |>
  dplyr::select(school, conference, color)
ind_color <- team_color_info |>
  filter(school == "Indiana") |>
  pull(color)
clem_color <- team_color_info |>
  filter(school == "Clemson") |>
  pull(color)

# Setup a table with the ratings, before generating the Gaussian to display
ex_team_points <- tibble(rating = c(1.04, 1.04 * 0.859,
                                    14.2, 14.2 * 0.859),
                         school = c("Indiana", "Indiana", "Clemson", "Clemson"),
                         season = c(2023, 2024, 2023, 2024))

library(ggridges)
set.seed(2024)
ex_team_samples <- tibble(rating = rnorm(100000, mean = 1.04 * 0.859,
                                         sd = 8.94)) |>
  mutate(season = 2024, school = "Indiana") |>
  bind_rows({
    tibble(rating = rnorm(100000, mean = 14.2 * 0.859,
                          sd = 4.67)) |>
      mutate(season = 2024, school = "Clemson")
  })

# Create the combine plot (using the posterior )
combined_plot <- ex_team_points |>
  ggplot(aes(x = rating, y = season, color = school, group = school)) +
  geom_line(linetype = "dashed") +
  geom_density_ridges(
    data = ex_team_samples,
    aes(x = rating, y = season, color = school, group = school),
    fill = NA,
    rel_min_height = 0.01,
    inherit.aes = FALSE
  ) +
  geom_point(size = 5) +
  scale_color_manual(values = c(clem_color, ind_color)) +
  scale_x_continuous(limits = c(-30, 30)) +
  scale_y_continuous(limits = c(2023, 2024.5),
                     breaks = c(2023, 2024)) +
  labs(x = "Team rating", y = "Season") +
  theme_bw() +
  theme(legend.title = element_blank(),
        legend.position = "inside",
        legend.position.inside = c(.2, .2))

cowplot::save_plot("figs/indiana-clemson-comp.pdf", 
                   combined_plot, base_asp = 1.67)

