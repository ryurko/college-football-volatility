# PURPOSE: Create version of transfer datasets w/ counts centered relative to
#          each year, including the average number of transfers each year as 
#          a variable (but this does not interact that average w/ NIL era)

library(tidyverse)

# Load the model list data ------------------------------------------------

# The games dataset constructed for the baseline model 
bayes_state_space_data <- read_rds("data/stan_model/input/fbs_201425_state_space.rds")

# Create the team level transfer data -------------------------------------

games_data <- read_csv("data/games/fbs_201425_model_data.csv")

game_teams <- games_data |>
  dplyr::select(-c(season, week, game_id, is_home_field, 
                   score_diff, season_index)) |>
  colnames()

team_roster_summary <- read_csv("data/rosters/team_roster_summary_1325.csv")

# Which teams are not in the roster summary:
setdiff(game_teams, team_roster_summary$school)
# [1] "FCS"

# Now convert all FCS teams to simply FCS with the simplest thing to be an 
# average of the number of transfers (that way it tries to be representative
# of the average FCS team)

# Need the original data for this:
cfb_games <- read_csv("data/games/fbs_201425.csv")
fcs_teams <- unique(c(cfb_games |>
                        filter(away_division == "fcs") |>
                        pull(away_team) |>
                        unique(),
                      cfb_games |>
                        filter(home_division == "fcs") |>
                        pull(home_team) |>
                        unique()))

setdiff(fcs_teams, team_roster_summary$school)
# character(0)

# Create the FCS team summary that is based on the averages
fcs_roster_summary <- team_roster_summary |>
  filter(school %in% fcs_teams) |>
  # Just so I don't need to add this later
  mutate(school = "FCS") |>
  group_by(school, season) |>
  summarize(roster_size = mean(roster_size, na.rm = TRUE),
            n_return = mean(n_return, na.rm = TRUE),
            n_transfer = mean(n_transfer, na.rm = TRUE),
            n_freshmen = mean(n_freshmen, na.rm = TRUE),
            .groups = "drop")
# Nice looking....


# Center the transfer counts for each year --------------------------------

# What does the distribution of transfers look like for each year?
library(ggridges)
full_team_summary <- team_roster_summary |>
  filter(school %in% game_teams) |>
  bind_rows(fcs_roster_summary)

# Visualize the distribution of transfers each year with the mean displayed:
full_team_summary |>
  ggplot(aes(x = n_transfer, y = as.factor(season))) +
  geom_density_ridges(
    rel_min_height = 0.005,
    quantile_lines = TRUE,
    vline_color = "red",
    fill = NA,
    quantile_fun = mean,
    from = 0
  ) +
  #scale_x_continuous(limits = c(0, NA), expand = c(0, 0)) +
  theme_light()

# This is probably the best... should save later to use for paper
transfer_boxplot <- full_team_summary |>
  ggplot(aes(x = as.factor(season), y = n_transfer)) +
  geom_boxplot(
    fill = NA,
    color = "black",
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    color = "red",
    size = 2
  ) +
  theme_light() +
  labs(x = "Season", y = "Number of incoming transfers")
cowplot::save_plot("figs/n_transfers_boxplot.pdf", transfer_boxplot)
# So starting in 2021, transfers is going up every year... let's get the
# average number of transfers in a season as a feature, then get each team's 
# value relative to that...

# Average transfers in each year:
season_transfer_summary <- full_team_summary |>
  group_by(season) |>
  summarize(ave_transfers = mean(n_transfer), .groups = "drop")

# Get this value as a vector starting in 2015 for the model:
ave_transfers_vals <- season_transfer_summary$ave_transfers[-1]

# Create the wide matrix version of centered transfered counts
team_centered_transfer_season <- full_team_summary |>
  left_join(season_transfer_summary, by = "season") |>
  mutate(centered_transfers = n_transfer - ave_transfers) |>
  dplyr::select(school, season, centered_transfers) |>
  pivot_wider(id_cols = c("season"),
              names_from = school,
              values_from = centered_transfers,
              values_fill = NA) |>
  arrange(season)

# Fix the NAs for Kennesaw State:
team_centered_transfer_season$`Kennesaw State`[1:5] <-
  (-1 * season_transfer_summary$ave_transfers[1:5])
any(is.na(team_centered_transfer_season))
# [1] FALSE

# Make the matrix version of this:
transfer_matrix <- team_centered_transfer_season |>
  # Drop the first row since starting with transfers going into 2015:
  filter(season > 2014) |>
  # Get the columns in the right order:
  dplyr::select(all_of(game_teams)) |>
  as.matrix()

# Add the transfer_matrix to the model data list:
centered_transfer_state_space_data <- bayes_state_space_data
centered_transfer_state_space_data$X_transfers <- transfer_matrix

# And an indicator vector denoting if the year falls in the NIL era:
centered_transfer_state_space_data$X_nil_era <- team_centered_transfer_season |>
  filter(season > 2014) |>
  mutate(is_nil_era = as.numeric(season >= 2021)) |>
  pull(is_nil_era)

# Add the average transfer counts to each year:
centered_transfer_state_space_data$X_ave_transfers <- ave_transfers_vals

# Save the input data:
write_rds(centered_transfer_state_space_data, 
          file = "data/stan_model/input/fbs_centered_transfer_201425.rds")

