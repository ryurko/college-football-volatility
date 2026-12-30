# PURPOSE: Explore the roster transfer info for FBS schools, how it varies
#          by conference (this type of EDA will likely be for talks and paper)

library(tidyverse)
library(cfbfastR)

# Load the roster summary data --------------------------------------------

team_roster_summary <- read_csv("data/rosters/team_roster_summary_1325.csv")

team_info <- load_cfb_teams(fbs_only = FALSE) |>
  filter(!is.na(conference)) |>
  dplyr::select(school, team_id, conference, classification, color)

all(team_roster_summary$school %in% team_info$school)
# [1] FALSE - ugh
setdiff(team_roster_summary$school, team_info$school)
# [1] "Keiser University"                "Louisiana College"               
# [3] "Faulkner University"              "Virginia University Of Lynchburg"
# [5] "Indiana Wesleyan"                 "Kentucky Christian"              
# [7] "Taylor"                           "Laurinburg"                      
# [9] "Warner University"                "North American University"       
# [11] "St. Thomas University (Fl)"       "Little Rock"                     
# [13] "Florida Memorial University"      "Northwestern (IA)"               
# [15] "Webber International"             "Texas College"                   
# [17] "Point University"                 "Ave Maria University"            
# [19] "Georgetown College Kentucky"      "Cumberland (TN)"                 
# [21] "Texas Wesleyan"                   "BLUEFIELD"                       
# [23] "Langston University"     

# None of those look problematic... part of me wonders if I should only use
# FBS against FBS games and just drop FCS...

# Visualize number of transfers in FBS ------------------------------------

transfers_over_time <- team_roster_summary |>
  left_join(team_info, by = "school") |>
  filter(!is.na(conference),
         classification == "fbs") |>
  group_by(season) |>
  summarize(n_transfers = sum(n_transfer),
            ave_transfers = mean(n_transfer, na.rm = TRUE)) |>
  ggplot(aes(x = season, y = n_transfers)) +
  scale_x_continuous(breaks = 2014:2025) +
  geom_vline(xintercept = 2018,
             linetype = "dashed", color = "darkorange") +
  annotate(geom = "text", label = "Transfer portal\nlaunched Oct 2018",
           color = "darkorange", x = 2019.25, y = 750, size = 3) +
  geom_vline(xintercept = 2021,
             linetype = "dashed", color = "blue") +
  annotate(geom = "text", label = "Transfer rule change\nand NIL era begins",
           color = "blue", x = 2022.5, y = 750, size = 3) +
  geom_line() +
  labs(x = "Season", y = "Total number of FBS transfers\n(entering the season)") +
  theme_light()
cowplot::save_plot("figs/transfer_timeline_25.pdf", transfers_over_time)


# How does this look by conference? ---------------------------------------

conf_transfer_over_time <- team_roster_summary |>
  left_join(team_info, by = "school") |>
  filter(!is.na(conference),
         classification == "fbs") |>
  group_by(season, conference) |>
  summarize(n_transfers = sum(n_transfer),
            ave_transfers = mean(n_transfer, na.rm = TRUE)) |>
  ggplot(aes(x = season, y = n_transfers)) +
  scale_x_continuous(breaks = 2014:2025) +
  geom_vline(xintercept = 2018,
             linetype = "dashed", color = "darkorange") +
  geom_vline(xintercept = 2021,
             linetype = "dashed", color = "blue") +
  geom_line() +
  facet_wrap(~ conference, ncol = 3) +
  labs(x = "Season", y = "Total number of FBS transfers\n(entering the season)",
       caption = "Data courtesy of cfbfastR") +
  theme_light()
# Could be for paper - but ignore for talks
cowplot::save_plot("figs/transfer_timeline_conf_25.jpeg", 
                   conf_transfer_over_time, nrow = 4, ncol = 3)
# Need to fix the font size for this one

# Leaderboard in number of transfers? -------------------------------------

team_roster_summary |> 
  left_join(team_info, by = "school") |>
  filter(!is.na(conference),
         classification == "fbs") |>
  arrange(desc(n_transfer))

team_roster_summary |>
  left_join(team_info, by = "school") |>
  filter(!is.na(conference),
         classification == "fbs") |>
  group_by(school) |>
  summarize(n_transfers = sum(n_transfer, na.rm = TRUE)) |>
  arrange(desc(n_transfers))
# # A tibble: 138 × 2
# school           n_transfers
# <chr>                  <dbl>
#   1 Texas State              159
# 2 Charlotte                152
# 3 Colorado                 147
# 4 Houston                  131
# 5 SMU                      130
# 6 Western Kentucky         126
# 7 Marshall                 124
# 8 UCF                      122
# 9 Memphis                  118
# 10 Arkansas State           117

# Fewest?
team_roster_summary |>
  group_by(school) |>
  summarize(n_transfers = sum(n_transfer, na.rm = TRUE)) |>
  arrange(n_transfers)
# # A tibble: 374 × 2
# school                    n_transfers
# <chr>                           <dbl>
#   1 Adrian                              0
# 2 Air Force                           0
# 3 Allen                               0
# 4 American International              0
# 5 Assumption                          0
# 6 Augustana University (SD)           0
# 7 Ave Maria University                0
# 8 BLUEFIELD                           0
# 9 Bentley                             0
# 10 Bloomsburg                          0

# Relationship between incoming and departing -----------------------------

# Visualize the relationship between incoming and departing transfers, since
# that will probably be correlated and hard to tease apart:
transfer_in_out <- team_roster_summary |>
  left_join(team_info, by = "school") |>
  filter(!is.na(conference),
         classification == "fbs") |>
  ggplot(aes(x = n_transfer, y = n_dep_transfer)) +
  geom_point(alpha = 0.25) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              color = "red") +
  labs(x = "Number of incoming transfers",
       y = "Number of departing transfers") +
  coord_fixed() +
  theme_light()
cowplot::save_plot("figs/transfer_in_out.pdf", 
                   transfer_in_out)

# Yeah so pretty strong correlation...
team_roster_summary |>
  filter(!is.na(n_transfer), !is.na(n_dep_transfer)) |>
  dplyr::select(n_transfer, n_dep_transfer) |>
  cor()
# 0.8099038 - strong correlation, will not bother with teasing that apart


# Relationship between transfers and ranking change -----------------------

# Load the ESPN FPI data:
espn_fpi_data <- read_csv("data/ratings/espn_team_fpi.csv")

# Compute each team's FPI change from previous year to next:
espn_fpi_data <- espn_fpi_data |>
  group_by(school, team_id) |>
  arrange(year) |>
  mutate(fpi_change = ifelse(year == (lag(year) + 1),
                             # Higher FPI is better
                             fpi - lag(fpi), NA),
         fpi_rk_change = ifelse(year == (lag(year) + 1),
                                # Lower rank is better here
                                lag(fpi_rk) - fpi_rk, NA)) |>
  ungroup() |>
  arrange(school, year)

# How many schools does ESPN cover (it's not everyone)
length(unique(espn_fpi_data$team_id))
# [1] 135

# Join the team transfer data and visualize relationship between transfers
# and changes in FPI:
espn_rating_change_plot <- espn_fpi_data |>
  left_join(team_roster_summary, by = c("school", "year" = "season")) |>
  filter(!is.na(fpi_change)) |>
  ggplot(aes(x = n_transfer, y = fpi_change)) +
  geom_point(aes(color = year), alpha = 0.6) +
  #geom_smooth(method = "lm") +
  scale_color_viridis_c() +
  labs(x = "Number of incoming transfers",
       y = "Change in ESPN FPI rating from previous year",
       color = "Year") +
  theme_light() +
  theme(legend.position = "bottom",
        legend.key.width = unit(1, "cm"),
        legend.key.height = unit(.1, "cm"),
        legend.title = element_text(size = 8),
        legend.text = element_text(size = 6),
        axis.title = element_text(size = 8))
cowplot::save_plot("figs/espn_fpi_change.jpeg", espn_rating_change_plot)
# Nice plot that goes with preliminary model investigation

# Make NIL indicator version
espn_nil_change_plot <- espn_fpi_data |>
  left_join(team_roster_summary, by = c("school", "year" = "season")) |>
  filter(!is.na(fpi_change)) |>
  ggplot(aes(x = n_transfer, y = fpi_change)) +
  geom_point(aes(color = (year >= 2021)),
             alpha = 0.6) +
  #geom_smooth(method = "lm") +
  ggthemes::scale_color_colorblind(labels = c("2014-2020",
                                              "Transfer / NIL era")) +
  labs(x = "Number of incoming transfers",
       y = "Change in ESPN FPI rating from previous year") +
  theme_light() +
  theme(legend.position = c(.8, .3),
        legend.title = element_blank())
cowplot::save_plot("figs/espn_nil_change.jpeg", espn_nil_change_plot)

# Look at rank version
espn_rank_change_plot <- espn_fpi_data |>
  left_join(team_roster_summary, by = c("school", "year" = "season")) |>
  filter(!is.na(fpi_rk_change)) |>
  ggplot(aes(x = n_transfer, y = fpi_rk_change)) +
  geom_point(aes(color = year), alpha = 0.6) +
  #geom_smooth(method = "lm") +
  scale_color_viridis_c() +
  labs(x = "Number of incoming transfers",
       y = "Change in ESPN FPI ranking from previous year",
       color = "Year") +
  theme_light() +
  theme(legend.position = c(.8, .3))
cowplot::save_plot("figs/espn_fpi_rank_change.jpeg", espn_rank_change_plot)
# Effectively the same picture - so will just stick with FPI change rather
# than ranking for talks / papers


# Repeat for Massey ratings -----------------------------------------------

# Load the Massey ratings data:
massey_data <- read_csv("data/ratings/matched_massey.csv")

# Compute each team's FPI change from previous year to next:
massey_data <- massey_data |>
  filter(!is.na(team_id)) |>
  group_by(team_id) |>
  arrange(season) |>
  mutate(rat_change = ifelse(season == (lag(season) + 1),
                             # Higher rating is better
                             rating - lag(rating), NA),
         rank_change = ifelse(season == (lag(season) + 1),
                                # Lower rank is better here
                                lag(rank) - rank, NA)) |>
  ungroup() |>
  arrange(team, season)

# How many schools does Massey cover (it's not everyone)
length(unique(massey_data$team_id))
# [1] 134

# Join the team transfer data and visualize relationship between transfers
# and changes in Massey rating:
massey_rating_change_plot <- massey_data |>
  left_join(dplyr::select(team_info, school, team_id),
            by = "team_id") |>
  left_join(team_roster_summary, by = c("school", "season")) |>
  filter(!is.na(rat_change)) |>
  ggplot(aes(x = n_transfer, y = rat_change)) +
  geom_point(aes(color = season), alpha = 0.6) +
  scale_color_viridis_c() +
  labs(x = "Number of incoming transfers",
       y = "Change in Massey rating from previous year",
       color = "Year") +
  theme_light() +
  theme(legend.position = "bottom",
        legend.key.width = unit(1, "cm"),
        legend.key.height = unit(.1, "cm"),
        legend.title = element_text(size = 8),
        legend.text = element_text(size = 6),
        axis.title = element_text(size = 8))
cowplot::save_plot("figs/massey_change.pdf", massey_rating_change_plot)
# Nice plot that goes with preliminary model investigation

# Look at transfer counts by position -------------------------------------

team_position_summary <- read_csv("data/rosters/team_position_summary_1325.csv")

# First get the transfer counts by position:
position_transfer_counts <- team_position_summary |>
  left_join(team_info, by = "school") |>
  filter(!is.na(conference),
         classification == "fbs") |>
  group_by(position_group) |>
  summarize(n_transfers = sum(n_transfer, na.rm = TRUE),
            .groups = "drop") |>
  mutate(position_group = fct_reorder(position_group,
                                      n_transfers, .desc = TRUE)) |>
  ggplot(aes(x = position_group, y = n_transfers)) +
  geom_bar(stat = "identity", fill = "#6D6E71") +
  labs(x = "Position", y = "Number of total transfers") +
  theme_minimal()
cowplot::save_plot("figs/position_transfer_bars_25.jpeg", position_transfer_counts)

# And over time? Drop other for this

position_transfers_over_time <- team_position_summary |>
  left_join(team_info, by = "school") |>
  filter(!is.na(conference),
         classification == "fbs",
         position_group != "Other") |>
  group_by(position_group, season) |>
  summarize(n_transfers = sum(n_transfer),
            .groups = "drop") |>
  mutate(position_group = fct_relevel(position_group, "DB", "WR", "DL", "OL",
                                      "LB", "QB", "Backs", "ST", "TE")) |>
  ggplot(aes(x = season, y = n_transfers)) +
  scale_x_continuous(breaks = 2014:2025) +
  geom_vline(xintercept = 2018,
             linetype = "dashed", color = "darkorange") +
  # annotate(geom = "text", label = "Transfer portal\nlaunched Oct 2018",
  #          color = "darkorange", x = 2019.25, y = 750, size = 3) +
  geom_vline(xintercept = 2021,
             linetype = "dashed", color = "blue") +
  # annotate(geom = "text", label = "Transfer rule change\nand NIL era begins",
  #          color = "blue", x = 2022.5, y = 750, size = 3) +
  geom_line(aes(color = position_group)) +
  #ggthemes::scale_color_colorblind() +
  labs(x = "Season", y = "Total number of FBS transfers\n(entering the season)",
       caption = "Data courtesy of cfbfastR",
       color = "Position") +
  theme_light() +
  theme(legend.position = "bottom")
cowplot::save_plot("figs/position_transfer_timeline_25.jpeg", 
                   position_transfers_over_time)

# How does position level transfers relate to variance in ESPN changes
espn_rating_change_position_plot <- espn_fpi_data |>
  right_join(team_position_summary, by = c("school", "year" = "season")) |>
  filter(!is.na(fpi_change), 
         position_group != "Other") |>
  mutate(position_group = fct_relevel(position_group, "DB", "WR", "DL", "OL",
                                      "LB", "QB", "Backs", "ST", "TE")) |>
  ggplot(aes(x = n_transfer, y = fpi_change)) +
  geom_point(aes(color = year), alpha = 0.6) +
  facet_wrap(~position_group, ncol = 3) +
  scale_color_viridis_c() +
  labs(x = "Number of incoming transfers",
       y = "Change in ESPN FPI rating from previous year",
       color = "Year") +
  theme_light() +
  theme(legend.position = "bottom",
        legend.key.width = unit(1, "cm"))
cowplot::save_plot("figs/espn_fpi_position_change.jpeg", ncol = 2, nrow = 2,
                   espn_rating_change_position_plot)


