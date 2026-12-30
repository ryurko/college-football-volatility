# PURPOSE: Get the end of ESPN season rankings for each team

library(tidyverse)
library(cfbfastR)

# Get basic team info first -----------------------------------------------

team_info <- load_cfb_teams(fbs_only = FALSE) |>
  filter(!is.na(conference)) |>
  dplyr::select(team_id, school, conference, classification)

# Attempt to get ESPN's ratings -------------------------------------------

yearly_espn_ratings <- map_dfr(2013:2024,
                               function(year) {
                                 espn_ratings_fpi(year)
                               })
all(unique(yearly_espn_ratings$team_id) %in% team_info$team_id)
# [1] TRUE - miracle no. 1

# Clean the ESPN ratings, getting the team info names since those match the 
# other dataset and convert characters to numeric:
yearly_espn_ratings <- yearly_espn_ratings |>
  dplyr::select(year, team_id, team_abbreviation, fpi, fpi_rk) |>
  mutate(fpi = as.numeric(fpi),
         fpi_rk = as.numeric(str_extract(fpi_rk, "[:digit:]+"))) |>
  left_join(team_info, by = "team_id")

# Save this file:
write_csv(yearly_espn_ratings, "data/ratings/espn_team_fpi.csv")

