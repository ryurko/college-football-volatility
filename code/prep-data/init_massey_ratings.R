# PURPOSE: Get the Massey rankings for each season (following Bliss code)

library(tidyverse)


# Process each HTML page --------------------------------------------------

massey_rankings <- 
  map_dfr(13:24,
          function(year) {
            
            page_table <- rvest::read_html(paste0("data/ratings/raw_massey/massey",
                                                  year, "raw.htm")) |>
              rvest::html_table()
            page_table <- page_table[[2]] |>
              dplyr::filter(Team != "Correlation")
            if (any(colnames(page_table) == "Δ")) {
              page_table <- page_table |>
                dplyr::select(-c("Δ"))
            }
            
            page_table |>
              tidyr::separate(Team, sep = "(?<=[a-z])(?=[A-Z])", into = c("Team", "Conference")) |>
              tidyr::separate(Record, sep = "(?=[01]\\.)", into = c("Record", "Pct")) |>
              # Only select relevant columns with overall ranking:
              dplyr::select(Team, Conference, Record, Pct, Rat) |>
              dplyr::mutate(season = year + 2000,
                            # Add an order column to extract the rank from
                            rank = 1:n(),
                            rating = as.numeric(str_remove(
                              as.character(Rat), paste0("^", as.character(rank))
                            )))
          })

# Fix conference issue ----------------------------------------------------

# Unique conferences:
conferences <- setdiff(unique(massey_rankings$Conference), NA)
conference_pattern <- paste(conferences, collapse = "|")

# Fix some conference bugs:
massey_rankings <- massey_rankings |>
  # Used Gemini 2.5 Pro for this code...
  mutate(found_conference = str_extract(Team, conference_pattern),
         Conference = if_else(!is.na(found_conference), found_conference, Conference),
         Team = str_remove(Team, conference_pattern)) |>
  dplyr::select(-found_conference)


# Clean column names ------------------------------------------------------

massey_rankings <- massey_rankings |>
  # Can drop Rat
  dplyr::select(-Rat) |>
  janitor::clean_names()

# Save this to upload to ChatGPT / Gemini to perform record linkage
write_csv(massey_rankings, "data/ratings/unmatched_massey.csv")
# Save the table Massey teams:
massey_rankings |>
  dplyr::select(team, conference) |>
  distinct() |>
  write_csv("data/school_ids/massey_schools.csv")

# Load the team info to compare against
team_info <- cfbfastR::load_cfb_teams(fbs_only = FALSE) |>
  filter(!is.na(conference)) |>
  dplyr::select(team_id, school, alt_name1, alt_name2, alt_name3, conference, 
                classification) |>
  filter(classification == "fbs") |>
  dplyr::select(-classification)
write_csv(team_info, "data/school_ids/cfbfastr_team_ids.csv")


# Load Gemini output ------------------------------------------------------

# I asked Google Gemini 2.5 Pro the following:
# I have two tables of college football teams, the first table named `massey_schools.csv` has 2 columns: (1) `team`: name of college football team, and (2) `conference`: conference for the school in a specific year (note that a team might have multiple conferences due to conference realignment. I want to join this table with the second table named `cfbfastr_team_ids.csv`, which has six columns: (1) `team_id`: unique ID for each school, (2) `school`: one version of the school's name, (3) `alt_name1`: one alternative name for the school, (4) `alt_name2`: another alternative name, (5) `alt_name3`: another alternative name, and (6) `conference`: the most recent conference for the school.
# 
# Can you determine which values of the second table's `team_id` column correspond to each row of the first table?

# It said the following were not merged:
# The teams that could not be automatically matched are:
# FL Atlantic
# 
# SMU
# 
# BYU
# 
# WKU
# 
# Coastal Car
# 
# UAB
# 
# UTEP
# 
# UT San Antonio
# 
# Sam Houston St
# 
# Massachusetts

# Those seem like easy to fix...

# FUN FACT - it's wrong on where it couldn't match! See below, but it did find 
# the right id for most of the schools listed above! Very odd...

merged_ids <- read_csv("data/school_ids/gemini_merged_teams_with_ids.csv")
merged_ids |> filter(is.na(team_id))
# # A tibble: 10 × 4
# team          conference_massey team_id conference_cfbfastr
# <chr>         <chr>               <dbl> <chr>              
#   1 Mississippi   Southeastern           NA NA                 
# 2 Miami FL      Atlantic Coast         NA NA                 
# 3 FL Atlantic   Conference USA         NA NA                 
# 4 Kent          Mid-American           NA NA                 
# 5 Idaho         FBS Indep              NA NA                 
# 6 Massachusetts Mid-American           NA NA                 
# 7 Florida Intl  Conference USA         NA NA                 
# 8 Idaho         Sun Belt               NA NA                 
# 9 Massachusetts FBS Indep              NA NA                 
# 10 FL Atlantic   American Athletic      NA NA 

# Fix C Michigan error!
merged_ids <- merged_ids |>
  mutate(team_id = ifelse(team == "C Michigan", 2117, team_id))


massey_teams <- massey_rankings |>
  dplyr::select(team, conference) |>
  distinct() |>
  inner_join(merged_ids, by = c("team", "conference" = "conference_massey"))
massey_teams |> filter(is.na(team_id))
# # A tibble: 10 × 4
# team          conference        team_id conference_cfbfastr
# <chr>         <chr>               <dbl> <chr>              
#   1 Mississippi   Southeastern           NA NA                 
# 2 Miami FL      Atlantic Coast         NA NA                 
# 3 FL Atlantic   Conference USA         NA NA                 
# 4 Kent          Mid-American           NA NA                 
# 5 Idaho         FBS Indep              NA NA                 
# 6 Massachusetts Mid-American           NA NA                 
# 7 Florida Intl  Conference USA         NA NA                 
# 8 Idaho         Sun Belt               NA NA                 
# 9 Massachusetts FBS Indep              NA NA                 
# 10 FL Atlantic   American Athletic      NA NA 

# Yeah so that's the same

# Is there one ID per school name?
massey_teams |>
  filter(!is.na(team_id)) |>
  group_by(team) |>
  summarize(n_ids = length(unique(team_id))) |>
  arrange(desc(n_ids))
# # A tibble: 128 × 2
#     team           n_ids
#     <chr>          <int>
#   1 Air Force          1
# WOO nice that works

# Manually fix the missing schools:
massey_teams <- massey_teams |>
  mutate(team_id = 
           case_when(
             team == "Miami FL" ~ 2390,
             team == "Mississippi" ~ 145,
             team == "FL Atlantic" ~ 2226,
             team == "Kent" ~ 2309,
             team == "Massachusetts" ~ 113,
             team == "Florida Intl" ~ 2229,
             .default = team_id
           ))
# Idaho is not in the team info table for FBS... so ignore
massey_teams |> filter(is.na(team_id))
# # A tibble: 2 × 4
#     team  conference team_id conference_cfbfastr
#     <chr> <chr>        <dbl> <chr>              
#   1 Idaho FBS Indep       NA NA                 
#   2 Idaho Sun Belt        NA NA   

# Join to the rankings table and save:
massey_rankings <- massey_rankings |>
  left_join(dplyr::select(massey_teams, team, conference, team_id),
            by = c("team", "conference"))
massey_rankings |> filter(is.na(team_id))
# # A tibble: 5 × 8
#     team  conference record pct   season  rank rating team_id
#     <chr> <chr>      <chr>  <chr>  <dbl> <int>  <dbl>   <dbl>
#   1 Idaho FBS Indep  1-11   0.083   2013   119   4.32      NA
#   2 Idaho Sun Belt   1-10   0.091   2014   126   4.48      NA
#   3 Idaho Sun Belt   4-8    0.333   2015   114   5.29      NA
#   4 Idaho Sun Belt   9-4    0.692   2016    87   6.02      NA
#   5 Idaho Sun Belt   4-8    0.333   2017   115   6.49      NA
# Nice - save this!

write_csv(massey_rankings, "data/ratings/matched_massey.csv")


