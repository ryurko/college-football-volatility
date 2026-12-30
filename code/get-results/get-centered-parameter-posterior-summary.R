# PURPOSE: Generate the parameter posterior summaries for Centered Model 3

library(tidyverse)

# Load the model results --------------------------------------------------

# Centered Model 3
centered_transfer_state_space_fit <- 
  read_rds("data/stan_model/output/fbs_centered_transfers_fit_25.rds")

# Process posteriors and grab relevant parameters -------------------------

centered_transfer_model_samples <- as.data.frame(centered_transfer_state_space_fit, 
                                        pars = "lp__", include = FALSE) |>
  as_tibble() |>
  dplyr::select(matches("(alpha)|(beta)|(sigma)|(gamma)"))

# Create summary:
centered_transfer_model_samples |>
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

# # A tibble: 9 × 5
#     term                posterior_mean posterior_median lower_10 upper_90
#     <chr>                        <dbl>            <dbl>    <dbl>    <dbl>
#   1 alpha                       3.84             3.84    3.73      3.96  
#   2 alpha_ave_transfers         0.0264           0.0262  0.00151   0.0511
#   3 alpha_nil                  -0.551           -0.548  -0.868    -0.233 
#   4 alpha_transfers             0.0517           0.0518  0.0351    0.0684
#   5 beta_home                   2.47             2.47    2.26      2.68  
#   6 gamma                       0.861            0.861   0.841     0.881 
#   7 sigma_games                14.9             14.9    14.8      15.1   
#   8 sigma_home                  4.08             3.47    1.71      7.29  
#   9 sigma_teams                12.1             12.0    11.0      13.2 