# PURPOSE: Fit different versions of transfer state space models

library(tidyverse)
library(rstan)

# Start with aggregate transfer level information -------------------------

# Load the input data:
transfer_state_space_data <- 
  read_rds("data/stan_model/input/fbs_transfer_201425.rds")

transfer_state_space_fit <- 
  stan(file = "code/sandbox/ryurko/fbs_transfers_state_space_model.stan", 
       data = transfer_state_space_data, 
       chains = 4, iter = 2500 * 2,
       cores = 4,
       seed = 2021)
# no divergences!

write_rds(transfer_state_space_fit, 
          "data/stan_model/output/fbs_transfers_fit_25.rds",
          compress = "gz")


# Now the stochastic volatility extension version -------------------------

transfer_stoch_vol_fit <- 
  stan(file = "code/sandbox/ryurko/fbs_transfers_stoch_vol_fit.stan", 
       data = transfer_state_space_data, 
       chains = 4, iter = 2500 * 2,
       cores = 4,
       seed = 2021)
# no divergences!

write_rds(transfer_stoch_vol_fit, 
          "data/stan_model/output/fbs_transfers_stoch_vol_fit_25.rds",
          compress = "gz")

# Version with the team prior rating included -----------------------------

rating_state_space_fit <- 
  stan(file = "code/sandbox/ryurko/fbs_prior_strength_state_space_model.stan", 
       data = transfer_state_space_data, 
       chains = 4, iter = 2500 * 2,
       cores = 4,
       seed = 2021)
# no divergences!

write_rds(rating_state_space_fit, 
          "data/stan_model/output/fbs_rating_fit_25.rds",
          compress = "gz")


# Fit a version which has an interaction between rating and NIL -----------
rm(transfer_state_space_fit)
rm(rating_state_space_fit)

rating_nil_state_space_fit <- 
  stan(file = "code/sandbox/ryurko/fbs_strength_nil_inter_state_space_model.stan", 
       data = transfer_state_space_data, 
       chains = 4, iter = 2500 * 2,
       cores = 4,
       seed = 2021)
# no divergences!

write_rds(rating_nil_state_space_fit, 
          "data/stan_model/output/fbs_rating_nil_inter_fit_25.rds",
          compress = "gz")

# Next the position level -------------------------------------------------
rm(transfer_state_space_data)

# Load the input data:
position_transfer_state_space_data <- 
  read_rds("data/stan_model/input/fbs_position_transfer_201425.rds")

position_transfer_state_space_fit <- 
  stan(file = "code/sandbox/ryurko/fbs_position_transfers_state_space_model.stan", 
       data = position_transfer_state_space_data, 
       chains = 4, iter = 2500 * 2,
       cores = 4,
       seed = 2021)
# wooo! also no divergences!

write_rds(position_transfer_state_space_fit, 
          "data/stan_model/output/fbs_position_transfers_fit_25.rds",
          compress = "gz")


# Get the centered version ------------------------------------------------
rm(position_transfer_state_space_data)

# Load the input data:
centered_transfer_state_space_data <- 
  read_rds("data/stan_model/input/fbs_centered_transfer_201425.rds")

centered_transfer_state_space_fit <- 
  stan(file = "code/sandbox/ryurko/fbs_centered_transfers_state_space_model.stan", 
       data = centered_transfer_state_space_data, 
       chains = 4, iter = 2500 * 2,
       cores = 4,
       seed = 2021)
# no divergences!

write_rds(centered_transfer_state_space_fit, 
          "data/stan_model/output/fbs_centered_transfers_fit_25.rds",
          compress = "gz")

