# PURPOSE: Fit Bayesian state space model w/ stochastic volatility extension

library(tidyverse)
library(rstan)

# Load the model list data ------------------------------------------------

bayes_state_space_data <- read_rds("data/stan_model/input/fbs_201425_state_space.rds")

# Fit initial model -------------------------------------------------------

bayes_state_space_fit <- 
  stan(file = "code/sandbox/ryurko/stochastic_ext_state_space.stan", 
       data = bayes_state_space_data, 
       chains = 4, iter = 2500 * 2, 
       cores = 4,
       seed = 2025)

# NO DIVERGENCES!!!!

write_rds(bayes_state_space_fit, 
          "data/stan_model/output/stovol_fit_201425.rds",
          compress = "gz")

# Check loo ---------------------------------------------------------------

library(loo)

log_lik_ext <- extract_log_lik(bayes_state_space_fit, merge_chains = FALSE)
r_eff <- relative_eff(exp(log_lik_ext), cores = 4)
loo_ext <- loo(log_lik_ext, r_eff = r_eff, cores = 4)
print(loo_ext)

# Computed from 10000 by 9003 log-likelihood matrix.
# 
#          Estimate    SE
# elpd_loo -37661.8  69.9
# p_loo       874.6  12.7
# looic     75323.6 139.8
# ------
#   MCSE of elpd_loo is 0.3.
# MCSE and ESS estimates assume MCMC draws (r_eff in [0.4, 2.2]).
# 
# All Pareto k estimates are good (k < 0.7).
# See help('pareto-k-diagnostic') for details.

# Boom - no issues!