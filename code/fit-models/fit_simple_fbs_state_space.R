# PURPOSE: Fit naive Bayesian state space model following classic
#          Glickman & Stern model for score differential (w/ home field adv)

library(tidyverse)
library(rstan)

# Load the model list data ------------------------------------------------

bayes_state_space_data <- read_rds("data/stan_model/input/fbs_201425_state_space.rds")

# Fit initial model -------------------------------------------------------

bayes_state_space_fit <- stan(file = "code/sandbox/ryurko/simple_state_space.stan", 
                              data = bayes_state_space_data, 
                              chains = 4, iter = 2500 * 2, 
                              cores = 4,
                              seed = 2025)

# Woo - no divergences!

write_rds(bayes_state_space_fit, "data/stan_model/output/simple_fit_201425.rds",
          compress = "gz")


# # Check loo ---------------------------------------------------------------
# 
# library(loo)
# 
# log_lik_simple <- extract_log_lik(bayes_state_space_fit, merge_chains = FALSE)
# r_eff <- relative_eff(exp(log_lik_simple), cores = 4)
# loo_simple <- loo(log_lik_simple, r_eff = r_eff, cores = 4)
# print(loo_simple)
# 
# # Computed from 10000 by 9003 log-likelihood matrix.
# # 
# #          Estimate    SE
# # elpd_loo -37660.5  69.9
# # p_loo       870.3  12.6
# # looic     75321.1 139.8
# # ------
# #   MCSE of elpd_loo is 0.4.
# # MCSE and ESS estimates assume MCMC draws (r_eff in [0.4, 1.6]).
# # 
# # All Pareto k estimates are good (k < 0.7).
# # See help('pareto-k-diagnostic') for details.
# 
# # Nice - no issues with this now...

