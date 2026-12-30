//
// PURPOSE: Stan file for fitting Bayesian state-space model w/ transfer data 
//          and stoch vol together (dropping NIL indicator)
//

data{
  // Set-up the context in terms of dataset size
  int<lower = 1> N_games_train; 
  int<lower = 1> N_games_test; 
  int<lower = 1> N_teams;
  // Need at least 2 seasons of data here
  int<lower = 2> N_seasons;
  // Response vectors
  vector[N_games_train] y_train;
  vector[N_games_test] y_test;
  // Design matrices
  matrix[N_games_train, N_teams] X_train_teams; 
  vector[N_games_train] X_train_home_field;
  matrix[N_games_test, N_teams] X_test_teams; 
  vector[N_games_test] X_test_home_field;
  // Innovation variance design matrix:
  matrix[N_seasons - 1, N_teams] X_train_transfers;
  matrix[1, N_teams] X_test_transfers;
  // Season vector:
  array[N_games_train] int<lower=1, upper=N_seasons> season;
}

// The parameters accepted by the model
parameters {
  // Matrix of team coefficients
  matrix[N_seasons, N_teams] thetas;
  // Home field coefficient
  real beta_home;
  // Game-level variance
  real<lower = 0> sigma_games;
  // Team-level variance to start
  real<lower = 0> sigma_teams;
    // Season-level innovation variance vector
  array[N_seasons - 1] real<lower=0> inno_var_seasons;
  // Prior for season level variance change
  real<lower = 0> sigma_season_change;
  // Slope for transfers
  real alpha_transfers;
  // Autoregressive parameter
  real<lower = 0, upper = 1> gamma;
  // Home field variance prior
  real<lower = 0> sigma_home;
}

transformed parameters {
  matrix<lower = 0>[N_seasons - 1, N_teams] var_seasons;

  // Season innovation variance
  for (j in 1:N_teams) {
    for (s in 1:(N_seasons - 1)) {
      var_seasons[s, j] = exp(log(inno_var_seasons[s]) + alpha_transfers * X_train_transfers[s, j]);
    }
  }
}

// The state-space model
model {
  
  // Game level data
  for (i in 1:N_games_train) {
    y_train[i] ~ normal(beta_home * X_train_home_field[i] + dot_product(X_train_teams[i], thetas[season[i]]), sigma_games);
  }

  // Team ratings - starting with initial season:
  for (j in 1:N_teams) {
    thetas[1, j] ~ normal(0, sigma_teams);
    // Autoregressive model:
    for (s in 2:N_seasons) {
      thetas[s, j] ~ normal(gamma * thetas[s - 1, j], sqrt(var_seasons[s - 1, j]));
    }
  }
  
    // Season innovation variance
  log(inno_var_seasons[1]) ~ normal(0, sigma_season_change);
  for (s in 2:(N_seasons - 1)) {
    log(inno_var_seasons[s]) ~ normal(log(inno_var_seasons[s - 1]), sigma_season_change);
  }
  

  
  // Priors:
  beta_home ~ normal(0, sigma_home);
  sigma_games ~ normal(0, 5);
  sigma_teams ~ normal(0, 5);
  sigma_season_change ~ normal(0, 5);
  sigma_home ~ normal(0, 5);
  alpha_transfers ~ normal(0, 1.5);
  gamma ~ uniform(0, 1);
  
}

// Compute test season predictions
generated quantities {
  
  // First get the new innovation variance
  real new_log_var = normal_rng(log(inno_var_seasons[N_seasons - 1]), sigma_season_change);
 
  vector[N_teams] new_var_season;
  vector[N_teams] new_ratings;

  for (j in 1:N_teams) {
    // First get the new innovation variance
    new_var_season[j] = exp(new_log_var + alpha_transfers * X_test_transfers[1, j]);
    // Go through each team, sampling from the final season rating
    new_ratings[j] = normal_rng(gamma * thetas[N_seasons, j], sqrt(new_var_season[j]));  
  }

  // Next get the 
  vector[N_games_test] mu;
  vector[N_games_test] log_lik;
  
  
  for(g in 1:N_games_test) {
    // Get the conditional expectation of the game distribution
    mu[g] = beta_home * X_test_home_field[g] + dot_product(X_test_teams[g], new_ratings);
    
    // Compute the log-likelihood
    log_lik[g] = normal_lpdf(y_test[g] | mu[g], sigma_games);
  }
}

