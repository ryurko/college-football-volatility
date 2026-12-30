//
// PURPOSE: Stan file for fitting Bayesian state-space model w/ stochastic volatility extension 
//

data{
  // Set-up the context in terms of dataset size
  int<lower = 1> N_games; 
  int<lower = 1> N_teams;
  // Need at least 2 seasons of data here
  int<lower = 2> N_seasons;
  // Response vector
  vector[N_games] y;
  // Design matrix
  matrix[N_games, N_teams] X_teams; 
  vector[N_games] X_home_field;
  // Season vector:
  int<lower = 1, upper = N_seasons> season[N_games];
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
  real<lower = 0> var_seasons[N_seasons - 1];
  // Prior for season level variance change
  real<lower = 0> sigma_season_change;
  // Autoregressive parameter
  real<lower = 0, upper = 1> gamma;
  // Home field variance prior
  real<lower = 0> sigma_home;
}

// The state-space model
model {
  // Game level data
  for (i in 1:N_games) {
    y[i] ~ normal(beta_home * X_home_field[i] + dot_product(X_teams[i], thetas[season[i]]), sigma_games);
  }
  
  
  // Team ratings - starting with initial season:
  for (j in 1:N_teams) {
    thetas[1, j] ~ normal(0, sigma_teams);
    // Autoregressive model:
    for (s in 2:N_seasons) {
      thetas[s, j] ~ normal(gamma * thetas[s - 1, j], sqrt(var_seasons[s - 1]));
    }
  }
  
  // Season innovation variance
  log(var_seasons[1]) ~ normal(0, sigma_season_change);
  for (s in 2:(N_seasons - 1)) {
    log(var_seasons[s]) ~ normal(log(var_seasons[s - 1]), sigma_season_change);
  }
  
  // Priors:
  beta_home ~ normal(0, sigma_home);
  sigma_games ~ normal(0, 5);
  sigma_teams ~ normal(0, 5);
  sigma_season_change ~ normal(0, 5);
  sigma_home ~ normal(0, 5);
  gamma ~ uniform(0, 1);
  
}
// Compute log likelihood for LOO
generated quantities {
  vector[N_games] mu;
  vector[N_games] log_lik;
  
  for(g in 1:N_games) {
    mu[g] = beta_home * X_home_field[g] + dot_product(X_teams[g], thetas[season[g]]);
    
    // Update total log likelihood
    log_lik[g] = normal_lpdf(y[g] | mu[g], sigma_games);
  }
}
