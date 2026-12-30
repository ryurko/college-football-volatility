//
// PURPOSE: Stan file for fitting Bayesian state-space model w/ transfer data 
//          and stoch vol together (dropping NIL indicator)
//

data{
  // Set-up the context in terms of dataset size
  int<lower = 1> N_games; 
  int<lower = 1> N_teams;
  // Need at least 2 seasons of data here
  int<lower = 2> N_seasons;
  // Response vectors
  vector[N_games] y;
  // Design matrices
  matrix[N_games, N_teams] X_teams; 
  vector[N_games] X_home_field;
  // Innovation variance design matrix:
  matrix[N_seasons - 1, N_teams] X_transfers;
  // Season vector:
  array[N_games] int<lower=1, upper=N_seasons> season;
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
      var_seasons[s, j] = exp(log(inno_var_seasons[s]) + alpha_transfers * X_transfers[s, j]);
    }
  }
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



