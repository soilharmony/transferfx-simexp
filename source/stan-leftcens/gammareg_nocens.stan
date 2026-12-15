// gammareg-nocens.stan
// STAN model for TF on left-censored gamma-distributed soil descriptors

// the left-censoring in the outcome and predictor is treated by "imputing"
// LOD/2 and treat the data as uncensored (common approach but not 
// statistically sound, just to demonstrate it)

data {
  // observed variables (= LoD for censored observations)
  int<lower=0> N;     // number of observations
  vector<lower=0>[N] x_obs_c; 
  vector<lower=0>[N] y_obs_c; 
  // logical censoring indicators: 1 = left-censored, 0 = uncensored
  array[N] int<lower=0, upper=1> x_obs_ci; 
  array[N] int<lower=0, upper=1> y_obs_ci;
  
  // new observations in the validation data
  int<lower=0> N_val;
  vector<lower=0>[N_val] x_obs_c_val;
  array[N_val] int<lower=0, upper=1> x_obs_ci_val;
}

transformed data {
  // replace outcome and predictor with LOD/2 when censored
  vector<lower=0>[N] x_obs_c_imp;
  vector<lower=0>[N] y_obs_c_imp;
  for (i in 1:N) {
    if (x_obs_ci[i] == 1) {
      x_obs_c_imp[i] = x_obs_c[i] / 2;
    } else {
      x_obs_c_imp[i] = x_obs_c[i];
    }
    
    if (y_obs_ci[i] == 1) {
      y_obs_c_imp[i] = y_obs_c[i] / 2;
    } else {
      y_obs_c_imp[i] = y_obs_c[i];
    }
  }
  
  // validation data: replace predictor with LOD/2 when censored
  vector<lower=0>[N_val] x_obs_c_val_imp;
  for (i in 1:N_val) {
    if (x_obs_ci_val[i] == 1) {
      x_obs_c_val_imp[i] = x_obs_c_val[i] / 2;
    } else {
      x_obs_c_val_imp[i] = x_obs_c_val[i];
    }
  }
}

parameters {
  // gamma-GLM regression model
  real<lower=0> shape;
  real beta0;
  real<lower=0> beta1;
}

transformed parameters {
  // NA
}

model {
  // prior on gamma-GLM parameters
  beta0 ~ normal(0, 2);
  beta1 ~ normal(1, .5);
  shape ~ lognormal(0, 1);
  
  // outcome model: gamma-GLM on x_obs_c_imp as predictor
  // x_obs_c_imp is imputed as LOD/2 for censored observations
  vector[N] mu = exp(beta0 + beta1 * log(x_obs_c_imp));
  y_obs_c_imp ~ gamma(shape, shape ./ mu);
}

generated quantities {
  vector[N_val] mu_new;
  array[N_val] real<lower=0> y_new_rep;
  
  // vectorized mean and posterior predictive draws
  mu_new = exp(beta0 + beta1 * log(x_obs_c_val_imp));
  y_new_rep = gamma_rng(shape, shape ./ mu_new);
}
