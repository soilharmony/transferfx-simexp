// gammareg-leftcens.stan
// STAN model for TF on left-censored gamma-distributed soil descriptors
// with help from Gemini

data {
  // observed variables (= LoD for censored observations)
  int<lower=0> N;     // number of observations
  array[N] real<lower=0> x_obs_c; 
  array[N] real<lower=0> y_obs_c; 
  // censoring indicators: 1 = left-censored, 0 = uncensored
  array[N] int<lower=0, upper=1> x_obs_ci; 
  array[N] int<lower=0, upper=1> y_obs_ci;
  
  // new observations in the validation data
  int<lower=0> N_val;
  array[N_val] real<lower=0> x_obs_c_val; 
  array[N_val] int<lower=0, upper=1> x_obs_ci_val; 
}

transformed data {
  // N_cen_x: number of observations with censored value for predictor
  int<lower=0> N_cen_x = sum(x_obs_ci);  // calibration dataset

  // Precompute constant log-Jacobian once
  real log_jac_x = 0;
  for (i in 1:N) {
    if (x_obs_ci[i] == 1) {
      log_jac_x += log(x_obs_c[i]);
    }
  }
}

parameters {
  // censored predictor
  real<lower=0> mu_x;
  real<lower=0> cv_x;
  // latent variables on [0, 1] scale for left-censored predictors
  // transform them to [0, LoD] scale, which is why log_jac_x is necessary
  // (change-of-variables)
  vector<lower=0, upper=1>[N_cen_x] x_cen_raw;
  
  // gamma-GLM regression model
  real<lower=0> shape;
  real beta0;
  real<lower=0> beta1;
}

transformed parameters {
  // latent censored predictor
  real<lower=0> shape_x = inv_square(cv_x);
  real<lower=0> rate_x  = shape_x / mu_x;
  
  // reconstruct full predictor vector (observed + scaled latent values)
  vector<lower=0>[N] x_full;
  {
    int cen_idx = 1;
    for (i in 1:N) {
      if (x_obs_ci[i] == 0) {
        x_full[i] = x_obs_c[i];
      } else {
        // scale x_cen_raw (0, 1) to x_full (0, LoD):
        x_full[i] = x_obs_c[i] * x_cen_raw[cen_idx];
        cen_idx += 1;
      }
    }
  }
}

model {
  // prior on latent predictor
  // simulation DGM: mu_x = 1, cv_x = .5
  mu_x ~ lognormal(0, 2);
  cv_x ~ lognormal(0, 1);
  
  // prior on gamma-GLM parameters
  beta0 ~ normal(0, 10);
  beta1 ~ normal(1, .5);
  shape ~ lognormal(0, 1);
  
  // latent predictor prior + precomputed constant Jacobian
  x_full ~ gamma(shape_x, rate_x);
  target += log_jac_x; // optional: keeps target exact, 0 runtime cost

  // outcome model: gamma-GLM on x_full as predictor
  vector[N] mu = exp(beta0 + beta1 * log(x_full));
  for (i in 1:N) {
    if (y_obs_ci[i] == 0) {
      y_obs_c[i] ~ gamma(shape, shape / mu[i]);
    } else {
      target += gamma_lcdf(y_obs_c[i] | shape, shape / mu[i]);
    }
  }
}

generated quantities {
  array[N_val] real<lower=0> mu_new; // mean for the posterior prediction
  array[N_val] real<lower=0> y_new_rep; // posterior predictive draws

  for (i in 1:N_val) {
    real x_val_imp;
    if (x_obs_ci_val[i] == 0) {
      // Uncensored predictor: use observed value directly
      x_val_imp = x_obs_c_val[i];
    } else {
      // Censored predictor (x <= LoD): rejection sampling
      // sample from Gamma(shape_x, rate_x) until we get a value below the LoD
      real x_draw = gamma_rng(shape_x, rate_x);
      while (x_draw > x_obs_c_val[i]) {
        x_draw = gamma_rng(shape_x, rate_x);
      }
      x_val_imp = x_draw;
    }

    // posterior predictive mean and draw
    mu_new[i]    = exp(beta0 + beta1 * log(x_val_imp));
    y_new_rep[i] = gamma_rng(shape, shape / mu_new[i]);
  }
}
