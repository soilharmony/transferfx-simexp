// gammareg-leftcens.stan
// STAN model for TF on left-censored gamma-distributed soil descriptors
// with help from Gemini

// the strategy as suggested by Hans in the brms issue is used to speed up
// computation time (here we need to apply it both on the predictor and on
// the outcome, but it's the same strategy as in the issue)
// https://github.com/paul-buerkner/brms/issues/1657
// this strategy with imputed values is much faster than using the CDF to 
// integrate out the censored predictor and outcome (> 20 times faster in 
// preliminary trials)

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
  // censoring index vector (predictor)
  int<lower=0> N_cen_x = sum(x_obs_ci); 
  int<lower=0> N_uncen_x = N - N_cen_x;
  array[N_cen_x] int<lower=0, upper=N> idx1_x;
  array[N_uncen_x] int<lower=0, upper=N> idx0_x;
  {
    int a = 1; int b = 1;
    for (i in 1:N) {
      if (x_obs_ci[i] == 0) {
        idx0_x[a] = i;
        a += 1;
      } else {
        idx1_x[b] = i;
        b += 1;
      }
    }
  }
  
  // censoring index vector (outcome)
  int<lower=0> N_cen_y = sum(y_obs_ci);
  int<lower=0> N_uncen_y = N - N_cen_y;
  array[N_cen_y] int<lower=0, upper=N> idx1_y;
  array[N_uncen_y] int<lower=0, upper=N> idx0_y;
  {
    int a = 1; int b = 1;
    for (i in 1:N) {
      if (y_obs_ci[i] == 0) {
        idx0_y[a] = i;
        a += 1;
      } else {
        idx1_y[b] = i;
        b += 1;
      }
    }
  }
  
  // LoD for predictor and outcome
  vector<lower=0>[N_cen_x] LoDx = x_obs_c[idx1_x];
  vector<lower=0>[N_cen_y] LoDy = y_obs_c[idx1_y];
  
  // validation data: predictor censoring index vector
  int<lower=0> N_cen_x_val = sum(x_obs_ci_val);
  int<lower=0> N_uncen_x_val = N_val - N_cen_x_val;
  array[N_cen_x_val] int<lower=0, upper=N_val> idx1_x_val;
  array[N_uncen_x_val] int<lower=0, upper=N_val> idx0_x_val;
  {
    int a = 1; int b = 1;
    for (i in 1:N_val) {
      if (x_obs_ci_val[i] == 0) {
        idx0_x_val[a] = i;
        a += 1;
      } else {
        idx1_x_val[b] = i;
        b += 1;
      }
    }
  }
  vector<lower=0>[N_cen_x_val] LoDx_val = x_obs_c_val[idx1_x_val];
}

parameters {
  // censored predictor
  real<lower=0> mu_x;
  real<lower=0> cv_x;
  vector<lower=1e-6, upper=LoDx>[N_cen_x] x_imp;
  
  // censored outcome
  vector<lower=1e-6, upper=LoDy>[N_cen_y] y_imp;
  
  // gamma-GLM regression model
  real<lower=0> shape;
  real beta0;
  real<lower=0> beta1;
}

transformed parameters {
  // distribution of the censored predictor
  real<lower=0> shape_x = inv_square(cv_x);
  real<lower=0> rate_x  = shape_x / mu_x;
}

model {
  // local declaration in model block to prevent cluttering the output (*)
  // * combine observed and imputed predictor
  vector[N] x_full;
  x_full[idx0_x] = x_obs_c[idx0_x]; // observed 
  x_full[idx1_x] = x_imp;           // imputed
  // * combine observed and imputed outcome
  vector[N] y_full;
  y_full[idx0_y] = y_obs_c[idx0_y]; // observed
  y_full[idx1_y] = y_imp;           // imputed
  
  // prior on latent predictor
  // simulation DGM: mu_x = 1, cv_x = .5
  mu_x ~ lognormal(0, 2);
  cv_x ~ lognormal(0, 1);
  
  // prior on gamma-GLM parameters
  beta0 ~ normal(0, 2);
  beta1 ~ normal(1, .5);
  shape ~ lognormal(0, 1);
  
  // contribution for the (imputed) censored predictor
  x_full ~ gamma(shape_x, rate_x);
  
  // outcome model: gamma-GLM on x_full as predictor
  vector[N] mu = exp(beta0 + beta1 * log(x_full));
  y_full ~ gamma(shape, shape ./ mu);
}

generated quantities {
  vector[N_val] mu_new;
  array[N_val] real<lower=0> y_new_rep;

  {
    // local vector so x_val_full isn't saved to output
    vector[N_val] x_val_full;
    x_val_full[idx0_x_val] = x_obs_c_val[idx0_x_val];

    // rejection sampling only over the censored subset
    for (i in 1:N_cen_x_val) {
      real x_draw = gamma_rng(shape_x, rate_x);
      while (x_draw > LoDx_val[i]) {
        x_draw = gamma_rng(shape_x, rate_x);
      }
      x_val_full[idx1_x_val[i]] = x_draw;
    }

    // vectorized mean and posterior predictive draws
    mu_new = exp(beta0 + beta1 * log(x_val_full));
    y_new_rep = gamma_rng(shape, shape ./ mu_new);
  }
}
