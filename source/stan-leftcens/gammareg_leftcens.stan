// gammareg-leftcens.stan
// STAN model for TF on left-censored gamma-distributed soil descriptors
// with help from Gemini

data {
  // observed variables (= LoD for censored observations)
  int<lower=0> N;     // number of observations
  vector<lower=0>[N] x_obs_c; 
  vector<lower=0>[N] y_obs_c; 
  // logical censoring indicators: 1 = left-censored, 0 = uncensored
  array[N] int<lower=0, upper=1> x_obs_ci; 
  array[N] int<lower=0, upper=1> y_obs_ci;
  
  // // new observations in the validation data
  // int<lower=0> N_val;
  // array[N_val] real<lower=0> x_obs_c_val; 
  // array[N_val] int<lower=0, upper=1> x_obs_ci_val; 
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
  
  // Precompute constant log-Jacobian once
  real log_jac_x = sum(log(x_obs_c[idx1_x]));
  // for (i in 1:N) {
  //   if (x_obs_ci[i] == 1) {
  //     log_jac_x += log(x_obs_c[i]);
  //   }
  // }
}

parameters {
  // censored predictor
  real<lower=0> mu_x;
  real<lower=0> cv_x;
  // latent variables on [0, 1] scale for left-censored predictors
  // transform them to [0, LoD] scale, which is why log_jac_x is necessary
  // (change-of-variables)
  // no prior on x_cen_raw = uniform prior on [0, 1]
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
  vector<lower=1e-6>[N] x_full;
  x_full[idx0_x] = x_obs_c[idx0_x];
  x_full[idx1_x] = x_obs_c[idx1_x] .* x_cen_raw;
}

model {
  // prior on latent predictor
  // simulation DGM: mu_x = 1, cv_x = .5
  mu_x ~ lognormal(0, 2);
  cv_x ~ lognormal(0, 1);
  
  // prior on gamma-GLM parameters
  beta0 ~ normal(0, 2);
  beta1 ~ normal(1, .5);
  shape ~ lognormal(0, 1);
  
  // latent predictor prior + precomputed constant Jacobian
  x_full ~ gamma(shape_x, rate_x);
  target += log_jac_x; // optional: keeps target exact, 0 runtime cost

  // outcome model: PDF for uncensored observations, CDF otherwise
  // gamma-GLM on x_full as predictor
  vector[N] mu = exp(beta0 + beta1 * log(x_full));
  target += gamma_lpdf(y_obs_c[idx0_y] | shape, shape ./ mu[idx0_y]);
  target += gamma_lcdf(y_obs_c[idx1_y] | shape, shape ./ mu[idx1_y]);
  
  
  // for (i in 1:N) {
  //   if (y_obs_ci[i] == 0) {
  //     y_obs_c[i] ~ gamma(shape, shape / mu[i]);
  //   } else {
  //     target += gamma_lcdf(y_obs_c[i] | shape, shape / mu[i]);
  //   }
  // }
}

generated quantities {
  // array[N_val] real<lower=0> mu_new; // mean for the posterior prediction
  // array[N_val] real<lower=0> y_new_rep; // posterior predictive draws
  // 
  // for (i in 1:N_val) {
  //   real x_val_imp;
  //   if (x_obs_ci_val[i] == 0) {
  //     // Uncensored predictor: use observed value directly
  //     x_val_imp = x_obs_c_val[i];
  //   } else {
  //     // Censored predictor (x <= LoD): rejection sampling
  //     // sample from Gamma(shape_x, rate_x) until we get a value below the LoD
  //     real x_draw = gamma_rng(shape_x, rate_x);
  //     while (x_draw > x_obs_c_val[i]) {
  //       x_draw = gamma_rng(shape_x, rate_x);
  //     }
  //     x_val_imp = x_draw;
  //   }
  // 
  //   // posterior predictive mean and draw
  //   mu_new[i]    = exp(beta0 + beta1 * log(x_val_imp));
  //   y_new_rep[i] = gamma_rng(shape, shape / mu_new[i]);
  // }
}
