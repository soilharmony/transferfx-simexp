// gammareg-knowncvmex-leftcens.stan
// STAN model for TF on left-censored gamma-distributed soil descriptors with 
// known coefficient of variation of the measurement error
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
  
  // known CV of measurement error in calibration & validation data
  real<lower=0> cv_mex;
  real<lower=0> cv_mex_val;
}

transformed data {
  // gamma shape parameter of the measurement error
  real<lower=0> shape_mex = inv_square(cv_mex);
  real<lower=0> shape_mex_val = inv_square(cv_mex_val);
}

parameters {
  // censored predictor with measurement error
  real<lower=0> mu_x;
  real<lower=0> cv_x;
  
  // gamma-GLM regression model
  real<lower=0> shape;
  real beta0;
  real<lower=0> beta1;
  
  // latent variable vector for true, error-free x
  vector<lower=0>[N] x_true;
}

transformed parameters {
  // latent censored predictor x_true
  real<lower=0> shape_x = inv_square(cv_x);
  real<lower=0> rate_x  = shape_x / mu_x;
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
  
  // latent predictor prior
  x_true ~ gamma(shape_x, rate_x);
  
  // measurement error + left-censoring likelihood for x
  for (i in 1:N) {
    if (x_obs_ci[i] == 0) {
      x_obs_c[i] ~ gamma(shape_mex, shape_mex / x_true[i]);
    } else {
      target += gamma_lcdf(x_obs_c[i] | shape_mex, shape_mex / x_true[i]);
    }
  }

  // outcome model: gamma-GLM on x_true as predictor
  vector[N] mu = exp(beta0 + beta1 * log(x_true));
  for (i in 1:N) {
    if (y_obs_ci[i] == 0) {
      y_obs_c[i] ~ gamma(shape, shape / mu[i]);
    } else {
      target += gamma_lcdf(y_obs_c[i] | shape, shape / mu[i]);
    }
  }
}

generated quantities {
  array[N_val] real<lower=0> mu_new;  
  array[N_val] real<lower=0> y_new_rep;

  {
    int M = 20;
    vector[M] x_cand;
    vector[M] log_w;

    for (j in 1:N_val) {
      int any_finite = 0;

      for (m in 1:M) {
        x_cand[m] = gamma_rng(shape_x, rate_x);
        real lw;
        if (x_obs_ci_val[j] == 0) {
          lw = gamma_lpdf(
            x_obs_c_val[j] | shape_mex_val, shape_mex_val / x_cand[m]
          );
        } else {
          lw = gamma_lcdf(
            x_obs_c_val[j] | shape_mex_val, shape_mex_val / x_cand[m]
          );
        }

        if (is_inf(lw) || is_nan(lw)) {
          log_w[m] = -1e10; // safe finite floor (effectively zero probability)
        } else {
          log_w[m] = lw;
          any_finite = 1;
        }
      }

      real x_val_imp;
      if (any_finite == 1) {
        int idx = categorical_logit_rng(log_w);
        x_val_imp = x_cand[idx];
      } else {
        // Fallback if all M prior draws underflowed during early warmup
        x_val_imp = (x_obs_ci_val[j] == 0) ? x_obs_c_val[j] : 0.5 * x_obs_c_val[j];
      }

      mu_new[j]    = exp(beta0 + beta1 * log(x_val_imp));
      y_new_rep[j] = gamma_rng(shape, shape / mu_new[j]);
    }
  }
}
