// gammareg-knowncvmex-leftcens.stan
// STAN model for TF on left-censored gamma-distributed soil descriptors with 
// known coefficient of variation of the measurement error
// with help from Gemini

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
  
  // known CV of measurement error in calibration & validation data
  real<lower=0> cv_mex;
  real<lower=0> cv_mex_val;
}

transformed data {
  // gamma shape parameter of the measurement error
  real<lower=0> shape_mex = inv_square(cv_mex);
  real<lower=0> shape_mex_val = inv_square(cv_mex_val);
  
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
  // latent variable vector for true, error-free uncensored x
  vector<lower=0>[N] x_true;
  
  // censored predictor with measurement error
  real<lower=0> mu_x;
  real<lower=0> cv_x;
  // imputed censored *measured* values (noisy values that fell below LoD)
  vector<lower=1e-6, upper=LoDx>[N_cen_x] x_imp;
  
  // imputed censored outcome
  vector<lower=1e-6, upper=LoDy>[N_cen_y] y_imp;
  
  // gamma-GLM regression model
  real<lower=0> shape;
  real beta0;
  real<lower=0> beta1;
}

transformed parameters {
  // latent censored predictor x_true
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
  beta0 ~ normal(0, 10);
  beta1 ~ normal(1, .5);
  shape ~ lognormal(0, 1);
  
  // latent predictor
  x_true ~ gamma(shape_x, rate_x);
  
  // measurement error model
  x_full ~ gamma(shape_mex, shape_mex ./ x_true);

  // outcome model: gamma-GLM on x_true as predictor
  vector[N] mu = exp(beta0 + beta1 * log(x_true));
  y_full ~ gamma(shape, shape ./ mu);
}

generated quantities {
  vector[N_val] mu_new;
  array[N_val] real<lower=0> y_new_rep;

  {
    // (1) reconstruct noisy x_meas for censored validation data
    //     via rejection sampling
    vector[N_val] x_val_meas;
    x_val_meas[idx0_x_val] = x_obs_c_val[idx0_x_val]; // observed values

    // marginal distribution of x_meas is approximately Gamma with 
    // combined CV = sqrt(cv_x^2 + cv_mex^2 + (cv_x * cv_mex)^2)
    real cv_meas_val = sqrt(
      square(cv_x) + square(cv_mex_val) + square(cv_x * cv_mex_val)
    );
    real shape_meas_val = inv_square(cv_meas_val);
    real rate_meas_val  = shape_meas_val / mu_x;
    
    // rejection sampling for censored values
    for (i in 1:N_cen_x_val) {
      real xm_draw = gamma_rng(shape_meas_val, rate_meas_val);
      while (xm_draw > LoDx_val[i]) {
        xm_draw = gamma_rng(shape_meas_val, rate_meas_val);
      }
      x_val_meas[idx1_x_val[i]] = xm_draw;
    }

    // (2) importance resampling to infer x_val_true | x_val_meas
    int M = 50;
    vector[N_val] x_val_true;

    for (j in 1:N_val) {
      vector[M] x_cand;
      vector[M] log_w;
      int any_finite = 0;

      for (m in 1:M) {
        x_cand[m] = gamma_rng(shape_x, rate_x);
        real lw = gamma_lpdf(
          x_val_meas[j] | shape_mex_val, shape_mex_val / x_cand[m]
        );
        if (is_inf(lw) || is_nan(lw)) {
          log_w[m] = -1e10;
        } else {
          log_w[m] = lw;
          any_finite = 1;
        }
      }

      if (any_finite == 1) {
        x_val_true[j] = x_cand[categorical_logit_rng(log_w)];
      } else {
        x_val_true[j] = x_val_meas[j];
      }
    }

    // (3) posterior predictive outcome conditioned on x_val_true
    mu_new    = exp(beta0 + beta1 * log(x_val_true));
    y_new_rep = gamma_rng(shape, shape ./ mu_new);
  }
}
