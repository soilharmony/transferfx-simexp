# predictions-leftcens.R
# Exact pointwise log predictive density (lppd) for the left-censored
# gamma-experiment Stan models. 
# see predictions-gamma.R for additional explanation


#' @title compute_lppd_crps
#' @description
#' Dispatches to the correct density family and returns a data.frame of
#' `.dataset_id`, `uniqueid`, `lppd`, `crps` -- ready to left_join() onto the
#' `preds` data.frame built from `y_new_rep` in `summarise_predictions()`.
#' @param mcmc posterior draws (as passed into summarise_predictions())
#' @param data list of per-dataset Stan data lists (as passed into
#'   summarise_predictions())
compute_lppd_crps <- function(mcmc, data) {
  #browser()
  
  # index the data list by .dataset_id for lookup inside the map below
  data_by_id <- setNames(data, sapply(data, function(x) x$.dataset_id))

  draws_nested <- mcmc %>%
    select(.dataset_id, shape, contains("new")) %>%
    nest(.by = .dataset_id, .key = "draws")
  
  draws_nested %>%
    mutate(
      lppd_crps_df = purrr::map2(
        draws, .dataset_id, function(draws, id) {
          lppd_crps_gamma_matrix(draws, data_by_id[[as.character(id)]])
        }
      )
    ) %>%
    select(.dataset_id, lppd_crps_df) %>%
    unnest(lppd_crps_df)
}

#' @title lppd_crps_gamma_matrix
#' @description
#' Exact pointwise lppd for the Gamma-likelihood models -- these all expose `mu_new[1..N_new]` and `shape` directly as posterior draws, so one function covers all of them.
#' @param draws data.frame of posterior draws with columns `shape` and
#'   `mu_new[1]`...`mu_new[N_new]`
#' @param d the Stan data list for this dataset (needs `N_new`, `y_obs_new`)
lppd_crps_gamma_matrix <- function(draws, d) {
  #browser()
  
  N <- d$N_val
  D <- nrow(draws)
  
  mu_mat <- t(as.matrix(select(draws, contains("mu_new"))))  # N x D
  shape  <- draws$shape
  ydraw_mat <- draws %>%
    select(contains("y_new_rep")) %>%
    as.matrix()
  
  log_lik_mat <- matrix(NA_real_, nrow = N, ncol = D)
  for (dd in 1:D) {
    rate_dd <- shape[dd] / mu_mat[, dd]
    # log-PDF for non-censored outcome (ci == 0)
    # log-CDF for censored outcome (ci == 1)
    log_lik_mat[, dd] <- ifelse(
      d$y_obs_ci_val == 0,
      dgamma(d$y_obs_c_val, shape = shape[dd], rate = rate_dd, log = TRUE),
      pgamma(d$y_obs_c_val, shape = shape[dd], rate = rate_dd, log.p = TRUE)
    )
  }
  lppd_pointwise <- matrixStats::rowLogSumExps(log_lik_mat) - log(D)
  crps <- -1 * scoringRules::crps_sample(
    dat = t(ydraw_mat),
    y   = d$y_obs_c_val
  )
  data.frame(uniqueid = seq_len(N), lppd = lppd_pointwise, crps = crps)
}
