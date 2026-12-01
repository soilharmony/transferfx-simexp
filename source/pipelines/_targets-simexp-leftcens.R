# _targets-simexp-leftcens.R
library(targets)
library(tarchetypes)
library(stantargets)
library(posterior) |> suppressPackageStartupMessages()
library(tidyverse) |> suppressPackageStartupMessages()
library(here) |> suppressPackageStartupMessages()
library(quarto)
library(crew)

# Pre-compile the models sequentially
cmdstanr::cmdstan_model(
  here("source/stan-leftcens/gammareg_leftcens.stan")
)
# cmdstanr::cmdstan_model(
#   here("source/stan-leftcens/gammareg_knowncvmex_leftcens.stan")
# )

tar_option_set(
  controller = crew_controller_local(workers = 5)
)
tar_source(
  files = c(
    here("source/R/design-simexp-leftcens.R"),
    here("source/R/simulate-data-leftcens.R"),
    here("source/R/predictions-leftcens.R"),
    here("source/R/evaluate-predictions-leftcens.R"),
    here("source/R/mcmc_dx.R"),
    here("source/R/utils-leftcens.R")
  )
)

scenario_label <- scenarios$scenario_label


### ---------------- ###
### Targets-pipeline ###
### ---------------- ###
list(
  # part of the pipeline to map over scenario's:
  mapped <- tar_map(
    unlist = FALSE,
    values = scenarios,
    names  = scenario_label,
    
    # for each batch/rep: draw simulated data and fit Bayesian models on it
    # the function sim_data returns both a training and a validation dataset
    tar_stan_mcmc_rep_draws(
      name       = mcmc,
      stan_files = c(
        here("source/stan-leftcens/gammareg_leftcens.stan")
        #here("source/stan-leftcens/gammareg_knowncvmex_leftcens.stan")
      ),
      data = sim_data_leftcens(
        sample_size          = sample_size,
        mu_x                 = mu_x,      
        cv_x                 = cv_x, 
        alpha                = alpha,
        beta                 = beta,
        cv_y                 = cv_y,
        ratio_cvmex_cvx      = ratio_cvmex_cvx,
        ratio_mey_mex        = ratio_mey_mex,
        corr_error           = corr_error,
        ratio_cvme_val_train = ratio_cvme_val_train,
        quantile_lodx        = quantile_lodx,
        ratio_lodyx          = ratio_lodyx
      ),
      seed          = 123,
      chains        = 4, parallel_chains = 2,
      # init          = .1,    # fix to get easier convergence
      # adapt_delta   = 0.98,  # fix to get easier convergence
      iter_warmup   = 1000,
      iter_sampling = 1000,
      #variables     = c("mu_x", "cv_x", "beta0", "beta1", "shape"),
      refresh       = 0,
      batches       = 1,
      reps          = 1,
      stdout = R.utils::nullfile(),
      stderr = R.utils::nullfile()
    ),
    
    # get prediction summaries per model
    tar_target(
      preds_gammareg_leftcens,
      summarise_predictions(mcmc_gammareg_leftcens, mcmc_data),
      pattern = map(mcmc_gammareg_leftcens, mcmc_data)
    ),
    # tar_target(
    #   preds_gammareg_knowncvmex_leftcens,
    #   summarise_predictions(mcmc_gammareg_knowncvmex_leftcens, mcmc_data),
    #   pattern = map(mcmc_gammareg_knowncvmex_leftcens, mcmc_data)
    # ),
    
    # evaluate predictions
    # tar_target(
    #   predeval,
    #   eval_preds_leftcens(preds_gammareg_leftcens,
    #                       preds_gammareg_knowncvmex_leftcens)
    # ),
    
    # paired CRPS model comparison
    # tar_target(
    #   predcompare,
    #   compare_models(preds_gammareg_leftcens, 
    #                  preds_gammareg_knowncvmex_leftcens)
    # ),
    
    # MCMC-diagnostics
    tar_target(mcmcdx_gammareg_leftcens,
               mcmc_dx(mcmc_gammareg_leftcens),
               pattern = map(mcmc_gammareg_leftcens)),
    # tar_target(mcmcdx_gammareg_knowncvmex_leftcens,
    #            mcmc_dx(mcmc_gammareg_knowncvmex_leftcens),
    #            pattern = map(mcmc_gammareg_knowncvmex_leftcens)),
    tar_target(
      mcmcdx,
      combine_mcmcdx(mcmcdx_gammareg_leftcens)
    )
  ),
  
  # combine results across scenario's
  # tar_combine(
  #   predeval_summary,
  #   mapped[["predeval"]],
  #   command = bind_rows(!!!.x, .id = "scenario") %>% tidy_scenario_leftcens()
  # ),
  # tar_combine(
  #   predcompare_summary,
  #   mapped[["predcompare"]],
  #   command = bind_rows(!!!.x, .id = "scenario") %>% tidy_scenario_leftcens()
  # ),
  tar_combine(
    mcmcdx_summary,
    mapped[["mcmcdx"]],
    command = bind_rows(!!!.x, .id = "scenario") %>% tidy_scenario_leftcens()
  )
  
  # render a quarto report of the experiment
  # tar_quarto(
  #   report_simexp,
  #   path = here("source/quarto/analysis-simexp-leftcens.qmd")
  # )
  
)
