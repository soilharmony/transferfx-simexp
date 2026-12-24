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
  here("source/stan-leftcens/gammareg_nocens.stan")
)
cmdstanr::cmdstan_model(
  here("source/stan-leftcens/gammareg_leftcens.stan")
)
cmdstanr::cmdstan_model(
  here("source/stan-leftcens/gammareg_knowncvmex_leftcens.stan")
)
cmdstanr::cmdstan_model(
  here("source/stan-leftcens/gammareg_unknowncvmex_leftcens.stan")
)

tar_option_set(
  controller = crew_controller_local(workers = 12, seconds_idle = 30),
  format = "qs",
  garbage_collection = 1L,
  # unload draws from RAM immediately after downstream summary:
  memory = "transient", 
  # workers write draws directly to disk (avoids bottlenecking main R process):
  storage = "worker",    
  # workers read draws directly from disk:
  retrieval = "worker",
  # run fast file/data targets locally in main R process:
  deployment = "main",
  # the whole pipeline keeps going when an error is encountered:
  # useful for errors in downstream light-weight targets (fix them later)
  error = "continue"
)

# content-adressable storage CAS for heavy intermediate targets
gdrive_cas <- tar_repository_cas(
  upload = function(key, path) {
    mycas <- paste0("G:/Mijn Drive/data/SoilHarmony/simexp_tf/source/",
                    "pipelines/store-simexp-leftcens")
    dest <- file.path(mycas, key)
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    file.copy(path, dest, overwrite = TRUE)
  },
  download = function(key, path) {
    mycas <- paste0("G:/Mijn Drive/data/SoilHarmony/simexp_tf/source/",
                    "pipelines/store-simexp-leftcens")
    src <- file.path(mycas, key)
    file.copy(src, path, overwrite = TRUE)
  },
  exists = function(key) {
    mycas <- paste0("G:/Mijn Drive/data/SoilHarmony/simexp_tf/source/",
                    "pipelines/store-simexp-leftcens")
    file.exists(file.path(mycas, key))
  }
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
        here("source/stan-leftcens/gammareg_nocens.stan"),
        here("source/stan-leftcens/gammareg_leftcens.stan"),
        here("source/stan-leftcens/gammareg_knowncvmex_leftcens.stan"),
        here("source/stan-leftcens/gammareg_unknowncvmex_leftcens.stan")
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
      chains        = 4, parallel_chains = 1,
      iter_warmup   = 1000,
      iter_sampling = 1000,
      refresh       = 0,
      batches       = 8,
      reps          = 2,
      deployment    = "worker",
      stdout = R.utils::nullfile(),
      stderr = R.utils::nullfile(),
      repository = gdrive_cas
    ),
    
    # get prediction summaries per model
    tar_target(
      preds_gammaregnocens,
      summarise_predictions(mcmc_gammareg_nocens, mcmc_data),
      pattern = map(mcmc_gammareg_nocens, mcmc_data),
      deployment = "worker",
      repository = gdrive_cas
    ),
    tar_target(
      preds_gammaregleftcens,
      summarise_predictions(mcmc_gammareg_leftcens, mcmc_data),
      pattern = map(mcmc_gammareg_leftcens, mcmc_data),
      deployment = "worker",
      repository = gdrive_cas
    ),
    tar_target(
      preds_gammaregknowncvmexleftcens,
      summarise_predictions(mcmc_gammareg_knowncvmex_leftcens, mcmc_data),
      pattern = map(mcmc_gammareg_knowncvmex_leftcens, mcmc_data),
      deployment = "worker",
      repository = gdrive_cas
    ),
    tar_target(
      preds_gammaregunknowncvmexleftcens,
      summarise_predictions(mcmc_gammareg_unknowncvmex_leftcens, mcmc_data),
      pattern = map(mcmc_gammareg_unknowncvmex_leftcens, mcmc_data),
      deployment = "worker",
      repository = gdrive_cas
    ),
    
    # evaluate predictions
    tar_target(
      predeval,
      eval_preds_leftcens(preds_gammaregnocens,
                          preds_gammaregleftcens,
                          preds_gammaregknowncvmexleftcens,
                          preds_gammaregunknowncvmexleftcens),
      deployment = "worker",
      repository = gdrive_cas
    ),
    
    # paired CRPS model comparison
    tar_target(
      predcompare,
      compare_models(preds_gammaregnocens,
                     preds_gammaregleftcens,
                     preds_gammaregknowncvmexleftcens,
                     preds_gammaregunknowncvmexleftcens),
      deployment = "worker",
      repository = gdrive_cas
    ),
    
    # MCMC-diagnostics
    tar_target(mcmcdx_gammaregnocens,
               mcmc_dx(mcmc_gammareg_nocens),
               pattern = map(mcmc_gammareg_nocens),
               deployment = "worker",
               repository = gdrive_cas),
    tar_target(mcmcdx_gammaregleftcens,
               mcmc_dx(mcmc_gammareg_leftcens),
               pattern = map(mcmc_gammareg_leftcens),
               deployment = "worker",
               repository = gdrive_cas),
    tar_target(mcmcdx_gammaregknowncvmexleftcens,
               mcmc_dx(mcmc_gammareg_knowncvmex_leftcens),
               pattern = map(mcmc_gammareg_knowncvmex_leftcens),
               deployment = "worker",
               repository = gdrive_cas),
    tar_target(mcmcdx_gammaregunknowncvmexleftcens,
               mcmc_dx(mcmc_gammareg_unknowncvmex_leftcens),
               pattern = map(mcmc_gammareg_unknowncvmex_leftcens),
               deployment = "worker",
               repository = gdrive_cas),
    tar_target(
      mcmcdx,
      combine_mcmcdx(mcmcdx_gammaregnocens,
                     mcmcdx_gammaregleftcens,
                     mcmcdx_gammaregknowncvmexleftcens,
                     mcmcdx_gammaregunknowncvmexleftcens),
      deployment = "worker",
      repository = gdrive_cas
    )
  ),
  
  # combine results across scenario's
  tar_combine(
    predeval_summary,
    mapped[["predeval"]],
    command = bind_rows(!!!.x, .id = "scenario") %>% tidy_scenario_leftcens()
  ),
  tar_combine(
    predcompare_summary,
    mapped[["predcompare"]],
    command = bind_rows(!!!.x, .id = "scenario") %>% tidy_scenario_leftcens()
  ),
  tar_combine(
    mcmcdx_summary,
    mapped[["mcmcdx"]],
    command = bind_rows(!!!.x, .id = "scenario") %>% tidy_scenario_leftcens()
  ),
  
  # render a quarto report of the experiment
  tar_quarto(
    report_simexp,
    path = here("source/quarto/analysis-simexp-leftcens.qmd")
  )
  
)
