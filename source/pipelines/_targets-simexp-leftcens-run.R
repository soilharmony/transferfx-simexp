# _targets-simexp-leftcens-run.R
# interactive run of the pipeline

rstudioapi::restartSession()

Sys.setenv(TAR_PROJECT = "project_simexp_leftcens")

library(targets)
library(tarchetypes)
library(tidyverse) |> suppressPackageStartupMessages()

tar_visnetwork(targets_only = TRUE)
#tar_visnetwork(physics = TRUE, targets_only = TRUE)

tar_make(use_crew = TRUE, as_job = TRUE)
#tar_make(callr_function = NULL, use_crew = FALSE, as_job = FALSE)

# total runtime of the pipeline, per target
tar_meta(fields = c(name, type, seconds)) %>%
  View()

tar_meta(fields = warnings, complete_only = TRUE) %>% View()

tar_manifest() %>% View()

tar_prune_list()
tar_prune()

#!! be careful: tar_destroy()

tar_objects()



# file management: move intermediate targets to Google Drive
source(here::here("source/R/file-management.R"))
obj2keep <- c("predeval_summary","predcompare_summary","mcmcdx_summary")

move_targets_to_gdrive(
  tar_path_store(),
  obj2keep,
  "G:/Mijn Drive/data/SoilHarmony/simexp_tf"
)

# copy back to C-drive when you want to adapt something without running the 
# whole pipeline again
move_targets_to_cdrive(
  tar_path_store(),
  paste0("G:/Mijn Drive/data/SoilHarmony/simexp_tf/source/pipelines/",
         "store-simexp-leftcens")
)
