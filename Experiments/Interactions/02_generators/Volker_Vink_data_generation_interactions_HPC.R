# =============================================================================
# File    : Volker_Vink_data_generation_interactions_HPC.R
# Group   : 02 Generators | MICE_VV (code labels "VOLNAR_VINK"/"Volnar_Vink")
#           | Interactions case study
# Purpose : Fully synthetic data following Volker & Vink (2021): mice() is run
#           with `where` = all cells, so every value of the training data is
#           re-drawn column by column from random-forest imputation models
#           (maxit = 1). The m = 5 imputations give the 5 synthetic data sets.
# Inputs  : Interactions/fr_tpl2_policies_train_preped.RDS, Interactions/column_prep_for_AE.RDS
# Outputs : Interactions/GeneratedData/Volker_Vink_Interactions_5x.RDS (list of 5 data sets)
# Run on  : UT HPC via Volker_Vink_data_generation_interactions_HPC.sh; the number of
#           cores is passed as the last command-line argument.
# =============================================================================

# Setup: local interactive session vs. HPC batch run ----------------------
if(interactive()){
  
  set.seed(2024)
  library(tidyverse)
  library(foreach)
  setwd("Experiments")
  ncores = 1
  options(scipen = 999)
}else{
  deleted_testing = TRUE
  if(!deleted_testing){
    stop("TESTING CODE WAS NOT DELETED")
  }
  set.seed(2024)
  setwd("/gpfs/helios/home/atuttar/ActuarialDataGeneration")
  .libPaths("/gpfs/helios/home/atuttar/r-libs")
  library(tidyverse,lib.loc = "/gpfs/helios/home/atuttar/r-libs")
  library(foreach, lib.loc = "/gpfs/helios/home/atuttar/r-libs")
  cl_args = commandArgs(FALSE)
  ncores = as.numeric(sub("-","",cl_args[length(cl_args)]))
  cat(paste0("Number of cores supplied by arguments: ",ncores))
}
# Load the prepared training data
modelling_data <- readRDS("Interactions/fr_tpl2_policies_train_preped.RDS")
column_prep <- readRDS("Interactions/column_prep_for_AE.RDS")

# Orginial data only ------------------------------------------------------
# Register the parallel backend (worker logs written to Interactions/WORKER_OUTFILE_*.TXT)
if (as.character(ncores) == '-1') {
  cl = parallel::makeCluster(parallel::detectCores(),outfile = paste0("Interactions/WORKER_OUTFILE_Volker_Vink_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
  parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
  doParallel::registerDoParallel(cl)
} else if (as.character(ncores) == '1') {
  foreach::registerDoSEQ()
} else{
  cl = parallel::makeCluster(ncores,outfile = paste0("Interactions/WORKER_OUTFILE_Volker_Vink_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
  parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
  doParallel::registerDoParallel(cl)
}

seed = 2024

# ms <- modelling_data[sample(1:nrow(modelling_data),10000),]
#character to vectors for mice

# Character columns to factors, as required by mice
modelling_data$area = as.factor(modelling_data$area)
modelling_data$vehicle_power = as.factor(modelling_data$vehicle_power)
modelling_data$vehicle_brand = as.factor(modelling_data$vehicle_brand)
modelling_data$vehicle_gas = as.factor(modelling_data$vehicle_gas)
modelling_data$region = as.factor(modelling_data$region)

# Synthesise all cells: `where` marks every cell for imputation ------------
mice_output <- mice::mice(
  data = modelling_data,
  m = 5,
  data.init = modelling_data,
  method = c("rf"),
  parallelseed = seed,
  print = TRUE,
  # n.core = pmin(ncores, 5),
  maxit = 1,
  where = matrix(TRUE,
                 nrow = nrow(modelling_data),
                 ncol = ncol(modelling_data))
)

# One data set per imputation (drop the .imp/.id helper columns) and save
mice_dataset <- mice::complete(mice_output,action = "long")

Volker_Vink_data <- mice_dataset %>% group_by(.imp) %>% group_split()

for(i in seq_along(Volker_Vink_data)){
  Volker_Vink_data[[i]] <- Volker_Vink_data[[i]] %>% dplyr::select(-all_of(c(".imp",".id")))
}

saveRDS(Volker_Vink_data,file = "Interactions/GeneratedData/Volker_Vink_Interactions_5x.RDS")
