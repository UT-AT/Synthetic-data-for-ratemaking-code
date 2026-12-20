# =============================================================================
# File    : MICE_data_generation_interactions_HPC.R
# Group   : 02 Generators | MICE_PART_SYN (code label "MICE") | Additional dataset (mccase), interactions
# Purpose : Partially synthetic data via amputation-imputation with MICE:
#           for each of 5 seeds, 75% of the cells of a copy of the training
#           data are set to NA at random, the amputed copy is stacked under
#           the complete training data, and the NAs are imputed with MICE
#           (random-forest imputation for every column, maxit = 5). The
#           imputed copy is one synthetic data set.
# Inputs  : Interactions/AdditionalDataset/InputData/mccase_training_interactions.RDS
# Outputs : Interactions/AdditionalDataset/GeneratedData/MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS
#           (list of 5 synthetic data sets, one per seed 2024:2028)
# Run on  : UT HPC via MICE_data_generation_interactions_HPC.sh (absolute HPC paths; the script also has a
#           local interactive branch).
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
modelling_data <- readRDS("Interactions/AdditionalDataset/InputData/mccase_training_interactions.RDS")

# Orginial data only ------------------------------------------------------
# Register the parallel backend (one foreach worker per seed)
if (as.character(ncores) == '-1') {
  cl = parallel::makeCluster(parallel::detectCores(),outfile = paste0("Interactions/AdditionalDataset/WORKER_OUTFILE_MICE_GEN_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
  parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
  doParallel::registerDoParallel(cl)
} else if (as.character(ncores) == '1') {
  foreach::registerDoSEQ()
} else{
  cl = parallel::makeCluster(ncores,outfile = paste0("Interactions/AdditionalDataset/WORKER_OUTFILE_MICE_GEN_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
  parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
  doParallel::registerDoParallel(cl)
}

# Generate 5 synthetic data sets (one per seed) ---------------------------
vector_of_seeds = 2024:2028

generated_data_mice <- foreach::foreach(seed = vector_of_seeds,.packages = c("mice","tidyverse")) %dopar% {
  set.seed(seed)
  # Amputation: each cell becomes NA with probability 0.75
  NonMissingnesProb = 0.25
  missingnessMTX = matrix(sample(c(TRUE,FALSE),size=nrow(modelling_data)*ncol(modelling_data),replace = TRUE,prob=c(1-NonMissingnesProb,NonMissingnesProb)),nrow=nrow(modelling_data),ncol=ncol(modelling_data))
  
  modelling_data<- as.data.frame(unclass(modelling_data),stringsAsFactors=TRUE)
  
  # Apply the missingness mask to a copy of the training data
  modelling_data_with_missingness <-modelling_data
  
  for(col in seq(ncol(missingnessMTX))){
    replacment = modelling_data_with_missingness[,col]
    replacment[missingnessMTX[,col]] <- NA
    modelling_data_with_missingness[,col] <- replacment
  }
  
  # Stack complete training data on top of the amputed copy and impute the
  # missing cells with random-forest MICE
  modelling_data_for_mice <- bind_rows(modelling_data,modelling_data_with_missingness)
  
  print(parallel::detectCores())
  print(parallel::detectCores(logical = FALSE))
  
  
  mice_output <- mice::futuremice(data = modelling_data_for_mice,m=5,method = rep("rf", ncol(modelling_data)),parallelseed = seed,print=TRUE,n.core = 5,maxit=5)
  
  mice_dataset <- complete(mice_output)
  #Select only imputed rows
  mice_dataset <- mice_dataset[seq(nrow(modelling_data)+1,nrow(mice_dataset)),]
  
  return(mice_dataset)
}

# Save the list of synthetic data sets
saveRDS(generated_data_mice,file = "Interactions/AdditionalDataset/GeneratedData/MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS")
