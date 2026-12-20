# =============================================================================
# File    : MICE_data_generation_interactions_all_syn_HPC.R
# Group   : 02 Generators | MICE_FULL_SYN (code label "MICE_ALL_SYNTHETIC")
#           | Additional dataset (mccase), interactions
# Purpose : Fully synthetic data via two amputation-imputation passes with
#           MICE. Pass 1 equals MICE_PART_SYN (75% of cells amputed and
#           imputed). Pass 2 amputes the remaining 25% of cells (those still
#           holding original values) and imputes them again, so that no
#           original value remains. Random-forest imputation, maxit = 5.
# Inputs  : Interactions/AdditionalDataset/InputData/mccase_training_interactions.RDS
# Outputs : Interactions/AdditionalDataset/GeneratedData/MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS
#           (list of 5 synthetic data sets, one per seed 2024:2028)
# Run on  : UT HPC via MICE_data_generation_interactions_all_syn_HPC.sh; the number
#           of cores is passed as the last command-line argument.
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
# Register the parallel backend (worker logs written to Interactions/AdditionalDataset/WORKER_OUTFILE_*.TXT)
if (as.character(ncores) == '-1') {
  cl = parallel::makeCluster(parallel::detectCores(),outfile = paste0("Interactions/AdditionalDataset/WORKER_OUTFILE_MICE_ALL_SYN_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
  parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
  doParallel::registerDoParallel(cl)
} else if (as.character(ncores) == '1') {
  foreach::registerDoSEQ()
} else{
  cl = parallel::makeCluster(ncores,outfile = paste0("Interactions/AdditionalDataset/WORKER_OUTFILE_MICE_ALL_SYN_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
  parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
  doParallel::registerDoParallel(cl)
}

# Generate 5 synthetic data sets (one per seed) ---------------------------
vector_of_seeds = 2024:2028

generated_data_mice <- foreach::foreach(seed = vector_of_seeds,.packages = c("mice","tidyverse")) %dopar% {
  set.seed(seed)
  # Pass 1 amputation: each cell becomes NA with probability 0.75
  NonMissingnesProb = 0.25
  missingnessMTX = matrix(sample(c(TRUE,FALSE),size=nrow(modelling_data)*ncol(modelling_data),replace = TRUE,prob=c(1-NonMissingnesProb,NonMissingnesProb)),nrow=nrow(modelling_data),ncol=ncol(modelling_data))
  
  modelling_data<- as.data.frame(unclass(modelling_data),stringsAsFactors=TRUE)
  
  modelling_data_with_missingness <-modelling_data
  
  for(col in seq(ncol(missingnessMTX))){
    replacment = modelling_data_with_missingness[,col]
    replacment[missingnessMTX[,col]] <- NA
    modelling_data_with_missingness[,col] <- replacment
  }
  
  # Stack complete training data on top of the amputed copy and impute
  modelling_data_for_mice <- bind_rows(modelling_data,modelling_data_with_missingness)
  
  mice_output <- mice::futuremice(data = modelling_data_for_mice,m=5,method = rep("rf",ncol(modelling_data)),parallelseed = seed,print=TRUE,n.core = pmin(ncores,5),maxit=5)
  
  mice_dataset <- complete(mice_output)
  
  #Select only imputed rows
  mice_dataset <- mice_dataset[seq(nrow(modelling_data)+1,nrow(mice_dataset)),]
  
  # Now remove and impute values which were left as true --------------------
  # Pass 2: ampute the cells that were NOT amputed in pass 1 and impute them
  mice_dataset_with_missingness <- mice_dataset
  
  for(col in seq(ncol(missingnessMTX))){
    replacment = mice_dataset_with_missingness[,col]
    replacment[!missingnessMTX[,col]] <- NA #NB! Opposite condition compared to previously
    mice_dataset_with_missingness[,col] <- replacment
  }
  
  modelling_data_for_mice_with_missingness <- bind_rows(modelling_data,mice_dataset_with_missingness)
  
  mice_output_final <- mice::futuremice(data = modelling_data_for_mice_with_missingness,m=5,method = rep("rf",ncol(modelling_data)),parallelseed = seed,print=TRUE,n.core = pmin(ncores,5),maxit=5)
  
  mice_dataset_all_syn = complete(mice_output_final)
  mice_dataset_all_syn = mice_dataset_all_syn[seq(nrow(modelling_data)+1,nrow(mice_dataset_all_syn)),]
  
  # Return the fully synthetic rows (imputed rows selected above)
  return(mice_dataset_all_syn)
}

# Save the list of synthetic data sets
saveRDS(generated_data_mice,file = "Interactions/AdditionalDataset/GeneratedData/MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS")
