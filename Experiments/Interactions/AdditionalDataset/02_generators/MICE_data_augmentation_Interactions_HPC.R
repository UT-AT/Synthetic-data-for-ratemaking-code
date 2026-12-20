# =============================================================================
# File    : MICE_data_augmentation_Interactions_HPC.R
# Group   : 02 Generators | CTGAN_WITH_AE_MICE (hybrid) | Additional dataset (mccase), interactions
# Purpose : Hybrid generator: refines CTGAN_WITH_AE output with MICE. The
#           decoded CTGAN_WITH_AE sample (5 x training size) is split into 5
#           parts; in each part 75% of the NUMERIC cells are set to NA, the
#           part is stacked under the training data, and the NAs are imputed
#           with random-forest MICE (maxit = 5). Categorical values from
#           CTGAN_WITH_AE are kept.
# Inputs  : Interactions/AdditionalDataset/InputData/mccase_training_interactions.RDS,
#           Interactions/AdditionalDataset/GeneratedData/CTGAN_WITH_AE_..._interactions_5x_with_labels.RDS
#           (output of Auto_encoder_decoder_linear_HPC.R)
# Outputs : Interactions/AdditionalDataset/GeneratedData/CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x.RDS
#           (list of 5 synthetic data sets)
# Run on  : UT HPC via MICE_data_augmentation_Interactions_HPC.sh (absolute HPC paths; the script also has a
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
  ncores = 12
  cat(paste0("Number of cores supplied by arguments: ",ncores))
}

# Load training data and the decoded CTGAN_WITH_AE sample (AE columns dropped)
modelling_data <- readRDS("Interactions/AdditionalDataset/InputData/mccase_training_interactions.RDS")
column_prep = data.frame(col_name = colnames(modelling_data))
#gender remains binary variable
column_prep$type = c("numeric","factor","factor","factor","numeric","factor","numeric")
column_prep$dimension_org = apply(modelling_data,MARGIN = 2,function(x)length(unique(x)))
column_prep$dimension_to = c(0,2,3,3,0,3,0)
column_prep$baselevel = c(NA,"M","3","3",NA,"5",NA)

CTGAN_with_AE_5x <- readRDS("Interactions/AdditionalDataset/GeneratedData/CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels.RDS")
CTGAN_with_AE_5x <- CTGAN_with_AE_5x %>% select(all_of(colnames(CTGAN_with_AE_5x)[!grepl("_dim_",colnames(CTGAN_with_AE_5x))])) %>% as.data.frame()

for(row in seq(nrow(column_prep))){
  colname = column_prep[row,"col_name"]
  type = column_prep[row,"type"]
  baselevel = column_prep[row,"baselevel"]
  if(type == "factor" | colname == "gender"){
    CTGAN_with_AE_5x[,colname] <- factor(CTGAN_with_AE_5x[,colname],levels = unique(c(baselevel,unique(CTGAN_with_AE_5x[,colname]))))
  }
}

CTGAN_with_AE_5x = as.tibble(CTGAN_with_AE_5x)

# Splits the rows of `all_data` into `parts` interleaved subsets
# (row i goes to part i %% parts); returns a list of data frames.
split_part <- function(all_data,parts){
  vector_of_nums = split(seq(nrow(all_data)),seq(nrow(all_data))%%parts)
  output = sapply(vector_of_nums,FUN = function(x){return(all_data[x,])},simplify = FALSE)
  return(output)
}

# Split the 5x sample into 5 synthetic data sets; MICE re-imputes numeric columns only
CTGAN_with_AE_5x_in_parts <- split_part(CTGAN_with_AE_5x,5)
numCols = column_prep[which(column_prep$type == "numeric"),"col_name"]

set_of_seeds = 2024:2028

# Register the parallel backend (one foreach worker per part/seed)
ncores = 12
if(as.character(ncores) == '-1'){
  doParallel::registerDoParallel(parallel::detectCores())
}else if(as.character(ncores) == '1'){
  foreach::registerDoSEQ()
}else{
  doParallel::registerDoParallel(ncores)
}

# MICE refinement of each CTGAN_WITH_AE data set ---------------------------
CTGAN_WITH_AE_MICE_5x = foreach::foreach(
  index = seq_along(CTGAN_with_AE_5x_in_parts),
  seed = set_of_seeds,
  .packages = c("mice", "tidyverse"),
  .export = c("CTGAN_with_AE_5x_in_parts")
) %dopar% {
  CTGAN_with_AE <- CTGAN_with_AE_5x_in_parts[[index]]
  set.seed(seed)
  # Ampute 75% of the numeric cells of this CTGAN_WITH_AE part
  NonMissingnesProb = 0.25
  missingnessMTX = matrix(sample(c(TRUE,FALSE),size=nrow(CTGAN_with_AE)*length(numCols),replace = TRUE,prob=c(1-NonMissingnesProb,NonMissingnesProb)),nrow=nrow(CTGAN_with_AE),ncol=length(numCols))
  CTGAN_with_AE_with_missingness <-CTGAN_with_AE
  
  for(col in seq(ncol(missingnessMTX))){
    numeric_col = numCols[col]
    replacment = CTGAN_with_AE[,numeric_col]
    replacment[missingnessMTX[,col],] <- NA
    CTGAN_with_AE_with_missingness[,numeric_col] <- replacment
  }
  # Stack under the training data and impute the missing numeric cells with
  # random-forest MICE
  
  CTGAN_with_AE_with_missingness <- bind_rows(modelling_data,CTGAN_with_AE_with_missingness)
  
  mice_output <- futuremice(data = CTGAN_with_AE_with_missingness,m=5,method = "rf",parallelseed = seed,print=TRUE,n.core = 5,maxit=5)
  
  mice_dataset <- complete(mice_output)
  #Select only imputed rows
  CTGAN_with_MICE <- mice_dataset[seq(nrow(modelling_data)+1,nrow(mice_dataset)),]
}

# Save the list of synthetic data sets
saveRDS(CTGAN_WITH_AE_MICE_5x,"Interactions/AdditionalDataset/GeneratedData/CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x.RDS")

