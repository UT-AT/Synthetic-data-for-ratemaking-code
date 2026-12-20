# =============================================================================
# File    : REGULAR_CTGAN_MICE_data_augmentation_Interactions_HPC.R
# Group   : 02 Generators | CTGAN_MICE (hybrid) | Additional dataset (mccase), interactions
# Purpose : Hybrid generator: refines plain CTGAN output with MICE. The CTGAN
#           sample (5 x training size) is split into 5 parts; in each part 75%
#           of the NUMERIC cells are set to NA, the part is stacked under the
#           training data, and the NAs are imputed with random-forest MICE
#           (maxit = 5). Categorical values from CTGAN are kept.
# Inputs  : Interactions/AdditionalDataset/InputData/mccase_training_interactions.RDS,
#           Interactions/AdditionalDataset/GeneratedData/CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x.csv
# Outputs : Interactions/AdditionalDataset/GeneratedData/REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x.RDS
#           (list of 5 synthetic data sets)
# Run on  : UT HPC via REGULAR_CTGAN_MICE_data_augmentation_Interactions_HPC.sh; the
#           number of cores is passed as the last command-line argument.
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

set.seed(2024)

# Load training data and the CTGAN sample
modelling_data <- readRDS("/gpfs/helios/home/atuttar/ActuarialDataGeneration/Interactions/AdditionalDataset/InputData/mccase_training_interactions.RDS")
column_prep = data.frame(col_name = colnames(modelling_data))
#gender remains binary variable
column_prep$type = c("numeric","factor","factor","factor","numeric","factor","numeric")
column_prep$dimension_org = apply(modelling_data,MARGIN = 2,function(x)length(unique(x)))
column_prep$dimension_to = c(0,2,3,3,0,3,0)

CTGAN_5x <- read_csv("Interactions/AdditionalDataset/GeneratedData/CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x.csv",col_types = cols(...1 = col_skip())) %>% as.data.frame()

for(row in seq(nrow(column_prep))){
  colname = column_prep[row,"col_name"]
  type = column_prep[row,"type"]
  baselevel = column_prep[row,"baselevel"]
  if(type == "factor" | colname == "gender"){
    CTGAN_5x[,colname] <- factor(CTGAN_5x[,colname],levels = unique(c(baselevel,unique(CTGAN_5x[,colname]))))
  }
}

CTGAN_5x = as.tibble(CTGAN_5x)

# Splits the rows of `all_data` into `parts` interleaved subsets
# (row i goes to part i %% parts); returns a list of data frames.
split_part <- function(all_data,parts){
  vector_of_nums = split(seq(nrow(all_data)),seq(nrow(all_data))%%parts)
  output = sapply(vector_of_nums,FUN = function(x){return(all_data[x,])},simplify = FALSE)
  return(output)
}

# Split the 5x sample into 5 synthetic data sets; MICE re-imputes numeric columns only
CTGAN_5x_in_parts <- split_part(CTGAN_5x,5)
numCols = column_prep[which(column_prep$type == "numeric"),"col_name"]

set_of_seeds = 2024:2028

# Register the parallel backend (worker logs written to Interactions/AdditionalDataset/WORKER_OUTFILE_*.TXT)
if (as.character(ncores) == '-1') {
  cl = parallel::makeCluster(parallel::detectCores(),outfile = paste0("Interactions/AdditionalDataset/WORKER_OUTFILE_REG_CTGAN_MICE_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
  parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
  doParallel::registerDoParallel(cl)
} else if (as.character(ncores) == '1') {
  foreach::registerDoSEQ()
} else{
  cl = parallel::makeCluster(ncores,outfile = paste0("Interactions/AdditionalDataset/WORKER_OUTFILE_REG_CTGAN_MICE_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
  parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
  doParallel::registerDoParallel(cl)
}

# MICE refinement of each CTGAN data set ----------------------------------
CTGAN_MICE_5x = foreach::foreach(
  index = seq_along(CTGAN_5x_in_parts),
  seed = set_of_seeds,
  .packages = c("mice", "tidyverse"),
  .export = c("CTGAN_5x_in_parts","ncores")
) %dopar% {
  CTGAN <- CTGAN_5x_in_parts[[index]]
  set.seed(seed)
  # Ampute 75% of the numeric cells of this CTGAN part
  NonMissingnesProb = 0.25
  missingnessMTX = matrix(sample(c(TRUE,FALSE),size=nrow(CTGAN)*length(numCols),replace = TRUE,prob=c(1-NonMissingnesProb,NonMissingnesProb)),nrow=nrow(CTGAN),ncol=length(numCols))
  CTGAN_with_missingness <-CTGAN
  
  for(col in seq(ncol(missingnessMTX))){
    numeric_col = numCols[col]
    replacment = CTGAN[,numeric_col]
    replacment[missingnessMTX[,col],] <- NA
    CTGAN_with_missingness[,numeric_col] <- replacment
  }
  
  # Stack under the training data and impute the missing numeric cells
  CTGAN_with_missingness <- bind_rows(modelling_data,CTGAN_with_missingness)
  
  mice_output <- futuremice(data = CTGAN_with_missingness,m=5,method = "rf",parallelseed = seed,print=TRUE,n.core = pmin(ncores,5),maxit=5)
  
  mice_dataset <- complete(mice_output)
  #Select only imputed rows
  CTGAN_with_MICE <- mice_dataset[seq(nrow(modelling_data)+1,nrow(mice_dataset)),]
}

# Save the list of synthetic data sets
saveRDS(CTGAN_MICE_5x,"Interactions/AdditionalDataset/GeneratedData/REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x.RDS")
