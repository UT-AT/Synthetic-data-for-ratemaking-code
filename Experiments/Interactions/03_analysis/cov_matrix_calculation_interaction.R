# =============================================================================
# File    : cov_matrix_calculation_interaction.R
# Group   : 03 Analysis | Covariance matrices | Interactions case study (freMTPL2freq)
# Purpose : Covariance matrix of the numeric columns for each of the 5 synthetic
#           data sets of every method (and for the training data), averaged
#           over the 5 data sets per method.
# Inputs  : Interactions/fr_tpl2_policies_train_preped.RDS, Interactions/column_prep_for_AE.RDS
#           and the generated data in Interactions/GeneratedData/.
# Outputs : Interactions/Results/avg_cov_matricies_interaction.RDS (written to Excel by
#           COV_write_excel.R)
# Usage   : Run interactively (in batch mode the script stops on purpose,
#           because deleted_testing = FALSE).
# Paper   : arXiv:2509.02171, case studies (covariance comparison).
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
  deleted_testing = FALSE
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


# Helpers and data --------------------------------------------------------
# Splits the rows of `all_data` into `parts` interleaved subsets
# (row i goes to part i %% parts); returns a list of data frames.
split_part <- function(all_data,parts){
  vector_of_nums = split(seq(nrow(all_data)),seq(nrow(all_data))%%parts)
  output = sapply(vector_of_nums,FUN = function(x){return(all_data[x,])},simplify = FALSE)
  return(output)
}
#due to mistake in MICE code, the data was combined in a weird structure.
#This function fixes this.
# Flattens the nested list structure of the CTGAN_WITH_AE_MICE output into a
# list of 5 data sets.
fix_list_structure <- function(list_obj){
  new_output <- list()
  new_output[[1]] <- list_obj[[1]][[1]][[1]][[1]]
  new_output[[2]] <- list_obj[[1]][[1]][[1]][[2]]
  new_output[[3]] <- list_obj[[1]][[1]][[2]]
  new_output[[4]] <- list_obj[[1]][[2]]
  new_output[[5]] <- list_obj[[2]]
  return(new_output)
}

# Load data ---------------------------------------------------------------
modelling_data <- readRDS("Interactions/fr_tpl2_policies_train_preped.RDS")

CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels <- readRDS(
  "Interactions/GeneratedData/CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels.RDS"
) %>% dplyr::select(-all_of(colnames(.)[grepl("_dim_", colnames(.))]))
CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels$vehicle_gas = ifelse(CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels$vehicle_gas == 1, "Diesel","Regular")

CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x <- fix_list_structure(readRDS("Interactions/GeneratedData/CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x.RDS"))

# MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/GeneratedData/MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS")
MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/GeneratedData/MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS")

CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x <- read_csv("Interactions/GeneratedData/CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x.csv",col_types = cols(...1 = col_skip(), vehicle_power = col_character()))

MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/GeneratedData/MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x.RDS")

MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/GeneratedData/MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS")

REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x <- readRDS("Interactions/GeneratedData/REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x.RDS")

VAE_interactions_5x <- read_csv("Interactions/GeneratedData/fake_data_interactions_5x.csv", col_types = cols(...1 = col_skip())) %>% mutate(vehicle_power = as.character(vehicle_power))

COTE_MC_WGAN_GP <- read_csv("Interactions/GeneratedData/COTE_interactions_5x.csv", col_types = cols(...1 = col_skip())) %>% mutate(vehicle_power = as.character(vehicle_power))


test_data <- readRDS("Interactions/fr_tpl2_policies_test.RDS")

column_prep <- readRDS("Interactions/column_prep_for_AE.RDS")

Comparsion_results_int <- readRDS("Interactions/Results/Comparsion_results_all_methods_2025_01_19_interaction_fixed_betas_2.RDS")

# Data sets to compare
list_of_generated_datasets = list(
  "training" = modelling_data,
  "CTGAN_WITH_AE" = CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels,
  "CTGAN_WITH_AE_MICE" = CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x,
  "MICE" = MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x,
  "CTGAN" = CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x,
  "CTGAN_MICE" = REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x,
  "MICE_TABULATOR" = MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x,
  "MICE_ALL_SYTHETIC" = MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x,
  "VAE_JAMOTTON" = VAE_interactions_5x,
  # "JCS_TABULATOR" = JCS_TABULATOR,
  "COTE_MC_WGAN_GP" = COTE_MC_WGAN_GP
)

# Covariance matrices -------------------------------------------------------
# Covariance matrix of the numeric columns for each data set of one method.
collect_single_cov_matrix <- function(original_data,new_data,numeric_columns,parts){
  
  same_data_flag <- identical(original_data,new_data)
  
  if(methods::is(new_data,"list")){
    list_data_parts = new_data
  }else if(same_data_flag){
    list_data_parts = list(new_data)
  }else{
    list_data_parts = split_part(new_data, parts)
  }
  
  output <- list()
  
  for(part in seq(length(list_data_parts))){
    new_data_selected = list_data_parts[[part]]
    output[[part]] = cov(new_data_selected[,numeric_columns])
  }
  
  names(output) <- paste0("index_",seq(length(list_data_parts)))
  
  return(output)
}


# Covariance matrices for all methods (in parallel).
collect_all_numeric_cov_matrix <- function(list_of_datasets,parts_vec,ncores,numeric_columns){
  
  if (as.character(ncores) == '-1') {
    cl = parallel::makeCluster(parallel::detectCores(),outfile = paste0("Interactions/WORKER_OUTFILE_LIN_ADD_TEST_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
    parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
    doParallel::registerDoParallel(cl)
  } else if (as.character(ncores) == '1') {
    foreach::registerDoSEQ()
  } else{
    cl = parallel::makeCluster(ncores,outfile = paste0("Interactions/WORKER_OUTFILE_LIN_ADD_TEST_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
    parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
    doParallel::registerDoParallel(cl)
  }
  
  original_data = list_of_datasets[["training"]]
  
  cov_matricies = foreach::foreach(i = seq(length(list_of_datasets)),
                                   .packages = c("tidyverse")
  ) %dopar% {
    new_data = list_of_datasets[[i]]
    parts = parts_vec[[i]]
    out = collect_single_cov_matrix(original_data,new_data,numeric_columns,parts)
    return(out)
  }
  
  names(cov_matricies) = names(list_of_datasets)
  
  return(cov_matricies)
  
}

# Compute for all methods (training data: 1 part, generated data: 5 parts)
all_cov_matricies = collect_all_numeric_cov_matrix(
  list_of_datasets = list_of_generated_datasets,
  parts_vec = c(1, rep(5, length(
    list_of_generated_datasets
  ) - 1)),
  ncores = ncores,
  numeric_columns = column_prep %>% filter(type == "numeric") %>% pull(col_name)
)

# Element-wise average of the covariance matrices of each method.
calculate_average_cov_matrix = function(all_cov_matricies){
  avg_matricies = foreach::foreach(i = seq(length(all_cov_matricies)),
                                   .packages = c("tidyverse")
  ) %dopar% {
    matricies = all_cov_matricies[[i]]
    out = Reduce("+",matricies)/length(matricies)
    return(out)
  }
  
  names(avg_matricies) = names(all_cov_matricies)
  return(avg_matricies)
}

# Average and save
avg_cov_matricies = calculate_average_cov_matrix(all_cov_matricies)

saveRDS(avg_cov_matricies,"Interactions/Results/avg_cov_matricies_interaction.RDS")
