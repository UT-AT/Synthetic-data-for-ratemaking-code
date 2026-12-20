# =============================================================================
# File    : disclosure_risk_interactions.R
# Group   : 03 Analysis | Disclosure risk (not reported in the paper) | Interactions case study
# Purpose : Simple disclosure check: share of the distinct covariate
#           combinations of each synthetic data set (claim count excluded) that
#           also occur in the training data, averaged over the 5 data sets per
#           method. The test set and the training data itself are included as
#           reference points.
# Inputs  : Interactions/fr_tpl2_policies_{train_preped,test}.RDS and the generated
#           data in Interactions/GeneratedData/.
# Outputs : Interactions/Results/disclosure_risk_all_datasets_linear_2026_22_08.RDS
# Usage   : Run interactively with Experiments/ as working directory.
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
CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels = CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels %>% mutate(chunk = ntile(row_number(),5)) %>% group_split(chunk, .keep=FALSE) %>% as.list()
CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x <- fix_list_structure(readRDS("Interactions/GeneratedData/CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x.RDS"))

# MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/GeneratedData/MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS")
MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/GeneratedData/MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS")

CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x <- read_csv("Interactions/GeneratedData/CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x.csv",col_types = cols(...1 = col_skip(), vehicle_power = col_character()))%>% mutate(chunk = ntile(row_number(),5)) %>% group_split(chunk, .keep=FALSE) %>% as.list()

MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/GeneratedData/MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x.RDS")

MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/GeneratedData/MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS")

REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x <- readRDS("Interactions/GeneratedData/REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x.RDS")

VAE_interactions_5x <- read_csv("Interactions/GeneratedData/fake_data_interactions_5x.csv", col_types = cols(...1 = col_skip())) %>% mutate(vehicle_power = as.character(vehicle_power)) %>% mutate(chunk = ntile(row_number(),5)) %>% group_split(chunk, .keep=FALSE) %>% as.list()

COTE_MC_WGAN_GP <- read_csv("Interactions/GeneratedData/COTE_interactions_5x.csv", col_types = cols(...1 = col_skip())) %>% mutate(vehicle_power = as.character(vehicle_power))%>% mutate(chunk = ntile(row_number(),5)) %>% group_split(chunk, .keep=FALSE) %>% as.list()

Volker_Vink_5x <- readRDS("Interactions/GeneratedData/Volker_Vink_Interactions_5x.RDS") %>% purrr::map(.,function(data_in){return( data_in %>% mutate(across(where(is.factor), as.character)) %>% {.[,-c(ncol(.)-1,ncol(.))]})})


test_data <- readRDS("Interactions/fr_tpl2_policies_test.RDS")

column_prep <- readRDS("Interactions/column_prep_for_AE.RDS")

# Data sets to check (training and test data as reference)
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
  "COTE_MC_WGAN_GP" = COTE_MC_WGAN_GP,
  "VOLNAR_VINK" = Volker_Vink_5x
)

# Disclosure check ----------------------------------------------------------
# Keys of the distinct covariate combinations in the training data
key_training = sapply(seq(nrow(modelling_data)),function(row){
  return(paste0(modelling_data[row,colnames(modelling_data)[-which(colnames(modelling_data) == "number_of_claims_artificial")]],collapse = "_"))
}) %>% unique()

# For every data set: number of distinct covariate combinations and how many of
# them also occur in the training data
disclosure_risk = lapply(list_of_generated_datasets,function(dataset_list){
  disclousre_datasets = lapply(dataset_list,function(dataset){
    key_gen = sapply(seq(nrow(dataset)),function(row){
      return(paste0(dataset[row,colnames(modelling_data)[-which(colnames(modelling_data) == "number_of_claims_artificial")]],collapse = "_"))
    })
    unique_rows_gen = length(unique(key_gen))
    number_of_same_rows = sum(unique(key_gen) %in% key_training)
    return(list("unique_rows_gen" = unique_rows_gen, "number_of_same_rows" = number_of_same_rows))
  })
  return(disclousre_datasets)
})

# Ratio (shared / distinct combinations) per data set, then averaged per method
avg_results = sapply(seq(length(disclosure_risk)),FUN = function(i){
  data_name = names(disclosure_risk)[i]
  for(j in seq(disclosure_risk[[i]])){
    index = paste0("index_",j)
    nr_same_rows_selected = disclosure_risk[[i]][[j]]$number_of_same_rows
    nr_unique_rows_selected = disclosure_risk[[i]][[j]]$unique_rows_gen
    ratio_selected = nr_same_rows_selected/nr_unique_rows_selected
    if(j == 1){
      data_out = data.frame(dataset = data_name,index = index,nr_same_rows = nr_same_rows_selected,nr_unique_rows = nr_unique_rows_selected,ratio = ratio_selected)
    }else{
      data_out = data_out %>% add_row(dataset = data_name,index = index,nr_same_rows = nr_same_rows_selected,nr_unique_rows = nr_unique_rows_selected,ratio = ratio_selected)
    }
  }
  return(data_out)
},simplify= FALSE,USE.NAMES = TRUE)

avg_results = data.table::rbindlist(avg_results) %>% as.data.frame()

avg_results %>% group_by(dataset) %>% summarise(
  # nr_same_rows_sum = sum(nr_same_rows),
  # nr_unique_rows_sum = sum(nr_unique_rows),
  avg_ratio = mean(ratio)#,
  # cal_ratio = nr_same_rows_sum / nr_unique_rows_sum
)
  


#Check results for data_checks
sapply(names(disclosure_risk),function(dataset_type_name){
  dataset_type = disclosure_risk[[dataset_type_name]]
  sapply(seq_along(dataset_type),function(i){
    checks = disclosure_risk[[dataset_type_name]][[i]]
    ratio = checks$number_of_same_rows/checks$unique_rows_gen
    print(paste0("Disclosure ratio for ",dataset_type_name," dataset number ",i, " stands at ",ratio))
  })
})

saveRDS(disclosure_risk,"Interactions/Results/disclosure_risk_all_datasets_linear_2026_22_08.RDS")

