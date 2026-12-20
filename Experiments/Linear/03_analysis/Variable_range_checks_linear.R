# =============================================================================
# File    : Variable_range_checks_linear.R
# Group   : 03 Analysis | Data validity checks | Linear case study (freMTPL2freq)
# Purpose : Sanity checks of every synthetic data set: numeric columns (and the
#           claim count) must stay within the training-data range, categorical
#           columns must contain exactly the training-data levels. Failed checks
#           are reported as warnings; the ranges of selected columns are then
#           printed for manual inspection.
# Inputs  : the training/test data and the generated data in Linear/GeneratedData/
# Outputs : warnings / printed ranges only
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
modelling_data <- readRDS("Linear/fr_tpl2_policies_train_preped.RDS")

CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_linear_5x_with_labels <- readRDS(
  "Linear/GeneratedData/CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_linear_5x_with_labels.RDS"
) %>% dplyr::select(-all_of(colnames(.)[grepl("_dim_", colnames(.))]))
CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_linear_5x_with_labels$vehicle_gas = ifelse(CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_linear_5x_with_labels$vehicle_gas == 1, "Diesel","Regular")
CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_linear_5x_with_labels <- CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_linear_5x_with_labels %>% mutate(chunk = ntile(row_number(),5)) %>% group_split(chunk, .keep=FALSE) %>% as.list()

CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_linear_5x <- fix_list_structure(readRDS("Linear/GeneratedData/CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_linear_5x.RDS"))

MICE_ORIGINAL_TRAINING_DATA_LINEAR_5x <- readRDS("Linear/GeneratedData/MICE_ORIGINAL_TRAINING_DATA_LINEAR_5x.RDS")

CTGAN_500E_1000B_DISC_2x256_GEN_2x256_linear_5x <- read_csv("Linear/GeneratedData/CTGAN_500E_1000B_DISC_2x256_GEN_2x256_linear_5x.csv",col_types = cols(...1 = col_skip(), vehicle_power = col_character())) %>% mutate(chunk = ntile(row_number(),5)) %>% group_split(chunk, .keep=FALSE) %>% as.list()

MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_LINEAR_5x <- readRDS("Linear/GeneratedData/MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_LINEAR_5x.RDS")
REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Linear_5x <- readRDS("Linear/GeneratedData/REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Linear_5x.RDS")

VAE_linear_5x <- read_csv("Linear/GeneratedData/fake_data_linear_5x.csv", col_types = cols(...1 = col_skip())) %>% mutate(vehicle_power = as.character(vehicle_power)) %>% mutate(chunk = ntile(row_number(),5)) %>% group_split(chunk, .keep=FALSE) %>% as.list()

MICE_TABULATOR_TRAINING_DATA_LINEAR_5x <- readRDS("Linear/GeneratedData/MICE_TABULATOR_TRAINING_DATA_LINEAR_5x.RDS")

COTE_MC_WGAN_GP <- read_csv("Linear/GeneratedData/COTE_linear_5x.csv", col_types = cols(...1 = col_skip())) %>% mutate(vehicle_power = as.character(vehicle_power)) %>% mutate(chunk = ntile(row_number(),5)) %>% group_split(chunk, .keep=FALSE) %>% as.list()

Volnar_Vink_5x <- readRDS("Linear/GeneratedData/Volker_Vink_LINEAR_5x.RDS") %>% purrr::map(.,function(data_in){return( data_in %>% mutate(across(where(is.factor), as.character)) %>% {.[,-c(ncol(.)-1,ncol(.))]})})

test_data <- readRDS("Linear/fr_tpl2_policies_test.RDS")

column_prep <- readRDS("Linear/column_prep_for_AE.RDS")

# Data sets to check (training and test data as reference)
list_of_generated_datasets = list(
  "training" = list(modelling_data),
  "CTGAN_WITH_AE" = CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_linear_5x_with_labels,
  "CTGAN_WITH_AE_MICE" = CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_linear_5x,
  "MICE" = MICE_ORIGINAL_TRAINING_DATA_LINEAR_5x,
  "CTGAN" = CTGAN_500E_1000B_DISC_2x256_GEN_2x256_linear_5x,
  "CTGAN_MICE" = REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Linear_5x,
  "MICE_TABULATOR" = MICE_TABULATOR_TRAINING_DATA_LINEAR_5x,
  "MICE_ALL_SYN" = MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_LINEAR_5x,
  "VAE_JAMOTTON" = VAE_linear_5x,
  # "JCS_TABULATOR" = JCS_TABULATOR,
  "COTE_MC_WGAN_GP" = COTE_MC_WGAN_GP,
  "VOLNAR_VINK" = Volnar_Vink_5x,
  "test_data" = list(test_data)
)


# Checks -------------------------------------------------------------------
# TRUE/FALSE per column for every data set of every method
data_checks = lapply(list_of_generated_datasets,function(dataset_list){
  dataset_checks = lapply(dataset_list,function(dataset){
    col_checks = list()
    for(col_name in colnames(dataset)){
      col_check_boolean = FALSE
      if(col_name == "ClaimNb"){ #Check if all datasets have non zero claim counts
        if(any(dataset[[col_name]] > 0)){
          col_check_boolean = TRUE
        }
      }
      else if(col_name %in% c("bonus_malus","density","vehicle_age","driver_age","number_of_claims_artificial")){ #Check if all datasets have values within original range
        value_range = range(modelling_data[[col_name]])
        if(all(dataset[[col_name]] >= value_range[1] & dataset[[col_name]] <= value_range[2])){
          col_check_boolean = TRUE
        }
      }
      else{#For all other columns check if columns contain all of the same values which were present in training data
        tryCatch({
          col_check_boolean = all(sort(unique(dataset[[col_name]])) == sort(unique(modelling_data[[col_name]])))
        },warning = function(w){
          browser()
          warning(paste0("Warning while checking column ",col_name,": ",conditionMessage(w)))
          return(FALSE)
        },error = function(e){
          browser()
          warning(paste0("Error while checking column ",col_name,": ",conditionMessage(e)))
          return(FALSE)
        })
        
      }
      col_checks[[col_name]] = col_check_boolean
    }
    return(col_checks)
  })
  return(dataset_checks)
})

# Warn about every failed check
#Check results for data_checks
sapply(names(data_checks),function(dataset_type_name){
  dataset_type = data_checks[[dataset_type_name]]
  sapply(seq_along(dataset_type),function(i){
    checks = data_checks[[dataset_type_name]][[i]]
    if(any(!unlist(checks))){#Stop program if some data check is not passed.
      which_failed = names(checks)[!unlist(checks)]
      warning(paste0("Data check failed for ",dataset_type_name," dataset number ",i," for columns ",paste0(which_failed,collapse = ", ")))
    }
  })
})

# Manual inspection of the ranges of selected columns
#Checks by hand to see the issues
range(list_of_generated_datasets$training[[1]]$bonus_malus)
range(list_of_generated_datasets$CTGAN_MICE[[1]]$bonus_malus)
range(list_of_generated_datasets$CTGAN_WITH_AE_MICE[[1]]$bonus_malus)
range(list_of_generated_datasets$MICE[[1]]$bonus_malus)
range(list_of_generated_datasets$MICE_ALL_SYN[[1]]$bonus_malus)
range(list_of_generated_datasets$MICE_TABULATOR[[1]]$bonus_malus)
range(list_of_generated_datasets$COTE_MC_WGAN_GP[[1]]$bonus_malus)

range(list_of_generated_datasets$training[[1]]$driver_age)
range(list_of_generated_datasets$CTGAN_MICE[[1]]$driver_age)
range(list_of_generated_datasets$CTGAN_WITH_AE_MICE[[1]]$driver_age)
range(list_of_generated_datasets$MICE[[1]]$driver_age)
range(list_of_generated_datasets$MICE_ALL_SYN[[1]]$driver_age)
range(list_of_generated_datasets$MICE_TABULATOR[[1]]$driver_age)
range(list_of_generated_datasets$COTE_MC_WGAN_GP[[1]]$driver_age)

range(list_of_generated_datasets$training[[1]]$vehicle_age)
range(list_of_generated_datasets$COTE_MC_WGAN_GP[[1]]$vehicle_age)

range(list_of_generated_datasets$training[[1]]$density)
range(list_of_generated_datasets$COTE_MC_WGAN_GP[[1]]$density)
