# =============================================================================
# File    : Additional_tests_interactions.R
# Group   : 03 Analysis | Fidelity metrics | Additional dataset (mccase), interactions
# Purpose : Adds distribution-fidelity metrics to the saved evaluation results
#           (output of AdditionalDataset/03_analysis/data_comparsion_interactions_new.R), for every method
#           and each of its 5 synthetic data sets, compared with the training data:
#             1. MAE / MAPE of the category proportions of each categorical column,
#             2. numeric columns binned by training-data quantiles: chi-square
#                test and MAE / MAPE of the bin proportions,
#             3. MAE / MAPE of the pairwise (two-way) proportion tables of all
#                column pairs (numeric columns binned),
#             4. recomputed correlation matrices for the MICE- and COTE-based data
#                and the
#                absolute (percentage) errors of the Pearson correlations,
#             5. Cramer's V matrices of the categorical columns and their errors.
# Inputs  : Interactions/AdditionalDataset/Results/Comparsion_interaction_results_2026_08_09_18_23_51_017351.RDS
#           (evaluation results), the training data and the generated data
#           (see "Load data" below).
# Outputs : Interactions/AdditionalDataset/Results/Comparsion_results_<time>_and_MAE_MAPE....RDS
#           (evaluation results with the added fidelity metrics)
# Run on  : UT HPC via Additional_tests_interactions.sh; the number of cores is passed
#           as the last command-line argument.
# Paper   : arXiv:2509.02171, case studies (fidelity metrics).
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

Start_Time_0 = Sys.time()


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
modelling_data <- readRDS("Interactions/AdditionalDataset/InputData/mccase_training_interactions.RDS")

CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels <- readRDS(
  "Interactions/AdditionalDataset/GeneratedData/CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels.RDS"
) %>% dplyr::select(-all_of(colnames(.)[grepl("_dim_", colnames(.))]))
CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels$gender = ifelse(CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels$gender == 1, "M","K")

CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x <- readRDS("Interactions/AdditionalDataset/GeneratedData/CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x.RDS")
CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x = sapply(CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x,FUN = function(data_in){return( data_in %>% mutate(gender = dplyr::if_else(gender == 1,"M","K")))},simplify = FALSE,USE.NAMES = TRUE)


CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x <- read_csv("Interactions/AdditionalDataset/GeneratedData/CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x.csv",col_types = cols(...1 = col_skip()))
REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x <- readRDS("Interactions/AdditionalDataset/GeneratedData/REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x.RDS")


# MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/GeneratedData/MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS")
MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/AdditionalDataset/GeneratedData/MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS")
MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/AdditionalDataset/GeneratedData/MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS")
Volker_Vink_5x <- readRDS("Interactions/AdditionalDataset/GeneratedData/Volker_Vink_Interactions_5x.RDS") %>% purrr::map(.,function(data_in){return( data_in %>% {.[,-c(ncol(.)-1,ncol(.))]})})
MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/AdditionalDataset/GeneratedData/MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x.RDS")

VAE_interactions_5x <- read_csv("Interactions/AdditionalDataset/GeneratedData/Jamotton_VAE_mccase_data_interactions_5x.csv", col_types = cols(...1 = col_skip()))

COTE_MC_WGAN_GP <- read_csv("Interactions/AdditionalDataset/GeneratedData/COTE_mccase_interactions_5x.csv", col_types = cols(...1 = col_skip()))

test_data <- readRDS("Interactions/AdditionalDataset/InputData/mccase_testing_interactions.RDS")

column_prep <- readRDS("Interactions/AdditionalDataset/mccase_training_column_prep.RDS")
column_prep$baselevel = c(NA,"M","3","3",NA,"5",NA)

# Data sets to evaluate (names must match the saved evaluation results)
list_of_generated_datasets = list(
  "training" = modelling_data,
  "MICE_PART_SYN" = MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x,
  "MICE_FULL_SYN" = MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x,
  "MICE_VV" = Volker_Vink_5x,
  "MICE_TABULATOR" = MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x,
  "CTGAN" = CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x,
  "CTGAN_MICE" = REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x,
  "CTGAN_WITH_AE" = CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels,
  "CTGAN_WITH_AE_MICE" = CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x,
  "VAE_JAMOTTON" = VAE_interactions_5x,
  "COTE_MC_WGAN_GP" = COTE_MC_WGAN_GP 
)

# Converts the categorical columns to factors with the base levels from
# column_prep (so that all data sets use the same reference levels).
adjust_data_types <- function(data_in, column_prep) {
  for (col in column_prep$col_name[column_prep$type != "numeric"]) {
    if (!is.factor(data_in[[col]])) {
      data_in[[col]] = factor(data_in[[col]])
    }
    data_in[[col]] = relevel(data_in[[col]], ref = column_prep$baselevel[[which(column_prep$col_name == col)]])
  }
  return(data_in)
}

#Adjust all factor columns to use correct baselevel for modelling and split data into list staright away
list_of_generated_datasets <- sapply(list_of_generated_datasets,FUN = function(method_datasets){
  if(methods::is(method_datasets,"list")){
    method_datasets_adjusted = lapply(method_datasets,FUN = function(data_in){
      data_in_adjusted = adjust_data_types(data_in,column_prep)
      return(data_in_adjusted)
    })
  }else{
    if(identical(method_datasets,modelling_data)){
      method_datasets_adjusted = adjust_data_types(method_datasets,column_prep)
    }else{
      method_datasets_adjusted = lapply(split_part(method_datasets,parts = nrow(method_datasets) %/% nrow(modelling_data)), FUN = function(data_in){return(adjust_data_types(data_in,column_prep))})
    }
  }
  return(method_datasets_adjusted)
},simplify = FALSE,USE.NAMES = TRUE)

Comparsion_results_int <- readRDS("Interactions/AdditionalDataset/Results/Comparsion_interaction_results_2026_08_09_18_23_51_017351.RDS")

# 1. Categorical columns: MAE / MAPE of category proportions ----------------
# Mean absolute difference between the category proportions of new_vec and
# original_vec (over the categories of original_vec).
calculate_MAE <- function(original_vec, new_vec){
  values = unique(original_vec)
  MAEs = sapply(values,function(x){
    original_vec_prop = sum(original_vec == x)/length(original_vec)
    new_vec_prop = sum(new_vec == x)/length(new_vec)
    return(abs(original_vec_prop - new_vec_prop))
  },simplify = TRUE
  )
  return(mean(MAEs))
}

# Mean absolute percentage difference of the category proportions (relative
# to the proportion in original_vec).
calculate_MAPE <- function(original_vec, new_vec){
  values = unique(original_vec)
  MAPEs = sapply(values,function(x){
    original_vec_prop = sum(original_vec == x)/length(original_vec)
    new_vec_prop = sum(new_vec == x)/length(new_vec)
    return(abs(original_vec_prop - new_vec_prop)/original_vec_prop)
  },simplify = TRUE
  )
  return(mean(MAPEs))
}


# Computes the categorical MAE / MAPE for all methods (in parallel) and stores
# them in Comparsion_results[[method]][[index_k]][["CAT_MAE_MAPE"]].
collect_all_categorical_MAE_and_MAPE <- function(list_of_datasets,original_data,parts_vec,ncores,categorical_columns,Comparsion_results){
  
  if (as.character(ncores) == '-1') {
    cl = parallel::makeCluster(parallel::detectCores(),outfile = paste0("Interactions/AdditionalDatasetWORKER_OUTFILE_LIN_ADD_TEST_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
    parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
    doParallel::registerDoParallel(cl)
  } else if (as.character(ncores) == '1') {
    foreach::registerDoSEQ()
  } else{
    cl = parallel::makeCluster(ncores,outfile = paste0("Interactions/AdditionalDatasetWORKER_OUTFILE_LIN_ADD_TEST_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
    parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
    doParallel::registerDoParallel(cl)
  }
  
  # for(i in seq(length(list_of_datasets))){
  #   new_data = list_of_datasets[[i+1]]
  #   parts = parts_vec[[i+1]]
  #   out = collect_single_categorical_MAE_and_MAPE(original_data,new_data,categorical_columns,parts)
  # }
  
  MAE_MAPE = foreach::foreach(i = seq(length(list_of_datasets)),
                               .export = c("list_of_datasets","parts_vec","categorical_columns","original_data","collect_single_categorical_MAE_and_MAPE","calculate_MAE","calculate_MAPE","split_part"),
                              .packages = c("tidyverse")
  ) %dopar% {
    new_data = list_of_datasets[[i]]
    parts = parts_vec[[i]]
    out = collect_single_categorical_MAE_and_MAPE(original_data,new_data,categorical_columns,parts)
    return(out)
  }
  names(MAE_MAPE) <- names(list_of_datasets)
  
  for(i in seq(length(MAE_MAPE))){
    dataset = names(MAE_MAPE)[i]
    for(j in seq(length(MAE_MAPE[[i]]))){
      index = names(MAE_MAPE[[dataset]])[[j]]
      Comparsion_results[[dataset]][[index]][["CAT_MAE_MAPE"]] <- MAE_MAPE[[i]][[j]]
    }
  }
  return(Comparsion_results)
}

# Categorical MAE / MAPE per column for each data set of one method.
collect_single_categorical_MAE_and_MAPE <- function(original_data,new_data,categorical_columns,parts){
  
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
    output[[part]] = list()
    for(col in categorical_columns){
      original_vec = original_data[[col]]
      new_vec = new_data_selected[[col]]
      output[[part]][[col]] <- list(
        "MAE" = calculate_MAE(original_vec,new_vec),
        "MAPE" = calculate_MAPE(original_vec,new_vec)
      )
    }
  }
  
  names(output) <- paste0("index_",seq(length(list_data_parts)))
  
  return(output)
  
  
  
  return(output)
}

# Run step 1
Comparsion_results_int_aug = collect_all_categorical_MAE_and_MAPE(
  list_of_datasets = list_of_generated_datasets,
  original_data = modelling_data,
  parts_vec = c(1,rep(5,length(list_of_generated_datasets)-1)),
  ncores = ncores,
  categorical_columns = column_prep$col_name[which(column_prep$type!="numeric")],
  Comparsion_results = Comparsion_results_int
)

# 2. Numeric columns: binned proportions ------------------------------------
# Bins a numeric vector into `number_of_cuts` quantile bins of the original data
# (columns with fewer distinct values are kept as factors).
create_binning <- function(original_vec,number_of_cuts = 10){
  
  nr_unique_values = length(unique(original_vec))
  if(nr_unique_values < number_of_cuts){
    return(factor(original_vec,levels = unique(original_vec)))
  }else{
    
    
    nbins = 1
    while_loop = TRUE
    while(while_loop){
      breaks = unique(quantile(original_vec,probs = seq(0,1,1/nbins)))
      breaks = c(-Inf,breaks)
      if(length(unique(breaks)) == number_of_cuts+1){
        while_loop = FALSE
      } else if(length(unique(breaks)) >= number_of_cuts+1 | nbins > nr_unique_values){
        stop("Desired number of cuts is not possible, please use another value")
      }else{
        nbins = nbins + 1
      }
    }
    breaks[length(breaks)] = Inf
    return(cut(original_vec,breaks = breaks,labels = breaks[-length(breaks)],right = TRUE))}
}

# Applies the bins of the original data to new data.
impose_binning <- function(binned_original_vec,new_vec,number_of_cuts = 10){
  unique_cuts = as.numeric(levels(binned_original_vec))
  if(length(unique_cuts) < number_of_cuts){
    if(length(unique(new_vec)) > length(unique_cuts)){
      warning(paste0("Observed case where number of unique values in new data is greater than in original data. Values greater than maximal original value will be grouped"))
    }
    new_binned = cut(new_vec,breaks = c(as.numeric(levels(binned_original_vec)),Inf),labels = levels(binned_original_vec),right = FALSE)
  }else{
    breaks = c(as.numeric(levels(binned_original_vec)),Inf)
    new_vec = as.numeric(new_vec)
    new_binned = cut(new_vec,breaks = breaks,labels = breaks[-length(breaks)],right = TRUE)
  }
  
  return(new_binned)
}

# Chi-square test and MAE / MAPE of the bin proportions per numeric column for
# each data set of one method.
collect_single_binned_numerical_test <- function(original_data,new_data,numerical_columns,parts,number_of_cuts = 10){
  
  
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
    cat(paste0("Working on index ", part,"\n"))
    new_data_selected = list_data_parts[[part]]
    output[[part]] = list()
    for(col in numerical_columns){
      cat(paste0("Working on column ", col,"\n"))
      original_vec = original_data[[col]]
      new_vec = new_data_selected[[col]]
      original_binned = create_binning(original_vec,number_of_cuts)
      new_binned = impose_binning(original_binned,new_vec,number_of_cuts)
      output[[part]][[col]] <- list(
        "CHIsq" = chisq.test(x = table(new_binned),p = table(original_binned),rescale.p = TRUE),
        "MAE" = calculate_MAE(original_binned,new_binned),
        "MAPE" = calculate_MAPE(original_binned,new_binned)
      )
      cat(paste0("*************************************************\n"))
    }
    cat(paste0("------------------------------------------------\n"))
  }
  
  names(output) <- paste0("index_",seq(length(list_data_parts)))
  
  return(output)
}

# Runs the binned tests for all methods and stores them in
# Comparsion_results[[method]][[index_k]][["numeric_col_test"]][["NUMERICAL_BINS"]].
collect_all_binned_numerical_tests <- function(list_of_datasets = list_of_generated_datasets,
                                               original_data = modelling_data,
                                               parts_vec = c(1,rep(5,length(list_of_generated_datasets)-1)),
                                               ncores = ncores,
                                               categorical_columns = column_prep$col_name[which(column_prep$type!="numeric")],
                                               Comparsion_results = Comparsion_results_int
){
  
  if (as.character(ncores) == '-1') {
    cl = parallel::makeCluster(parallel::detectCores(),outfile = paste0("Interactions/AdditionalDatasetWORKER_OUTFILE_LIN_ADD_TEST_NUM_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
    parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
    doParallel::registerDoParallel(cl)
  } else if (as.character(ncores) == '1') {
    foreach::registerDoSEQ()
  } else{
    cl = parallel::makeCluster(ncores,outfile = paste0("Interactions/AdditionalDatasetWORKER_OUTFILE_LIN_ADD_TEST_NUM_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
    parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
    doParallel::registerDoParallel(cl)
  }
  
  # for(i in seq(length(list_of_datasets))){
  #   new_data = list_of_datasets[[i+1]]
  #   parts = parts_vec[[i+1]]
  #   out = collect_single_categorical_MAE_and_MAPE(original_data,new_data,categorical_columns,parts)
  # }
  
  Binned_tests = foreach::foreach(i = seq(length(list_of_datasets)),
                                  
                                   .export = c("list_of_datasets","parts_vec","column_prep","original_data","collect_single_binned_numerical_test","create_binning","impose_binning","calculate_MAE","calculate_MAPE","split_part"),
                                  .packages = c("tidyverse")
  ) %dopar% {
    cat(paste0("Working on dataset ", names(list_of_datasets)[i],"\n"))
    new_data = list_of_datasets[[i]]
    parts = parts_vec[[i]]
    out = collect_single_binned_numerical_test(original_data,new_data,column_prep$col_name[which(column_prep$type=="numeric")],parts)
    return(out)
  }
  names(Binned_tests) <- names(list_of_datasets)
  
  for(i in seq(length(Binned_tests))){
    dataset = names(Binned_tests)[i]
    for(j in seq(length(Binned_tests[[i]]))){
      index = names(Binned_tests[[dataset]])[[j]]
      Comparsion_results[[dataset]][[index]][["numeric_col_test"]][["NUMERICAL_BINS"]] <- Binned_tests[[i]][[j]]
    }
  }
  return(Comparsion_results)
}

# Run step 2
Comparsion_results_int_aug = collect_all_binned_numerical_tests(
  list_of_datasets = list_of_generated_datasets,
  original_data = modelling_data,
  parts_vec = c(1,rep(5,length(list_of_generated_datasets)-1)),
  ncores = ncores,
  categorical_columns = column_prep$col_name[which(column_prep$type!="numeric")],
  Comparsion_results = Comparsion_results_int_aug
)


# 3. Pairwise proportion tables ---------------------------------------------
# MAE / MAPE between the two-way proportion tables of a column pair in the
# original and the new data (empty original cells use 1 as MAPE denominator).
gather_pair_wise_vector_MAE_MAPE = function(original_value_vec_1,original_value_vec_2,value_vec_1,value_vec_2){
  pair_wise_table_original = table(original_value_vec_1,original_value_vec_2) %>% prop.table()
  pair_wise_table_new = table(value_vec_1,value_vec_2) %>% prop.table()
  
  pair_wise_table_original_numerator = ifelse(pair_wise_table_original == 0,1,pair_wise_table_original)
  
  MAE = abs(pair_wise_table_original - pair_wise_table_new) %>% mean()
  MAPE = (abs(pair_wise_table_original - pair_wise_table_new)/pair_wise_table_original_numerator) %>% mean(na.rm=TRUE)
  
  return(list("MAE" = MAE, "MAPE" = MAPE))
}

# Pairwise MAE / MAPE for all column pairs (numeric columns binned) for each
# data set of one method.
collect_single_pair_wise_MAE_MAPE = function(original_data,new_data,column_prep_in,parts,number_of_cuts = 10){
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
    cat(paste0("Working on index ", part,"\n"))
    new_data_selected = list_data_parts[[part]]
    new_data_selected = new_data_selected[,colnames(original_data)]
    output[[part]] = list()
    cols_processed = c()
    for(col_i in colnames(new_data_selected)){
      cols_processed = c(cols_processed,col_i)
      for(col_j in colnames(new_data_selected)[-which(colnames(new_data_selected) %in% cols_processed)]){
        cat(paste0("Working on column '", col_i,"' and '",col_j,"'\n"))
        
        if(column_prep_in$type[column_prep_in$col_name == col_i] == "numeric"){
          original_vec_1 = create_binning(original_data[[col_i]],number_of_cuts)
          new_vec_1 = impose_binning(original_vec_1,new_data_selected[[col_i]],number_of_cuts)
        }else{
          original_vec_1 = original_data[[col_i]]
          new_vec_1 = new_data_selected[[col_i]]
        }
        
        if(column_prep_in$type[column_prep_in$col_name == col_j] == "numeric"){
          original_vec_2 = create_binning(original_data[[col_j]],number_of_cuts)
          new_vec_2 = impose_binning(original_vec_2,new_data_selected[[col_j]],number_of_cuts)
        }else{
          original_vec_2 = original_data[[col_j]]
          new_vec_2 = new_data_selected[[col_j]]
        }
        
        MAE_MAPE = gather_pair_wise_vector_MAE_MAPE(original_vec_1,original_vec_2,new_vec_1,new_vec_2)
        
        output[[part]][[paste0(col_i,"_AND_",col_j)]] <- MAE_MAPE
        cat(paste0("*************************************************\n"))
      }
    }
    cat(paste0("------------------------------------------------\n"))
  }
  
  names(output) <- paste0("index_",seq(length(list_data_parts)))
  
  return(output)
}

# Runs the pairwise comparison for all methods and stores it in
# Comparsion_results[[method]][[index_k]][["interactions"]][["pair_wise_test"]].
collect_all_pair_wise_MAE_MAPE <- function(list_of_datasets = list_of_generated_datasets,
                                           original_data = modelling_data,
                                           parts_vec = c(1,rep(5,length(list_of_generated_datasets)-1)),
                                           ncores = ncores,
                                           column_prep_in = column_prep,
                                           Comparsion_results = Comparsion_results_int
){
  
  if (as.character(ncores) == '-1') {
    cl = parallel::makeCluster(parallel::detectCores(),outfile = paste0("Interactions/AdditionalDatasetWORKER_OUTFILE_LIN_ADD_TEST_PAIRWISE_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
    parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
    doParallel::registerDoParallel(cl)
  } else if (as.character(ncores) == '1') {
    foreach::registerDoSEQ()
  } else{
    cl = parallel::makeCluster(ncores,outfile = paste0("Interactions/AdditionalDatasetWORKER_OUTFILE_LIN_ADD_TEST_PAIRWISE_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
    parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
    doParallel::registerDoParallel(cl)
  }
  
  Pair_wise_tests = foreach::foreach(i = seq(length(list_of_datasets)),
                                     
                                      .export = c("collect_single_pair_wise_MAE_MAPE","original_data","column_prep","list_of_datasets","parts_vec","gather_pair_wise_vector_MAE_MAPE","create_binning","impose_binning","calculate_MAE","calculate_MAPE","split_part"),
                                     .packages = c("tidyverse")
  ) %dopar% {
    cat(paste0("Working on dataset ", names(list_of_datasets)[i],"\n"))
    new_data = list_of_datasets[[i]]
    parts = parts_vec[[i]]
    out = collect_single_pair_wise_MAE_MAPE(original_data,new_data,column_prep,parts,number_of_cuts = 10)
    return(out)
  }
  names(Pair_wise_tests) <- names(list_of_datasets)
  
  for(i in seq(length(Pair_wise_tests))){
    dataset = names(Pair_wise_tests)[i]
    for(j in seq(length(Pair_wise_tests[[i]]))){
      index = names(Pair_wise_tests[[dataset]])[[j]]
      Comparsion_results[[dataset]][[index]][["interactions"]][["pair_wise_test"]] <- Pair_wise_tests[[i]][[j]]
    }
  }
  return(Comparsion_results)
}

# Run step 3
Comparsion_results_int_aug = collect_all_pair_wise_MAE_MAPE(
  list_of_datasets = list_of_generated_datasets,
  original_data = modelling_data,
  parts_vec = c(1,rep(5,length(list_of_generated_datasets)-1)),
  ncores = ncores,
  column_prep_in = column_prep,
  Comparsion_results = Comparsion_results_int_aug
)

# 4. Correlation matrices ---------------------------------------------------
# Recomputes the correlation matrices of the numeric columns for the MICE- and
# COTE-based data sets; the other methods keep their saved matrices.
recalculate_correlation_mtx <- function(list_of_datasets,
                                        original_data,
                                        parts_vec = c(1,rep(5,length(list_of_generated_datasets)-1)),
                                        ncores = ncores,
                                        column_prep_in = column_prep,
                                        Comparsion_results = Comparsion_results_linear){
  if (as.character(ncores) == '-1') {
    cl = parallel::makeCluster(parallel::detectCores(),outfile = paste0("Interactions/AdditionalDataset/WORKER_OUTFILE_INT_ADD_TEST_CORR_NEW_MTX_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
    parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
    doParallel::registerDoParallel(cl)
  } else if (as.character(ncores) == '1') {
    foreach::registerDoSEQ()
  } else{
    cl = parallel::makeCluster(ncores,outfile = paste0("Interactions/AdditionalDataset/WORKER_OUTFILE_INT_ADD_TEST_CORR_NEW_MTX_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
    parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
    doParallel::registerDoParallel(cl)
  }
  
  
  Comparsion_result_with_new_MTX = foreach::foreach(i = seq(length(list_of_datasets)),
                                                     .export = c("list_of_datasets","parts_vec","column_prep_in","original_data","Comparsion_results","split_part"),
                                                    .packages = c("tidyverse","Hmisc")
  ) %dopar% {
    dataset = names(list_of_datasets)[i]
    cat(paste0("Working on dataset ", dataset ,"\n"))
    # if(!grepl("*MICE*|*COTE_MC_WGAN_GP*",dataset)){
    #   return(Comparsion_results[[dataset]])
    # }else{
      new_data = list_of_datasets[[i]]
      parts = parts_vec[[i]]
      
      if(methods::is(new_data,"list")){
        new_data_parts = new_data
      }else{
        new_data_parts = split_part(new_data, parts)
      }
      
      numeric_cols = column_prep_in$col_name[which(column_prep_in$type == "numeric")]
      
      for(part in seq(length(new_data_parts))){
        cat(paste0("Working on index ", part,"\n"))
        new_data_selected = new_data_parts[[part]]
        
        Correlation_matricies = list(
          "Within_Pearson" = Hmisc::rcorr(as.matrix(new_data_selected[,numeric_cols]),type = "pearson"),
          "Within_Spearman" = Hmisc::rcorr(as.matrix(new_data_selected[,numeric_cols]),type = "spearman"),
          "Between_Pearson" = Hmisc::rcorr(x = as.matrix(original_data[,numeric_cols]),y = as.matrix(new_data_selected[,numeric_cols]),type = "pearson"),
          "Between_Spearman" = Hmisc::rcorr(x = as.matrix(original_data[,numeric_cols]),y = as.matrix(new_data_selected[,numeric_cols]),type = "spearman")
        )
        
        Comparsion_results[[dataset]][[paste0("index_",part)]][["numeric_col_test"]][["Correlation_matricies"]] <- Correlation_matricies
      }
      return(Comparsion_results[[dataset]])
    # }
  }
  
  names(Comparsion_result_with_new_MTX) = names(list_of_datasets)
  
  return(Comparsion_result_with_new_MTX)
}

# Run step 4a
Comparsion_results_int_aug = recalculate_correlation_mtx(
  list_of_datasets = list_of_generated_datasets,
  original_data = modelling_data,
  parts_vec = c(1,rep(5,length(list_of_generated_datasets)-1)),
  ncores = ncores,
  column_prep_in = column_prep,
  Comparsion_results = Comparsion_results_int_aug
)

# Absolute error and absolute percentage error of each element of the lower
# triangle (incl. diagonal) of a correlation matrix vs. the original matrix.
gather_correlation_mtx_MAE_MAPE <- function(original_correlation_MTX,new_correlation_MTX){
  original_correlation_MTX_vec = original_correlation_MTX[lower.tri(original_correlation_MTX,diag=TRUE)]
  new_correlation_MTX_vec = new_correlation_MTX[lower.tri(new_correlation_MTX,diag=TRUE)]
  
  row_count = length(rownames(original_correlation_MTX))
  col_count = length(colnames(original_correlation_MTX))
  el_count = row_count * col_count
  
  removal_times = el_count/row_count - 1
  idx_seq = seq(el_count)
  
  el_to_remove = c()
  
  for(j in seq(removal_times)){
    starting_idx = j * row_count + 1
    remove_seq = seq(starting_idx,starting_idx + j - 1)
    el_to_remove = c(el_to_remove,remove_seq)
  }
  
  name_combinations = expand.grid(rownames(original_correlation_MTX),colnames(original_correlation_MTX))[-c(el_to_remove),]#There is a sequence formula, but I did not bother with it.
  
  name_combinations$original_correlation = original_correlation_MTX_vec
  name_combinations$new_correlation = new_correlation_MTX_vec
  
  name_combinations$AE = abs(name_combinations$original_correlation - name_combinations$new_correlation)
  name_combinations$APE = abs(abs(name_combinations$original_correlation - name_combinations$new_correlation)/name_combinations$original_correlation)
  
  return(name_combinations)
}

# Errors of the within-data Pearson correlation matrix of every data set vs.
# the training data; stored in [["interactions"]][["Within_Pearson_MAE_MAPE"]].
collect_all_correlation_MTX_MAE_MAPE <- function(ncores = ncores,
                                                 Comparsion_results = Comparsion_results_int
){
  
  if (as.character(ncores) == '-1') {
    cl = parallel::makeCluster(parallel::detectCores(),outfile = paste0("Interactions/AdditionalDataset/WORKER_OUTFILE_LIN_ADD_TEST_CORR_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
    parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
    doParallel::registerDoParallel(cl)
  } else if (as.character(ncores) == '1') {
    foreach::registerDoSEQ()
  } else{
    cl = parallel::makeCluster(ncores,outfile = paste0("Interactions/AdditionalDataset/WORKER_OUTFILE_LIN_ADD_TEST_CORR_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
    parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
    doParallel::registerDoParallel(cl)
  }
  
  original_correlation_mtx = Comparsion_results$training$index_1$numeric_col_test$Correlation_matricies$Within_Pearson$r
  
  
  
  corrlation_MTX_MAE_MAPE = foreach::foreach(i = seq(length(Comparsion_results)),
                                             
                                              .export = c("Comparsion_results","original_correlation_mtx","gather_correlation_mtx_MAE_MAPE"),
                                             .packages = c("tidyverse")
  ) %dopar% {
    cat(paste0("Working on dataset ", names(Comparsion_results)[i],"\n"))
    out = list()
    for(index in names(Comparsion_results[[i]])[grepl("index_",names(Comparsion_results[[i]]))]){
      new_correlation_mtx = Comparsion_results[[i]][[index]]$numeric_col_test$Correlation_matricies$Within_Pearson$r
      out[[index]] = gather_correlation_mtx_MAE_MAPE(original_correlation_mtx,new_correlation_mtx)
    }
    return(out)
  }
  names(corrlation_MTX_MAE_MAPE) <- names(Comparsion_results)
  
  for(i in seq(length(corrlation_MTX_MAE_MAPE))){
    dataset = names(corrlation_MTX_MAE_MAPE)[i]
    for(j in seq(length(corrlation_MTX_MAE_MAPE[[i]]))){
      index = names(corrlation_MTX_MAE_MAPE[[dataset]])[[j]]
      Comparsion_results[[dataset]][[index]][["interactions"]][["Within_Pearson_MAE_MAPE"]] <- corrlation_MTX_MAE_MAPE[[i]][[j]]
    }
  }
  return(Comparsion_results)
}

# Run step 4b
Comparsion_results_int_aug <- collect_all_correlation_MTX_MAE_MAPE(
  ncores = ncores,
  Comparsion_results = Comparsion_results_int_aug
)

# 5. Cramer's V --------------------------------------------------------------
# Matrix of pairwise Cramer's V between the categorical columns.
get_cramerv_mtx = function(data_in,column_prep){
  categorical_cols = column_prep$col_name[column_prep$type != "numeric"]
  cramerv_mtx = matrix(NA,nrow = length(categorical_cols),ncol = length(categorical_cols))
  rownames(cramerv_mtx) = categorical_cols
  colnames(cramerv_mtx) = categorical_cols
  
  for(i in seq(length(categorical_cols))){
    for(j in seq(length(categorical_cols))){
      if(i == j){
        cramerv_mtx[i,j] = 1
      }else{
        cramerv_mtx[i,j] = rcompanion::cramerV(data_in[[categorical_cols[i]]],data_in[[categorical_cols[j]]])
      }
    }
  }
  
  return(cramerv_mtx)
}

# Cramer's V matrix of every data set and its errors vs. the training data;
# stored in [["interactions"]][["cramerv"]].
collect_all_cramerv_MTX_MAE_MAPE <- function(list_of_datasets,
                                             original_data,
                                             parts_vec = c(1,rep(5,length(list_of_generated_datasets)-1)),
                                             ncores = ncores,
                                             column_prep_in = column_prep,
                                             Comparsion_results = Comparsion_results_linear
){
  
  if (as.character(ncores) == '-1') {
    cl = parallel::makeCluster(parallel::detectCores(),outfile = paste0("Linear/AdditionalDataset/WORKER_OUTFILE_LIN_ADD_TEST_CRAMER_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
    parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
    doParallel::registerDoParallel(cl)
  } else if (as.character(ncores) == '1') {
    foreach::registerDoSEQ()
  } else{
    cl = parallel::makeCluster(ncores,outfile = paste0("Linear/AdditionalDataset/WORKER_OUTFILE_LIN_ADD_TEST_CRAMER_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
    parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
    doParallel::registerDoParallel(cl)
  }
  
  original_correlation_mtx = get_cramerv_mtx(original_data,column_prep_in)
  
  
  
  cramerv_MTX_MAE_MAPE = foreach::foreach(i = seq(length(list_of_datasets)),
                                          
                                          .export = c("Comparsion_results","original_correlation_mtx","get_cramerv_mtx","gather_correlation_mtx_MAE_MAPE","split_part","parts_vec"),
                                          .packages = c("tidyverse","rcompanion")
  ) %dopar% {
    new_data = list_of_datasets[[i]]
    data_name = names(list_of_datasets)[i]
    parts = parts_vec[[i]]
    cat(paste0("Working on dataset ", data_name,"\n"))
    
    if(methods::is(new_data,"list")){
      new_data_parts = new_data
    }else{
      new_data_parts = split_part(new_data, parts)
    }
    
    out = list()
    
    for(part in seq(length(new_data_parts))){
      cat(paste0("Working on index ", part,"\n"))
      new_data_selected = new_data_parts[[part]]
      
      cramer_v_mtx = get_cramerv_mtx(new_data_selected,column_prep_in)
      
      out[[paste0("index_",part)]][["cramerv"]][["MTX"]] <- cramer_v_mtx
      out[[paste0("index_",part)]][["cramerv"]][["MTX_diff"]] <- gather_correlation_mtx_MAE_MAPE(original_correlation_mtx,cramer_v_mtx)
    }
    return(out)
  }
  names(cramerv_MTX_MAE_MAPE) <- names(list_of_datasets)
  
  for(i in seq(length(cramerv_MTX_MAE_MAPE))){
    dataset = names(cramerv_MTX_MAE_MAPE)[i]
    for(j in seq(length(cramerv_MTX_MAE_MAPE[[i]]))){
      index = names(cramerv_MTX_MAE_MAPE[[dataset]])[[j]]
      if(index == "Coefficient_comparsion"){
        next
      }else{
        Comparsion_results[[dataset]][[index]][["interactions"]][["cramerv"]] <- cramerv_MTX_MAE_MAPE[[dataset]][[index]][["cramerv"]]
      }
    }
  }
  return(Comparsion_results)
}

# Run step 5
Comparsion_results_int_aug <- collect_all_cramerv_MTX_MAE_MAPE(list_of_datasets = list_of_generated_datasets,
                                                                  original_data = modelling_data,
                                                                  parts_vec = c(1,rep(5,length(list_of_generated_datasets)-1)),
                                                                  ncores = ncores,
                                                                  column_prep_in = column_prep,
                                                                  Comparsion_results = Comparsion_results_int_aug
)

# Save the evaluation results with all added metrics
saveRDS(Comparsion_results_int_aug,paste0("Interactions/AdditionalDataset/Results/Comparsion_results_",gsub(" |-|:|\\.","_",as.character(Start_Time_0)),"_and_MAE_MAPE_with_Numerical_Bins_and_recalculated_mtx.RDS"))
