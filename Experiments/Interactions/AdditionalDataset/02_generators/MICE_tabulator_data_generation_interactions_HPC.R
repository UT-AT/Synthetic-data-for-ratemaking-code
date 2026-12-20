# =============================================================================
# File    : MICE_tabulator_data_generation_interactions_HPC.R
# Group   : 02 Generators | MICE_TABULATOR | Additional dataset (mccase), interactions
# Purpose : MICE version of the "tabulator" idea (Neves et al. 2022): all
#           cells of the training data are randomly partitioned into disjoint
#           blocks of tabulator_prop = 20% of the cells (5 blocks). For each
#           block, only those cells are set to NA in the original data and
#           imputed with random-forest MICE (maxit = 5); the imputed values are
#           written into the synthetic copy. After all blocks every cell has
#           been replaced exactly once. Repeated for 5 seeds.
# Inputs  : Interactions/AdditionalDataset/InputData/mccase_training_interactions.RDS
# Outputs : Interactions/AdditionalDataset/GeneratedData/MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x.RDS
#           (list of 5 synthetic data sets, one per seed 2024:2028)
# Run on  : UT HPC via MICE_tabulator_data_generation_interactions_HPC.sh; the number of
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

# Share of cells amputed and imputed per block, and the training data
tabulator_prop <- 0.2
modelling_data <- readRDS("Interactions/AdditionalDataset/InputData/mccase_training_interactions.RDS")

# Orginial data only ------------------------------------------------------
# Register the parallel backend (worker logs written to Interactions/AdditionalDataset/WORKER_OUTFILE_*.TXT)
if (as.character(ncores) == '-1') {
  cl = parallel::makeCluster(parallel::detectCores(),outfile = paste0("Interactions/AdditionalDataset/WORKER_OUTFILE_MICE_TAB_GEN_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
  parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
  doParallel::registerDoParallel(cl)
} else if (as.character(ncores) == '1') {
  foreach::registerDoSEQ()
} else{
  cl = parallel::makeCluster(ncores,outfile = paste0("Interactions/AdditionalDataset/WORKER_OUTFILE_MICE_TAB_GEN_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
  parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
  doParallel::registerDoParallel(cl)
}

# Generate 5 synthetic data sets (one per seed) ---------------------------
vector_of_seeds = 2024:2028
seq_of_cells = seq(nrow(modelling_data)*ncol(modelling_data))

#Parallelize across the seeds
Mice_tabulator_data <- foreach::foreach(seed = vector_of_seeds, .packages = c("mice", "tidyverse")) %dopar% {
  set.seed(seed)
  # Partition all cell indices into disjoint random blocks of tabulator_prop
  # of the cells (the last block takes the remainder if it does not divide evenly)
  sum = 0
  split_correspondence_df = data.frame("cells" = NULL, "split" = NULL)
  seq_of_cells_left = seq_of_cells
  i = 1
  while (sum < 1) {
    if (sum + tabulator_prop > 1) {
      cat(
        paste0(
          "Selected tabulator_prop ",
          tabulator_prop,
          " is not able to tabulate the dataset evenly. \n"
        )
      )
      cat(
        paste0(
          "Last part of the tabulator contains only",
          length(seq_of_cells_left),
          "(",
          length(seq_of_cells_left) / length(seq_of_cells),
          ") of cells. \n"
        )
      )
      cells = seq_of_cells_left
      
    } else{
      cells = sample(
        seq_of_cells_left,
        size = tabulator_prop * length(seq_of_cells),
        replace = FALSE
      )
      seq_of_cells_left = seq_of_cells_left[-which(seq_of_cells_left %in% cells)]
    }
    split_correspondence_df = dplyr::bind_rows(split_correspondence_df,
                                               data.frame("cells" = cells, split = i))
    i = i + 1
    sum = sum + tabulator_prop
  }
  
  # Convert linear cell indices into (row, column) positions
  split_correspondence_df$cell_col = split_correspondence_df$cells %% ncol(modelling_data)
  split_correspondence_df$cell_col = ifelse(
    split_correspondence_df$cell_col == 0,
    ncol(modelling_data),
    split_correspondence_df$cell_col
  )
  split_correspondence_df$cell_row = (split_correspondence_df$cells - split_correspondence_df$cell_col) /
    ncol(modelling_data) + 1

  
  # Start from the training data; every block's cells are overwritten below
  sythetic_data = modelling_data
  
  #Comupation for single split in tabulator
  #Could possibly be parallelized across split_values but then returning of values needs to be though off (since different nodes should not change the same data set at the same time)
  for (split_value in unique(split_correspondence_df$split)) {
    corresponding_cells = split_correspondence_df %>% dplyr::filter(split == split_value)
    modelling_data_with_missingness = as.data.frame(unclass(modelling_data), stringsAsFactors =
                                                      TRUE)
    #Make empty missingess matrix
    missingnessMTX = matrix(FALSE,
                            nrow = nrow(modelling_data),
                            ncol = ncol(modelling_data))
    #Add missingness
    for (row in seq(nrow(corresponding_cells))) {
      missingnessMTX[corresponding_cells$cell_row[row], corresponding_cells$cell_col[row]] = TRUE
    }
    
    #Add missingness to the modelling data
    for (col in seq(ncol(missingnessMTX))) {
      replacment = modelling_data_with_missingness[, col]
      replacment[missingnessMTX[, col]] <- NA
      modelling_data_with_missingness[, col] <- replacment
    }
    
    #Train mice
    mice_output <- mice::futuremice(
      data = modelling_data_with_missingness,
      m = 5,
      method = rep("rf", ncol(modelling_data)),
      parallelseed = seed,
      print = TRUE,
      n.core = pmin(ncores, 5),
      maxit = 5
    )
    
    #Impute the missing values
    mice_dataset <- complete(mice_output)
    
    #Append the missing values to the synthetic data
    for (row in seq(nrow(corresponding_cells))) {
      sythetic_data[corresponding_cells$cell_row[row], corresponding_cells$cell_col[row]] = mice_dataset[corresponding_cells$cell_row[row], corresponding_cells$cell_col[row]]
    }
  }
  
  # Return one synthetic data set
  return(sythetic_data)
  
}

# Save the list of synthetic data sets
saveRDS(Mice_tabulator_data,file = "Interactions/AdditionalDataset/GeneratedData/MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x.RDS")
