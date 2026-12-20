# =============================================================================
# File    : data_visualization_interactions.R
# Group   : 03 Analysis | Figures | Interactions case study (freMTPL2freq)
# Purpose : Fidelity figures comparing the training data with the synthetic data
#           of every method (all 5 data sets per method pooled):
#             * real vs. synthetic category frequencies of the categorical
#               columns (one panel per method),
#             * Q-Q plots of the numeric columns,
#             * real vs. synthetic frequencies of the numeric columns binned by
#               training-data quantiles (the figure saved by this script).
# Inputs  : the training data and the generated data in Interactions/GeneratedData/
# Outputs : Interactions/Results/DataPlots/categorical_variable_comparsion.png and
#           .../numeric_binned_variable_comparsion.png (save_plots() calls; the
#           Q-Q plot call is commented out)
# Paper   : arXiv:2509.02171, case studies (fidelity figures).
# Usage   : Run interactively with Experiments/ as working directory.
# =============================================================================

# Setup: local interactive session vs. HPC batch run ----------------------
if(interactive()){
  set.seed(2024)
  library(tidyverse)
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
# Splits the rows of `all_data` into `parts` interleaved subsets (parts named 1..parts).
split_part <- function(all_data,parts){
  vector_of_nums = split(seq(nrow(all_data)),seq(nrow(all_data))%%parts)
  if(min(as.numeric(names(vector_of_nums))) == 0){
    names(vector_of_nums) = as.character(as.numeric(names(vector_of_nums))+1)
  }
  output = sapply(vector_of_nums,FUN = function(x){return(all_data[x,])},simplify = FALSE)
  return(output)
}
#due to mistake in MICE code, the data was combined in a weird structure.
#This function fixes this.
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

Volker_Vink_5x <- readRDS("Interactions/GeneratedData/Volker_Vink_Interactions_5x.RDS") %>% purrr::map(.,function(data_in){return( data_in %>% mutate(across(where(is.factor), as.character)) %>% {.[,-c(ncol(.)-1,ncol(.))]})})


test_data <- readRDS("Interactions/fr_tpl2_policies_test.RDS")

column_prep <- readRDS("Interactions/column_prep_for_AE.RDS")

# Data sets to plot (MICE_PART_SYN, MICE_FULL_SYN, ... = labels used in the paper)
list_of_generated_datasets = list(
  "MICE_PART_SYN" = MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x,
  "MICE_FULL_SYN" = MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x,
  "MICE_TABULATOR" = MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x,
  "MICE_VV" = Volker_Vink_5x,
  "CTGAN" = CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x,
  "CTGAN_MICE" = REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x,
  "CTGAN_WITH_AE" = CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels,
  "CTGAN_WITH_AE_MICE" = CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x,
  "VAE_JAMOTTON" = VAE_interactions_5x,
  "COTE_MC_WGAN_GP" = COTE_MC_WGAN_GP
)

#Adjust all factor columns to use correct baselevel for modelling and split data into list staright away
list_of_generated_datasets <- sapply(list_of_generated_datasets,FUN = function(method_datasets){
  if(methods::is(method_datasets,"list")){
    method_datasets_adjusted = lapply(method_datasets,FUN = function(data_in){
      data_in_adjusted = data_in
      return(data_in_adjusted)
    })
  }else{
    if(identical(method_datasets,modelling_data)){
      method_datasets_adjusted = method_datasets
    }else{
      method_datasets_adjusted = split_part(method_datasets,parts = nrow(method_datasets) %/% nrow(modelling_data))
    }
  }
  return(method_datasets_adjusted)
},simplify = FALSE,USE.NAMES = TRUE)


# Categorical frequencies ----------------------------------------------------
# Function to compute relative category frequencies for a dataset
get_frequencies <- function(df, cat_vars) {
  map_dfr(cat_vars, function(var_name) {
    df %>%
      count(.data[[var_name]], name = "freq") %>%
      mutate(
        freq = freq / sum(freq),
        variable = var_name
      ) %>%
      rename(category = 1)
  })
}

# Function to compute category counts for a dataset
get_counts <- function(df, cat_vars) {
  map_dfr(cat_vars, function(var_name) {
    df %>%
      count(.data[[var_name]], name = "count") %>%
      mutate(
        variable = var_name
      ) %>%
      rename(category = 1)
  })
}

# Wrapper function to create the plot
plot_category_frequencies <- function(real_df, synth_list, cat_vars) {
  # 1. Calculate frequencies for real data
  real_freqs <- get_frequencies(real_df, cat_vars) %>%
    rename(real_freq = freq)
  
  # 2. Calculate frequencies for all synthetic datasets in the named list
  synth_freqs <- imap_dfr(synth_list, function(s_dfs, s_name) {
    all_freqs = imap_dfr(s_dfs, function(s_df, s_index) {
      get_counts(s_df, cat_vars) %>%
        mutate(method = s_index)
    }) %>%
      group_by(variable, category) %>%
      summarise(total_count = sum(count)) %>%
      group_by(variable) %>%
      mutate(freq = total_count / sum(total_count)) %>%
      select(variable, category, synth_freq = freq) %>%
      mutate(method = s_name)
  })
  
  # 3. Merge real and synthetic frequencies
  plot_data <- synth_freqs %>%
    inner_join(real_freqs, by = c("variable", "category")) %>%
    mutate(
      method = factor(method, levels = names(synth_list)),
      variable = factor(variable, levels = cat_vars)
    )
  
  # 4. Generate the plot
  ggplot(plot_data, aes(x = real_freq, y = synth_freq, color = variable, shape = variable)) +
    # Identity line (y = x)
    geom_abline(intercept = 0, slope = 1, color = "grey70", linewidth = 0.8) +
    # Category points
    geom_point(size = 2.5, alpha = 0.8) +
    # Facet grid matching the layout (2 rows x 3 columns)
    facet_wrap(~ method,scales = "fixed",nrow = 2,ncol = 5) +
    # Shape scale matching default ggplot2 shapes for categorical levels
    scale_shape_manual(values = c(16, 17, 15, 3,4)) + 
    # Labeling and styling
    labs(
      x = "Real Frequency",
      y = "Synthesized Frequency",
      color = "variable",
      shape = "variable"
    ) +
    theme_bw() +
    theme(
      panel.grid = element_blank(),
      strip.background = element_rect(fill = "white", color = "black"),
      strip.text = element_text(size = 11, face = "plain"),
      axis.title = element_text(size = 12),
      axis.text = element_text(color = "black"),
      legend.title = element_text(size = 12,face = "bold"),
      legend.text = element_text(size = 10),
      legend.position = "bottom"
    )
}

cat_vars = column_prep$col_name[column_prep$type != "numeric"]
plot_category_frequencies(real_df = modelling_data, synth_list = list_of_generated_datasets, cat_vars = cat_vars)

# Q-Q plots of numeric columns ------------------------------------------------
# Function to compute sample quantiles for numeric variables
get_numeric_quantiles <- function(df, num_vars, probs = seq(0.01, 0.99, by = 0.01)) {
  map_dfr(num_vars, function(var_name) {
    tibble(
      variable = var_name,
      quantile_val = quantile(df[[var_name]], probs = probs, na.rm = TRUE),
      prob = probs
    )
  })
}

# Wrapper function to generate the Q-Q plot across synthetic datasets
plot_numeric_qq <- function(real_df, synth_list, num_vars, probs = seq(0.01, 0.99, by = 0.01)) {
  # 1. Calculate quantiles for real data
  real_quantiles <- get_numeric_quantiles(real_df, num_vars, probs = probs) %>%
    rename(real_quantile = quantile_val)
  
  # 2. Calculate quantiles for all synthetic datasets
  synth_quantiles <- imap_dfr(synth_list, function(s_dfs, s_name) {
    imap_dfr(s_dfs, function(s_df, s_index) {
      get_numeric_quantiles(s_df, num_vars, probs = probs) %>%
        mutate(run_id = as.character(s_index))
    }) %>%
      mutate(method = s_name)
  }) %>%
    rename(synth_quantile = quantile_val)
  
  # 3. Join real and synthetic quantiles by variable and probability step
  plot_data <- synth_quantiles %>%
    inner_join(real_quantiles, by = c("variable", "prob")) %>%
    mutate(
      method = factor(method, levels = names(synth_list)),
      variable = factor(variable, levels = num_vars)
    )
  
  # 4. Generate the Q-Q plot
  plots <- map(num_vars, function(var_name) {
    var_data <- filter(plot_data, variable == var_name)
    
    ggplot(var_data, aes(x = real_quantile, y = synth_quantile, color = run_id, linetype = run_id, group = run_id)) +
      # Diagonal reference line (y = x)
      geom_abline(intercept = 0, slope = 1, color = "grey60", linetype = "dashed", linewidth = 0.7) +
      # Lines connecting quantiles per run
      geom_line(linewidth = 0.8, alpha = 0.85) +
      # Quantile sample points
      geom_point(size = 1.2, alpha = 0.7) +
      # Color palette designed for discrete contrast
      scale_color_brewer(palette = "Dark2") +
      facet_wrap(~ method, scales = "free") +
      labs(
        title = paste("Q-Q Plot:", var_name),
        x = paste("Real Quantiles (", var_name, ")", sep = ""),
        y = paste("Synthesized Quantiles (", var_name, ")", sep = ""),
        color = "Synthetic Run",
        linetype = "Synthetic Run"
      ) +
      theme_bw() +
      theme(
        panel.grid = element_blank(),
        strip.background = element_rect(fill = "white", color = "black"),
        strip.text = element_text(size = 11, face = "bold"),
        plot.title = element_text(size = 14, face = "bold"),
        axis.title = element_text(size = 11),
        axis.text = element_text(color = "black"),
        legend.position = "bottom",
        legend.title = element_text(face = "bold")
      )
  })
  
  # Name each list entry by its variable name
  names(plots) <- num_vars
  return(plots)
}
num_vars <- column_prep$col_name[column_prep$type == "numeric"][-which(column_prep$col_name[column_prep$type == "numeric"] == "number_of_claims_artificial")]
plot_numeric_qq(real_df = modelling_data, synth_list = list_of_generated_datasets, num_vars = num_vars)

# Saves a ggplot or a (named) list of ggplots to `output_dir` as image files.
save_plots <- function(plots,
                       plot_name = NULL,
                       output_dir = "plots", 
                       width = 9, 
                       height = 5, 
                       dpi = 300, 
                       device = "png") {
  require(fs)
  require(ggplot2)
  
  # Ensure the destination directory exists
  fs::dir_create(output_dir)
  
  # Case 1: Input is a single ggplot object
  if (inherits(plots, "ggplot")) {
    file_path <- file.path(output_dir, paste0(ifelse(is.null(plot_name),"plot",plot_name),".", device))
    ggsave(file_path, plot = plots, width = width, height = height, dpi = dpi, device = device)
    message(paste("Saved plot to:", file_path))
    return(invisible(file_path))
  }
  
  # Case 2: Input is a list of plots
  if (is.list(plots)) {
    # Generate default names if the list elements are unnamed
    if (is.null(names(plots)) || any(names(plots) == "")) {
      names(plots) <- paste0("plot_", seq_along(plots))
    }
    
    saved_paths <- imap_chr(plots, function(p, plot_name) {
      # Sanitize variable/plot names for safe filenames
      clean_name <- gsub("[^A-Za-z0-9_-]", "_", plot_name)
      file_path <- file.path(output_dir, paste0(clean_name, ".", device))
      
      ggsave(file_path, plot = p, width = width, height = height, dpi = dpi, device = device)
      return(file_path)
    })
    
    message(paste("Successfully saved", length(saved_paths), "plots to directory:", output_dir))
    return(invisible(saved_paths))
  }
  
  stop("Input 'plots' must be a ggplot object or a list of ggplot objects.")
}

save_plots(plot_category_frequencies(real_df = modelling_data, synth_list = list_of_generated_datasets, cat_vars = cat_vars),plot_name = "categorical_variable_comparsion", output_dir = "Interactions/Results/DataPlots")
# save_plots(plot_numeric_qq(real_df = modelling_data, synth_list = list_of_generated_datasets, num_vars = num_vars), output_dir = "Interactions/Results/DataPlots")
# Binned numeric frequencies -------------------------------------------------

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
  # browser()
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

# Wrapper function to create the same categorical plot for binned numeric vars
plot_numeric_binned_frequencies <- function(real_df, synth_list, numeric_vars, number_of_cuts = 10) {
  real_df = real_df %>% mutate(across(all_of(numeric_vars), ~ create_binning(.x, number_of_cuts = number_of_cuts)))
  
  synth_list = lapply(synth_list,FUN = function(method_datasets){
    if(methods::is(method_datasets,"list")){
      method_datasets_adjusted = lapply(method_datasets,FUN = function(data_in){
        data_in_adjusted = data_in %>% mutate(across(all_of(numeric_vars), ~ impose_binning(real_df[[cur_column()]], .x, number_of_cuts = number_of_cuts)))
        return(data_in_adjusted)
      })
    }else{
      method_datasets_adjusted = method_datasets %>% mutate(across(all_of(numeric_vars), ~ impose_binning(real_df[[cur_column()]], .x, number_of_cuts = number_of_cuts)))
    }
    return(method_datasets_adjusted)
  })
  
  plot_out = plot_category_frequencies(real_df = real_df, synth_list = synth_list, cat_vars = numeric_vars)
  return(plot_out)
}

save_plots(plot_numeric_binned_frequencies(real_df = modelling_data, synth_list = list_of_generated_datasets, numeric_vars = num_vars, number_of_cuts = 8),plot_name = "numeric_binned_variable_comparsion", output_dir = "Interactions/Results/DataPlots")
