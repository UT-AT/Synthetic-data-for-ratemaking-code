# =============================================================================
# File    : generated_data_distribution_report_interactions.R
# Group   : 03 Analysis | Distribution report (HTML) | Interactions case study
# Purpose : Interactive HTML report comparing the marginal distribution of every
#           column in the training data and in the FIRST synthetic data set of
#           each method: summary tables plus bar charts (categorical) or density
#           plots (numeric), rendered with plotly.
# Inputs  : the training data, the generated data in Interactions/GeneratedData/ and
#           JCS_TABULATOR_INTERACTIONS.RDS from a separate project folder (JCS_2022,
#           not part of this repository; JCS_TABULATOR is excluded from the paper).
# Outputs : Interactions/Comparison_train_NEW_all_data.HTML (self-contained)
# Usage   : Run interactively with Experiments/ as working directory.
# =============================================================================

library(tidyverse)
library(rlang)
options(pillar.print_max = 400)

setwd("Experiments")

# Number of claims and total exposure per level of `column_group`, with the
# resulting claim frequency (helper, not used below).
findColumnExposure <- function(dataset,column_group){
  dataset %>% group_by({{column_group}}) %>% summarise(
    "EXPOSURE" = sum(exposure),
    "NrOfClaims" = sum(num_claims),
    "Freq" = sum(num_claims)/sum(exposure)
  )
}

# Saves an htmltools tag list as HTML; with selfcontained = TRUE pandoc inlines
# all dependencies and the lib folder is removed.
save_tags <- function(tags,file,selfcontained=f,libdir = "./lib"){
  if(is.null(libdir)){
    libdir <- paste(tools::file_path_sans_ext(basename(file)),"_files",sep="")
  }
  htmltools::save_html(tags,file=file,libdir = libdir)
  if(selfcontained){
    htmlwidgets:::pandoc_self_contained_html(file,file)
    unlink(libdir,recursive = TRUE)
  }
  return(file)
}

# Summary of column `AE` across the data sets: categorical -> counts and
# proportions per level (wide table for display, long table for plotting);
# numeric -> summary() statistics per data set and the values for plotting.
generated_synthetic_data_summary_table <- function(list_of_synthetic_datasets,AE,type){
  if(type == "categorical"){
    out <- list_of_synthetic_datasets %>% lapply(function(x){x %>% group_by(!!rlang::sym(AE)) %>% summarise(count = n(),prop = count/nrow(.)) %>% mutate()})
    i = 1
    for(name_list in names(list_of_synthetic_datasets)){
      out[[i]]$flag = name_list
      i = i+1
    }
    #browser()
    out_1 <- lapply(out,function(x){
      new_col_names = colnames(x)
      new_col_names[which(colnames(x) == "count")] = paste0("count_",unique(x$flag))
      new_col_names[which(colnames(x) == "prop")] = paste0("prop_",unique(x$flag))
      colnames(x) = new_col_names
      return(x %>% select(-flag))
    })
    
    out_1_joined = out_1[[1]]
    
    for(id in seq(length(out_1))){
      if(id == 1){
        next
      }
      out_1_joined = left_join(out_1_joined,out_1[[id]],by =AE)
      
    }
    out_1_joined = out_1_joined %>% select(c(!!rlang::sym(AE),order(colnames(.))))
    
    out_2 <- bind_rows(out)
    return(list(out_1_joined,out_2))
  }
  else{
    out_1 <- list_of_synthetic_datasets %>% lapply(function(x){x %>% pull(!!rlang::sym(AE)) %>% as.numeric() %>% summary()}) %>% bind_rows() %>% as.data.frame()
    rownames(out_1) = names(list_of_synthetic_datasets)
    out_2 <- list_of_synthetic_datasets %>% lapply(function(x){x %>% select(!!rlang::sym(AE))})
    i = 1
    for(name_list in names(list_of_synthetic_datasets)){
      out_2[[i]]$flag = name_list
      i = i+1
    }
    out_2 = bind_rows(out_2)
    
    return(list(out_1,out_2))
  }
  
}

# Builds the HTML report: for every column a summary table and a plot.
make_distribution_report <- function(list_of_synthetic_datasets,column_prep,html_output){
  doc <- htmltools::tagList()
  #Generating interactive report
  for(row in seq(nrow(column_prep))){
    AE = column_prep[row,"col_name"]
    if(column_prep[row,"type"]!="numeric"){
      tables <- generated_synthetic_data_summary_table(list_of_synthetic_datasets,AE,"categorical")
      table <- tables[[1]]
      plot_table <- tables[[2]]
      plot <- ggplot(plot_table,aes(x=!!rlang::sym(AE),y=count,label =prop,fill = flag)) + geom_bar(stat="identity", position = 'dodge')+ylab("Count")+theme_minimal()
      plotly_plot <- plotly::ggplotly(plot)
    }
    else{
      tables <- generated_synthetic_data_summary_table(list_of_synthetic_datasets,AE,"numeric")
      table <- tables[[1]]
      plot_table <- tables[[2]]
      plot <- ggplot(plot_table,aes(x=!!rlang::sym(AE),fill = flag)) + geom_density(adjust = 1.5,alpha=0.4)+ylab("Distribution density")+theme_minimal()
      plotly_plot <- plotly::ggplotly(plot)
    }
    
    doc <- htmltools::tagList(doc,htmltools::h1(paste0("Comparsion for column ", AE, " (type:",column_prep[row,"type"],")")))
    doc <- htmltools::tagList(doc,htmltools::h2("Summary table"))
    doc <- htmltools::tagList(doc,htmltools::HTML(knitr::kable(table) %>%kableExtra::kable_styling(bootstrap_options = "striped",font_size = 12) %>% kableExtra::scroll_box(width="800px",height = "400px"))
    )
    doc <- htmltools::tagList(doc,htmltools::h2("Distribution plot"))
    doc <- htmltools::tagList(doc,htmltools::div(plotly_plot))
  }
  
  
  
  save_tags(doc,file=html_output,selfcontained = TRUE)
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

VAE_interactions_5x <- read_csv("C:/Users/atuttar/OneDrive - Tartu Ülikool/Töölaud/UT_work/Jamotton/fake_data_interactions_5x.csv", col_types = cols(...1 = col_skip(), vehicle_power = col_character()))

# fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_1 <- read_csv("C:/Users/atuttar/OneDrive - Tartu Ülikool/Töölaud/UT_work/JCS_2022/experiments/Interactions/fr_tpl2_policies_train_No_AE_interactions_0.2_one-hot_tabulator_128_mse_1000_sam_1.csv",col_types = cols(vehicle_power = col_character()))
# fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_2 <- read_csv("C:/Users/atuttar/OneDrive - Tartu Ülikool/Töölaud/UT_work/JCS_2022/experiments/Interactions/fr_tpl2_policies_train_No_AE_interactions_0.2_one-hot_tabulator_128_mse_1000_sam_2.csv",col_types = cols(vehicle_power = col_character()))
# fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_3 <- read_csv("C:/Users/atuttar/OneDrive - Tartu Ülikool/Töölaud/UT_work/JCS_2022/experiments/Interactions/fr_tpl2_policies_train_No_AE_interactions_0.2_one-hot_tabulator_128_mse_1000_sam_3.csv",col_types = cols(vehicle_power = col_character()))
# fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_4 <- read_csv("C:/Users/atuttar/OneDrive - Tartu Ülikool/Töölaud/UT_work/JCS_2022/experiments/Interactions/fr_tpl2_policies_train_No_AE_interactions_0.2_one-hot_tabulator_128_mse_1000_sam_4.csv",col_types = cols(vehicle_power = col_character()))
# fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_5 <- read_csv("C:/Users/atuttar/OneDrive - Tartu Ülikool/Töölaud/UT_work/JCS_2022/experiments/Interactions/fr_tpl2_policies_train_No_AE_interactions_0.2_one-hot_tabulator_128_mse_1000_sam_5.csv",col_types = cols(vehicle_power = col_character()))
# 
# JCS_TABULATOR <- bind_rows(
#   fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_1,
#   fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_2,
#   fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_3,
#   fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_4,
#   fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_5
# )
# 
# rm(
#   fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_1,
#   fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_2,
#   fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_3,
#   fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_4,
#   fr_tpl2_policies_train_No_AE_interactions_0_2_one_hot_tabulator_128_mse_1000_sam_5
# )
# 
# saveRDS(JCS_TABULATOR,"C:/Users/atuttar/OneDrive - Tartu Ülikool/Töölaud/UT_work/JCS_2022/experiments/Interactions/JCS_TABULATOR_INTERACTIONS.RDS")

JCS_TABULATOR <- readRDS("C:/Users/atuttar/OneDrive - Tartu Ülikool/Töölaud/UT_work/JCS_2022/experiments/Interactions/JCS_TABULATOR_INTERACTIONS.RDS")

COTE_MC_WGAN_MP <- read_csv("C:/Users/atuttar/OneDrive - Tartu Ülikool/Töölaud/UT_work/Anonymizing-Ratemaking-Datasets-using-GANs/MC-WGAN-GP/COTE_interactions_5x.csv", 
                            col_types = cols(...1 = col_skip(), vehicle_power = col_character()))


test_data <- readRDS("Interactions/fr_tpl2_policies_test.RDS")

column_prep <- readRDS("Interactions/column_prep_for_AE.RDS")

# Report file and the data sets to compare (first synthetic data set of each method)
html_output = "Interactions/Comparison_train_NEW_all_data.HTML"

list_of_generated_datasets = list(
  "training" = modelling_data,
  "CTGAN_WITH_AE" = CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels[seq(nrow(modelling_data)),],
  "CTGAN_WITH_AE_MICE" = CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x[[1]],
  "MICE" = MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x[[1]],
  "CTGAN" = CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x[seq(nrow(modelling_data)),],
  "CTGAN_MICE" = REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x[[1]],
  "MICE_TABULATOR" = MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x[[1]],
  "MICE_ALL_SYN" = MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x[[1]],
  "VAE_JAMOTTON" = VAE_interactions_5x[seq(nrow(modelling_data)),],
  "JCS_TABULATOR" = JCS_TABULATOR[seq(nrow(modelling_data)),],
  "COTE_MC_WGAN_MP" = COTE_MC_WGAN_MP[seq(nrow(modelling_data)),]
)

# Build and save the report
make_distribution_report(list_of_generated_datasets,column_prep,html_output)
