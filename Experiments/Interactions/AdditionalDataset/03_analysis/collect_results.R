# =============================================================================
# File    : collect_results.R  (AdditionalDataset)
# Group   : 03 Analysis | Results collection and HTML report | Additional dataset (mccase), linear AND interactions
# Purpose : Same as Experiments/Interactions/03_analysis/collect_results.R, for the
#           additional data set: loads the final evaluation results (with the
#           fidelity metrics of Additional_tests_*.R) of the linear and the
#           interactions variant, flattens them into tables averaged over the 5
#           synthetic data sets per method and builds one HTML report each.
# Inputs  : Interactions/AdditionalDataset/Results/Comparsion_results_2026_08_22_..._recalculated_mtx.RDS,
#           Linear/AdditionalDataset/Results/Comparsion_results2026_08_22_..._recalculated_mtx.RDS
# Outputs : self-contained HTML reports in Linear/AdditionalDataset/Results/ and
#           Interactions/AdditionalDataset/Results/
# Usage   : Run interactively (working directory set to Experiments/ below).
# =============================================================================

library(dplyr)
library(ggplot2)
library(plotly)
# tryCatch({
#   Comparsion_results <<- readRDS("Experiments/Interactions/Results/Comparsion_results.RDS")
# },error = function(cond){
#   message(paste0("Following error when reading from Experiments folder, skipping folder\n",cond))
#   Comparsion_results <<- readRDS("Interactions/Results/Comparsion_results.RDS")
#   message("Reading succeeded")
# })

setwd("Experiments")

# Load the final evaluation results of both case studies
Comparsion_results_int <- readRDS("Interactions/AdditionalDataset/Results/Comparsion_results_2026_08_22_14_33_43_801476_and_MAE_MAPE_with_Numerical_Bins_and_recalculated_mtx.RDS")
Comparsion_results_linear <- readRDS("Linear/AdditionalDataset/Results/Comparsion_results2026_08_22_14_34_30_471442_and_MAE_MAPE_with_Numerical_Bins_and_recalculated_mtx.RDS")


# Collect results into tables --------------------------------------------
# Coefficient metrics (Differences_old / _new, MSE_increase) per method and proportion.
collect_beta_results <- function(combine_results){
  out = data.frame()
  for(dataset in names(combine_results)){
    if(dataset == "training"){
      data_props = "data_prop_0"
    }else{
      data_props = names(combine_results[[dataset]][["Coefficient_comparsion"]])  
    }
    for(data_prop in data_props){
      diffs_old = combine_results[[dataset]][["Coefficient_comparsion"]][[data_prop]][["Differences_old"]]
      diffs_new = combine_results[[dataset]][["Coefficient_comparsion"]][[data_prop]][["Differences_new"]]
      MSE_increase = combine_results[[dataset]][["Coefficient_comparsion"]][[data_prop]][["MSE_increase"]]
      row = data.frame("dataset" = dataset,"data_prop" = data_prop,"coef_diff_old" = diffs_old,"coef_diff_new" = diffs_new, "MSE_increase" = MSE_increase)
      out = dplyr::bind_rows(out,row)
    }
  }
  return(out)
}

beta_results <- collect_beta_results(combine_results = Comparsion_results_linear)
beta_results_int <- collect_beta_results(combine_results = Comparsion_results_int)


# Test-set Poisson deviance and RMSE per method, data set, proportion and GLM type.
collect_metric_results <- function(combine_results){
  out = data.frame()
  for(dataset in names(combine_results)){
    indices = names(combine_results[[dataset]])[-which(names(combine_results[[dataset]]) == "Coefficient_comparsion")]
    for(index in indices){
      data_props = names(combine_results[[dataset]][[index]][["model_fitting"]])
      for(data_prop in data_props){
        glm_types = names(combine_results[[dataset]][[index]][["model_fitting"]][[data_prop]])[-which(names(combine_results[[dataset]][[index]][["model_fitting"]][[data_prop]])== "data_prop")]
        for(glm_type in glm_types){
          #Hard code for now but should be made dynamic
          POIDEV = combine_results[[dataset]][[index]][["model_fitting"]][[data_prop]][[glm_type]][["metrics"]][["PoiDev"]]
          RMSE = combine_results[[dataset]][[index]][["model_fitting"]][[data_prop]][[glm_type]][["metrics"]][["RMSE"]]
          row = data.frame("dataset" = dataset,"index" = index,"data_prop" = data_prop,"glm_type" = glm_type,"PoiDev" = POIDEV, "RMSE" = RMSE)
          out = dplyr::bind_rows(out,row)
        }
      }
    }
  }
  return(out)
}
metric_results_int <- collect_metric_results(combine_results = Comparsion_results_int)
metric_results <- collect_metric_results(combine_results = Comparsion_results_linear)

avg_metric_results <- metric_results %>% dplyr::group_by(dataset,data_prop,glm_type) %>% summarise(avg_PoiDev = mean(PoiDev),avg_RMSE = mean(RMSE))
avg_metric_results_int <- metric_results_int %>% dplyr::group_by(dataset,data_prop,glm_type) %>% summarise(avg_PoiDev = mean(PoiDev),avg_RMSE = mean(RMSE))

# Numbers of correct / incorrect / missing variables of the stepwise GLMs.
collect_variable_results <- function(combine_results){
  out = data.frame()
  for(dataset in names(combine_results)){
    indices = names(combine_results[[dataset]])[-which(names(combine_results[[dataset]]) == "Coefficient_comparsion")]
    for(index in indices){
      data_props = names(combine_results[[dataset]][[index]][["model_fitting"]])
      for(data_prop in data_props){
        #Hard code for now but should be made dynamic
        number_correct_variables = combine_results[[dataset]][[index]][["model_fitting"]][[data_prop]][["glm_stepwise"]][["metrics"]][["number_correct_variables"]]
        correct_terms = length(number_correct_variables$correct_terms)
        incorrect_terms = length(number_correct_variables$incorrect_terms)
        missing_terms = length(number_correct_variables$missing_terms)
        row = data.frame("dataset" = dataset,"index" = index,"data_prop" = data_prop,"correct_terms" = correct_terms, "incorrect_terms" = incorrect_terms,"missing_terms" = missing_terms)
        out = dplyr::bind_rows(out,row)
      } 
    }
  }
  return(out)
}

variable_results <- collect_variable_results(Comparsion_results_linear)

avg_variable_results <- variable_results %>% group_by(dataset,data_prop) %>% dplyr::summarize(avg_correct_trems = mean(correct_terms),avg_incorrect_terms = mean(incorrect_terms),avg_missing_terms = mean(missing_terms))

# As collect_variable_results(), also counting missing main effects of selected
# interaction terms (interactions case study).
collect_variable_results_int <- function(combine_results){
  out = data.frame()
  for(dataset in names(combine_results)){
    indices = names(combine_results[[dataset]])[-which(names(combine_results[[dataset]]) == "Coefficient_comparsion")]
    for(index in indices){
      data_props = names(combine_results[[dataset]][[index]][["model_fitting"]])
      for(data_prop in data_props){
        #Hard code for now but should be made dynamic
        number_correct_variables = combine_results[[dataset]][[index]][["model_fitting"]][[data_prop]][["glm_stepwise"]][["metrics"]][["number_correct_variables"]]
        correct_terms = length(number_correct_variables$correct_terms)
        incorrect_terms = length(number_correct_variables$incorrect_terms)
        missing_terms = length(number_correct_variables$missing_terms)
        missing_main_terms = length(number_correct_variables$missing_main_effects)
        row = data.frame("dataset" = dataset,"index" = index,"data_prop" = data_prop,"correct_terms" = correct_terms, "incorrect_terms" = incorrect_terms,"missing_terms" = missing_terms,"missing_main_effects" = missing_main_terms)
        out = dplyr::bind_rows(out,row)
      } 
    }
  }
  return(out)
}

variable_results_int <- collect_variable_results_int(Comparsion_results_int)

avg_variable_results_int <- variable_results_int %>% group_by(dataset,data_prop) %>% dplyr::summarize(avg_correct_trems = mean(correct_terms),avg_incorrect_terms = mean(incorrect_terms),avg_missing_terms = mean(missing_terms),avg_missing_main_effect = mean(missing_main_effects))

# KS and Anderson-Darling test results of the numeric columns per data set.
collect_test_results <- function(combined_results){
  out = data.frame()
  for(dataset in names(combined_results)){
    indicies = names(combined_results[[dataset]])[-which(names(combined_results[[dataset]]) == "Coefficient_comparsion")]
    for(index in indicies){
      num_col_test = names(combined_results[[dataset]][[index]][["numeric_col_test"]][["tests"]][[1]])
      for(num_col in num_col_test){
        #This part has to be hard coded since it relies on the implementation of the test
        test_results_ks = combined_results[[dataset]][[index]][["numeric_col_test"]][["tests"]][[1]][[num_col]][["ks"]]
        test_results_ad = combined_results[[dataset]][[index]][["numeric_col_test"]][["tests"]][[1]][[num_col]][["ad"]]
        row = data.frame("dataset" = dataset,"index" = index,"col" = num_col,"test" = "ks","p_value" = test_results_ks$p.value,"statistic" = test_results_ks$statistic[["D"]],"pass" = ifelse(test_results_ks$p.value < 0.05,1,0),params = NA)
        out = dplyr::bind_rows(out,row)
        row = data.frame("dataset" = dataset,"index" = index,"col" = num_col,"test" = "ad","p_value" = test_results_ad[2],"statistic" = test_results_ad[1],"pass" = ifelse(test_results_ad[2] < 0.05,1,0),params = NA)
        out = dplyr::bind_rows(out,row)
      }
      cat_col_test = names(combined_results[[dataset]][[index]][["categorical_col_test"]][[1]])
      for(cat_col in cat_col_test){
        #This part has to be hard coded since it relies on the implementation of the test
        test_results_chi = combined_results[[dataset]][[index]][["categorical_col_test"]][[1]][[cat_col]][["chisq"]]
        row = data.frame("dataset" = dataset,"index" = index,"col" = cat_col,"test" = "chi","p_value" = test_results_chi$p.value,"statistic" = test_results_chi$statistic,"pass" = ifelse(test_results_chi$p.value < 0.05,1,0),params = paste0("df:",test_results_chi$parameter))
        out = dplyr::bind_rows(out,row)
      }
    }
  }
  rownames(out) <- NULL
  return(out)
}

test_results_linear = collect_test_results(combined_results = Comparsion_results_linear)
# NOTE: test_results_interaction is computed from Comparsion_results_linear.
test_results_interaction = collect_test_results(combined_results = Comparsion_results_linear)

avg_test_results_linear = test_results_linear %>% group_by(dataset,col,test) %>% dplyr::summarize(max_p_value = max(p_value), min_p_value = min(p_value),max_statistic = max(statistic),avg_statistic = mean(statistic),min_statistic = min(statistic),nr_pass= sum(pass),ratio_pass = nr_pass/n())

avg_test_results_interactions = test_results_interaction %>% group_by(dataset,col,test) %>% dplyr::summarize(max_p_value = max(p_value), min_p_value = min(p_value),max_statistic = max(statistic),avg_statistic = mean(statistic),min_statistic = min(statistic),nr_pass= sum(pass),ratio_pass = nr_pass/n())


# MAE / MAPE of the category proportions per categorical column.
collect_MAE_MAPE <- function(combined_results){
  out = data.frame()
  for(dataset in names(combined_results)){
    indicies = names(combined_results[[dataset]])[-which(names(combined_results[[dataset]]) == "Coefficient_comparsion")]
    for(index in indicies){
      cols = names(combined_results[[dataset]][[index]][["CAT_MAE_MAPE"]])
      for(col in cols){
        row = data.frame("dataset" = dataset,"index" = index,"col" = col,"MAE" = combined_results[[dataset]][[index]][["CAT_MAE_MAPE"]][[col]][["MAE"]],"MAPE" = combined_results[[dataset]][[index]][["CAT_MAE_MAPE"]][[col]][["MAPE"]])
        out = dplyr::bind_rows(out,row)
      }
    }
  }
  rownames(out) <- NULL
  return(out)
}

MAE_MAPE_results_linear = collect_MAE_MAPE(combined_results = Comparsion_results_linear)
MAE_MAPE_results_interactions = collect_MAE_MAPE(combined_results = Comparsion_results_int)

avg_MAE_MAPE_results_linear = MAE_MAPE_results_linear %>% group_by(dataset,col) %>% dplyr::summarize(min_MAE = min(MAE),avg_MAE = mean(MAE),max_MAE = max(MAE),min_MAPE = min(MAPE),avg_MAPE = mean(MAPE),max_MAPE = max(MAPE))
avg_MAE_MAPE_results_interactions = MAE_MAPE_results_interactions %>% group_by(dataset,col) %>% dplyr::summarize(min_MAE = min(MAE),avg_MAE = mean(MAE),max_MAE = max(MAE),min_MAPE = min(MAPE),avg_MAPE = mean(MAPE),max_MAPE = max(MAPE))

# MAE / MAPE and chi-square results of the binned numeric columns.
collect_numerical_MAE_MAPE_CHISQ = function(combined_results){
  out = data.frame()
  # browser()
  for(dataset in names(combined_results)){
    indicies = names(combined_results[[dataset]])[-which(names(combined_results[[dataset]]) == "Coefficient_comparsion")]
    for(index in indicies){
      cols = names(combined_results[[dataset]][[index]][["numeric_col_test"]][["NUMERICAL_BINS"]])
      for (col in cols) {
        row = data.frame(
          "dataset" = dataset,
          "index" = index,
          "col" = col,
          "MAE" = combined_results[[dataset]][[index]][["numeric_col_test"]][["NUMERICAL_BINS"]][[col]][["MAE"]],
          "MAPE" = combined_results[[dataset]][[index]][["numeric_col_test"]][["NUMERICAL_BINS"]][[col]][["MAPE"]],
          "chi.sq_statistic" = combined_results[[dataset]][[index]][["numeric_col_test"]][["NUMERICAL_BINS"]][[col]][["CHIsq"]]$statistic,
          "chi.sq_df" = combined_results[[dataset]][[index]][["numeric_col_test"]][["NUMERICAL_BINS"]][[col]][["CHIsq"]]$parameter,
          "chi.sq_p_value" = combined_results[[dataset]][[index]][["numeric_col_test"]][["NUMERICAL_BINS"]][[col]][["CHIsq"]]$p.value
        )
        out = dplyr::bind_rows(out, row)
      }
    }
  }
  rownames(out) <- NULL
  return(out)
}

num_col_MAE_MAPE_CHISQ_linear <- collect_numerical_MAE_MAPE_CHISQ(Comparsion_results_linear)
num_col_MAE_MAPE_CHISQ_int <- collect_numerical_MAE_MAPE_CHISQ(Comparsion_results_int)

# Min / mean / max over the 5 data sets; n_passes counts chi-square p-values < 0.05
avg_num_col_MAE_MAPE_CHISQ_linear <- num_col_MAE_MAPE_CHISQ_linear %>% group_by(dataset, col) %>%
  dplyr::summarize(
  min_MAE = min(MAE),
  avg_MAE = mean(MAE),
  max_MAE = max(MAE),
  min_MAPE = min(MAPE),
  avg_MAPE = mean(MAPE),
  max_MAPE = max(MAPE),
  min_chi.sq_statistic = min(chi.sq_statistic),
  avg_chi.sq_statistic = mean(chi.sq_statistic),
  max_chi.sq_statistic = max(chi.sq_statistic),
  min_chi.sq_df = min(chi.sq_df),
  avg_chi.sq_df = mean(chi.sq_df),
  max_chi.sq_df = max(chi.sq_df),
  n_passes = sum(chi.sq_p_value < 0.05),
  ratio_passes = n_passes / n()
  )

avg_num_col_MAE_MAPE_CHISQ_int <- num_col_MAE_MAPE_CHISQ_int %>% group_by(dataset, col) %>%
  dplyr::summarize(
    min_MAE = min(MAE),
    avg_MAE = mean(MAE),
    max_MAE = max(MAE),
    min_MAPE = min(MAPE),
    avg_MAPE = mean(MAPE),
    max_MAPE = max(MAPE),
    min_chi.sq_statistic = min(chi.sq_statistic),
    avg_chi.sq_statistic = mean(chi.sq_statistic),
    max_chi.sq_statistic = max(chi.sq_statistic),
    min_chi.sq_df = min(chi.sq_df),
    avg_chi.sq_df = mean(chi.sq_df),
    max_chi.sq_df = max(chi.sq_df),
    n_passes = sum(chi.sq_p_value < 0.05),
    ratio_passes = n_passes / n()
  )

# Element-wise errors of the within-data Pearson correlation matrices.
collect_correlation_matrix_differences = function(combined_results){
  out = data.frame()
  # browser()
  for(dataset in names(combined_results)){
    indicies = names(combined_results[[dataset]])[-which(names(combined_results[[dataset]]) == "Coefficient_comparsion")]
    for(index in indicies){
        out = dplyr::bind_rows(out,combined_results[[dataset]][[index]][["interactions"]][["Within_Pearson_MAE_MAPE"]] %>% mutate("dataset" = dataset,"index" = index))
      }
    }
  return(out)
}

correlation_matrix_differences_linear = collect_correlation_matrix_differences(Comparsion_results_linear)
correlation_matrix_differences_int = collect_correlation_matrix_differences(Comparsion_results_int)

avg_correlation_matrix_differences_linear = correlation_matrix_differences_linear %>% group_by(dataset,Var1,Var2) %>% 
  dplyr::summarize(
    mean_cor_original = mean(original_correlation),
    mean_cor_new = mean(new_correlation),
    MAE = mean(AE),
    MAPE = mean(APE),
  )

avg_correlation_matrix_differences_int = correlation_matrix_differences_int %>% group_by(dataset,Var1,Var2) %>% 
  dplyr::summarize(
    mean_cor_original = mean(original_correlation),
    mean_cor_new = mean(new_correlation),
    MAE = mean(AE),
    MAPE = mean(APE),
  )

# Heatmap (plotly) of the mean absolute correlation error per method.
plot_correlation_matrix_differences_MAE = function(avg_correlation_matrix_differences){
  # browser()
  list_of_plots = sapply(unique(avg_correlation_matrix_differences$dataset),function(dataset_in){
    # browser()
    p = plotly::plot_ly(
      data = avg_correlation_matrix_differences %>% dplyr::filter(dataset == dataset_in),
      x = ~Var1,
      y = ~Var2,
      z = ~MAE,
      type = "heatmap",
      colorscale = "Viridis",
      zmin = 0,
      zmax = 0.25
    ) %>% plotly::layout(title = paste0("Original correlation matrix differences in MAE for dataset: ",dataset_in))
    return(p)
  },simplify = FALSE)
  
  names(list_of_plots) = unique(avg_correlation_matrix_differences$dataset)
  return(list_of_plots)
}

correlation_difference_plot_list_linear = plot_correlation_matrix_differences_MAE(avg_correlation_matrix_differences_linear)
correlation_difference_plot_list_int = plot_correlation_matrix_differences_MAE(avg_correlation_matrix_differences_int)

# Element-wise errors of the Cramer's V matrices.
collect_cramerv_matrix_differences = function(combined_results){
  out = data.frame()
  # browser()
  for(dataset in names(combined_results)){
    indicies = names(combined_results[[dataset]])[-which(names(combined_results[[dataset]]) == "Coefficient_comparsion")]
    for(index in indicies){
      out = dplyr::bind_rows(out,combined_results[[dataset]][[index]][["interactions"]][["cramerv"]][["MTX_diff"]] %>% mutate("dataset" = dataset,"index" = index))
    }
  }
  return(out)
}

cramerv_matrix_differences_linear = collect_cramerv_matrix_differences(Comparsion_results_linear)
cramerv_matrix_differences_int = collect_cramerv_matrix_differences(Comparsion_results_int)

avg_cramerv_matrix_differences_linear = cramerv_matrix_differences_linear %>% group_by(dataset,Var1,Var2) %>% 
  dplyr::summarize(
    mean_cor_original = mean(original_correlation),
    mean_cor_new = mean(new_correlation),
    MAE = mean(AE),
    MAPE = mean(APE),
  )

avg_cramerv_matrix_differences_int = cramerv_matrix_differences_int %>% group_by(dataset,Var1,Var2) %>% 
  dplyr::summarize(
    mean_cor_original = mean(original_correlation),
    mean_cor_new = mean(new_correlation),
    MAE = mean(AE),
    MAPE = mean(APE),
  )

# Comparsion_results_int$CTGAN_WITH_AE$index_1$interactions$pair_wise_test$vehicle_age_AND_driver_age$MAPE
# MAE / MAPE of the pairwise (two-way) proportion tables per column pair.
collect_pair_wise_MAE_MAPE <- function(combined_results){
  out = data.frame()
  # browser()
  for(dataset in names(combined_results)){
    indicies = names(combined_results[[dataset]])[-which(names(combined_results[[dataset]]) == "Coefficient_comparsion")]
    for(index in indicies){
      cols = names(combined_results[[dataset]][[index]][["interactions"]][["pair_wise_test"]])
      for (col in cols) {
        # browser()
        col_split = stringr::str_split(col,"_AND_",simplify = TRUE)
        row = data.frame(
          "dataset" = dataset,
          "index" = index,
          "Var1" = col_split[1],
          "Var2" = col_split[2],
          "MAE" = combined_results[[dataset]][[index]][["interactions"]][["pair_wise_test"]][[col]][["MAE"]],
          "MAPE" = combined_results[[dataset]][[index]][["interactions"]][["pair_wise_test"]][[col]][["MAPE"]]
        )
        out = dplyr::bind_rows(out, row)
      }
    }
  }
  rownames(out) <- NULL
  return(out)
}

pair_wise_MAE_MAPE_linear = collect_pair_wise_MAE_MAPE(Comparsion_results_linear)
pair_wise_MAE_MAPE_int = collect_pair_wise_MAE_MAPE(Comparsion_results_int)

avg_pair_wise_MAE_MAPE_linear = pair_wise_MAE_MAPE_linear %>% group_by(dataset,Var1,Var2) %>% 
  dplyr::summarize(
    MAE = mean(MAE),
    MAPE = mean(MAPE)
  )

avg_pair_wise_MAE_MAPE_int = pair_wise_MAE_MAPE_int %>% group_by(dataset,Var1,Var2) %>% 
  dplyr::summarize(
    MAE = mean(MAE),
    MAPE = mean(MAPE)
  )

# Heatmap (plotly) of the pairwise MAE per method.
plot_pair_wise_MAE = function(avg_pair_wise_MAE){
  # browser()
  list_of_plots = sapply(unique(avg_pair_wise_MAE$dataset),function(dataset_in){
    # browser()
    p = plotly::plot_ly(
      data = avg_pair_wise_MAE %>% dplyr::filter(dataset == dataset_in),
      x = ~Var1,
      y = ~Var2,
      z = ~MAE,
      type = "heatmap",
      colorscale = "Viridis",
      zmin = 0,
      zmax = 0.025
    ) %>% plotly::layout(title = paste0("Pairwise variable MAE for dataset: ",dataset_in))
    return(p)
  },simplify = FALSE)
  
  names(list_of_plots) = unique(avg_pair_wise_MAE$dataset)
  return(list_of_plots)
}

# Order the heatmap axes by the training-data values
avg_pair_wise_MAE_MAPE_linear$Var1 = factor(avg_pair_wise_MAE_MAPE_linear$Var1,levels = {avg_pair_wise_MAE_MAPE_linear %>% filter(dataset == "training") %>% group_by(Var1) %>% dplyr::summarize(count = n()) %>% arrange(desc(count)) %>% pull(Var1)})
avg_pair_wise_MAE_MAPE_linear$Var2 = factor(avg_pair_wise_MAE_MAPE_linear$Var2,levels = {avg_pair_wise_MAE_MAPE_linear %>% filter(dataset == "training") %>% group_by(Var2) %>% dplyr::summarize(count = n()) %>% arrange(desc(count)) %>% pull(Var2)})

avg_pair_wise_MAE_MAPE_int$Var1 = factor(avg_pair_wise_MAE_MAPE_int$Var1,levels = {avg_pair_wise_MAE_MAPE_int %>% filter(dataset == "training") %>% group_by(Var1) %>% dplyr::summarize(count = n()) %>% arrange(desc(count)) %>% pull(Var1)})
avg_pair_wise_MAE_MAPE_int$Var2 = factor(avg_pair_wise_MAE_MAPE_int$Var2,levels = {avg_pair_wise_MAE_MAPE_int %>% filter(dataset == "training") %>% group_by(Var2) %>% dplyr::summarize(count = n()) %>% arrange(desc(count)) %>% pull(Var2)})

pair_wise_MAE_plot_list_linear <- plot_pair_wise_MAE(avg_pair_wise_MAE_MAPE_linear)
pair_wise_MAE_plot_list_int <- plot_pair_wise_MAE(avg_pair_wise_MAE = avg_pair_wise_MAE_MAPE_int)

# Plot results ------------------------------------------------------------
# Saves an htmltools tag list as HTML (self-contained via pandoc if requested).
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

# Line plot of a coefficient metric against the synthetic proportion per method.
plot_beta_results = function(beta_results,metric){
  beta_results <- beta_results %>% dplyr::add_row(dataset = "training",data_prop = c("data_prop_0.2","data_prop_0.4","data_prop_0.6","data_prop_0.8","data_prop_1"),!!rlang::sym(metric):= beta_results[[metric]][which(beta_results$dataset=="training")])
  beta_results[[metric]] = ifelse(beta_results$dataset == "training" & beta_results$data_prop == "data_prop_0",NA,beta_results[[metric]])
  
  p = ggplot(beta_results, aes(
    x = factor(
      data_prop,
      levels = c(
        "data_prop_0.2",
        "data_prop_0.4",
        "data_prop_0.6",
        "data_prop_0.8",
        "data_prop_1",
        "data_prop_0"
      ),labels = 
        c(
          "0.2",
          "0.4",
          "0.6",
          "0.8",
          "1",
          "All synthetic"
        )
    ),
    y = !!rlang::sym(metric),
    group = dataset
  )) +
    geom_line(aes(color = dataset),linewidth = 1) +
    theme_minimal()+
    ggtitle(paste0("Plot of metric: ", metric))+
    scale_color_manual(values = c("#FF5733","#33BA57","#5733FF","#FF3371","#33FFD3","#FFD700","#8B3513","#201590","#10CF7F","#1E90FF","#AD1236"))+
    xlab("Synthetic data proportion")+
    ylab(paste0("Value of ",metric))+
    labs(color = "Method")+
    scale_y_continuous(limits = c(0, max(beta_results[[metric]], na.rm = TRUE) * 1.1), 
                       breaks = seq(0, max(beta_results[[metric]], na.rm = TRUE), by = 25)) +
    theme(axis.text.x=element_text(angle = 90),legend.position = "inside",legend.position.inside = c(0.2,0.75),legend.background = element_rect(fill = "white",color ="black"),legend.key.size = unit(0.25,"cm"),legend.key.height = unit(0.25,"cm"),legend.text = element_text(size = 8))
  return(plotly::ggplotly(p))
}


# Plot of a test-set metric against the synthetic proportion per method and GLM type.
plot_metric_results = function(metric_results, metric){
  # browser()
  metric_results_2 = metric_results
  for(glm_type_value in unique(metric_results$glm_type)){
      data_prop_vec = c("data_prop_0.2","data_prop_0.4","data_prop_0.6","data_prop_0.8","data_prop_1")
      metric_results_2 <- metric_results_2 %>% dplyr::add_row(dataset = "training",glm_type = glm_type_value,data_prop = data_prop_vec,avg_PoiDev= metric_results[["avg_PoiDev"]][which(metric_results$dataset=="training"& metric_results$glm_type == glm_type_value)],avg_RMSE= metric_results[["avg_RMSE"]][which(metric_results$dataset=="training" & metric_results$glm_type == glm_type_value)])
    }
  
  p = ggplot(metric_results_2, aes(
    x = factor(data_prop,levels = c("data_prop_0.2","data_prop_0.4","data_prop_0.6","data_prop_0.8","data_prop_1","data_prop_0")),
    y = !!rlang::sym(metric),
    group = interaction(dataset, glm_type)
  )) + geom_line(aes(colour = dataset, linetype = glm_type)) +
    scale_linetype_manual(values = c("glm_true" = "solid", "glm_stepwise" =
                                       "dashed")) + 
    theme_minimal() +
    ggtitle(paste0("Plot for numerical metrics: ", metric)) + 
    xlab("Synthetic data proportion")+ylab(paste0("Value of ",metric))+theme(axis.text.x=element_text(angle = 90))
  return(plotly::ggplotly(p))
}


# Linear plots ------------------------------------------------------------

# Build and save the HTML report for the linear case study
doc = htmltools::tagList()
doc = htmltools::tagList(doc,htmltools::h1("Linear formula results"))
doc = htmltools::tagList(doc,htmltools::h2("Beta results"))
doc = htmltools::tagList(doc,plot_beta_results(beta_results,"coef_diff_new"))
doc = htmltools::tagList(doc,plot_beta_results(beta_results,"coef_diff_old"))
doc = htmltools::tagList(doc,plot_beta_results(beta_results,"MSE_increase"))
doc = htmltools::tagList(doc,DT::datatable(beta_results,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))

doc = htmltools::tagList(doc,htmltools::h2("Metric results"))
doc = htmltools::tagList(doc,plot_metric_results(ungroup(avg_metric_results) %>% filter(data_prop != "data_prop_0"),"avg_PoiDev"))
doc = htmltools::tagList(doc,plot_metric_results(ungroup(avg_metric_results)%>% filter(data_prop != "data_prop_0"),"avg_RMSE"))
doc = htmltools::tagList(doc,DT::datatable(avg_metric_results,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))


doc = htmltools::tagList(doc,htmltools::h2("Variable results"))
doc = htmltools::tagList(doc,DT::datatable(avg_variable_results,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))

doc = htmltools::tagList(doc,htmltools::h2("Statistical test Results"))
doc = htmltools::tagList(doc,DT::datatable(avg_test_results_linear,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))

doc = htmltools::tagList(doc,htmltools::h2("MAE and MAPE Results"))
doc = htmltools::tagList(doc,DT::datatable(avg_MAE_MAPE_results_linear,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))

doc = htmltools::tagList(doc,htmltools::h2("Binned numeric variable results"))
doc = htmltools::tagList(doc,DT::datatable(avg_num_col_MAE_MAPE_CHISQ_linear,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))

doc = htmltools::tagList(doc,htmltools::h2("Correlation matrix differences"))
for(i in seq(length(correlation_difference_plot_list_linear))){
  dataset = names(correlation_difference_plot_list_linear)[i]
  doc = htmltools::tagList(doc,htmltools::h3(paste0("Dataset: ",dataset)))
  doc = htmltools::tagList(doc,htmltools::tagList(correlation_difference_plot_list_linear[[i]]))
}
doc = htmltools::tagList(doc,DT::datatable(avg_correlation_matrix_differences_linear,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))


doc = htmltools::tagList(doc,htmltools::h2("Pair-wise MAE results"))
for(i in seq(length(pair_wise_MAE_plot_list_linear))){
  dataset = names(pair_wise_MAE_plot_list_linear)[i]
  doc = htmltools::tagList(doc,htmltools::h3(paste0("Dataset: ",dataset)))
  doc = htmltools::tagList(doc,htmltools::tagList(pair_wise_MAE_plot_list_linear[[i]]))
}
doc = htmltools::tagList(doc,DT::datatable(avg_pair_wise_MAE_MAPE_linear,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))

save_tags(doc,file = "Linear/AdditionalDataset/Results/Comparsion_results2026_08_15_12_08_58_460402_and_MAE_MAPE_with_Numerical_Bins_and_recalculated_mtx.HTML",selfcontained = TRUE)

# plot_beta_results(beta_results,"coef_diff_new")
# plot_beta_results(beta_results,"coef_diff_old")
# plot_beta_results(beta_results,"MSE_increase")
# 
# plot_metric_results(ungroup(avg_metric_results),"avg_PoiDev")
# plot_metric_results(ungroup(avg_metric_results),"avg_RMSE")


# Interaction plots -------------------------------------------------------
# Build and save the HTML report for the interactions case study
doc = htmltools::tagList()
doc = htmltools::tagList(doc,htmltools::h1("Interaction formula results"))
doc = htmltools::tagList(doc,htmltools::h2("Beta results"))
doc = htmltools::tagList(doc,plot_beta_results(beta_results_int,"coef_diff_new"))
doc = htmltools::tagList(doc,plot_beta_results(beta_results_int,"coef_diff_old"))
doc = htmltools::tagList(doc,plot_beta_results(beta_results_int,"MSE_increase"))
doc = htmltools::tagList(doc,DT::datatable(beta_results_int,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))

doc = htmltools::tagList(doc,htmltools::h2("Metric results"))
doc = htmltools::tagList(doc,plot_metric_results(ungroup(avg_metric_results_int) %>% filter(data_prop != "data_prop_0"),"avg_PoiDev"))
doc = htmltools::tagList(doc,plot_metric_results(ungroup(avg_metric_results_int) %>% filter(data_prop != "data_prop_0"),"avg_RMSE"))
doc = htmltools::tagList(doc,DT::datatable(avg_metric_results_int,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))


doc = htmltools::tagList(doc,htmltools::h2("Variable results"))
doc = htmltools::tagList(doc,DT::datatable(avg_variable_results_int,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))

doc = htmltools::tagList(doc,htmltools::h2("Statistical test Results"))
doc = htmltools::tagList(doc,DT::datatable(avg_test_results_interactions,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))

doc = htmltools::tagList(doc,htmltools::h2("MAE and MAPE Results"))
doc = htmltools::tagList(doc,DT::datatable(avg_MAE_MAPE_results_interactions,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))

doc = htmltools::tagList(doc,htmltools::h2("Binned numeric variable results"))
doc = htmltools::tagList(doc,DT::datatable(avg_num_col_MAE_MAPE_CHISQ_int,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))

doc = htmltools::tagList(doc,htmltools::h2("Correlation matrix differences"))
for(i in seq(length(correlation_difference_plot_list_int))){
  dataset = names(correlation_difference_plot_list_int)[i]
  doc = htmltools::tagList(doc,htmltools::h3(paste0("Dataset: ",dataset)))
  doc = htmltools::tagList(doc,correlation_difference_plot_list_int[[i]])
}
doc = htmltools::tagList(doc,DT::datatable(avg_correlation_matrix_differences_int,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))


doc = htmltools::tagList(doc,htmltools::h2("Pair-wise MAE results"))
for(i in seq(length(pair_wise_MAE_plot_list_int))){
  dataset = names(pair_wise_MAE_plot_list_int)[i]
  doc = htmltools::tagList(doc,htmltools::h3(paste0("Dataset: ",dataset)))
  doc = htmltools::tagList(doc,pair_wise_MAE_plot_list_int[[i]])
}
doc = htmltools::tagList(doc,DT::datatable(avg_pair_wise_MAE_MAPE_int,options = list(scrollY = TRUE,searching = TRUE,autoWidth = TRUE)))

save_tags(doc,file = "Interactions/AdditionalDataset/Results/Comparsion_results_2026_08_15_12_14_10_991263_and_MAE_MAPE_with_Numerical_Bins_and_recalculated_mtx.HTML",selfcontained = TRUE)

# plot_beta_results(beta_results_int,"coef_diff_new")
# plot_beta_results(beta_results_int,"coef_diff_old")
# plot_beta_results(beta_results_int,"MSE_increase")
# 
# plot_metric_results(ungroup(avg_metric_results_int),"avg_PoiDev")
# plot_metric_results(ungroup(avg_metric_results_int),"avg_RMSE")

