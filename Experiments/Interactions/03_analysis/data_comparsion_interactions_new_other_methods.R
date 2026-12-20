# =============================================================================
# File    : data_comparsion_interactions_new_other_methods.R
# Group   : 03 Analysis | Main evaluation (all methods) | Interactions case study (freMTPL2freq)
# Purpose : Same evaluation as data_comparsion_interactions_new.R (true model
#           with interaction terms, distribution tests, true-formula and
#           stepwise-AIC Poisson GLMs for synthetic proportions 0, 0.2, ..., 1,
#           test-set metrics, variable selection and coefficient metrics), run
#           for the extended list of methods: CTGAN_WITH_AE, CTGAN_WITH_AE_MICE,
#           MICE (= MICE_PART_SYN), MICE_ALL_SYTHETIC (= MICE_FULL_SYN), CTGAN,
#           CTGAN_MICE, MICE_TABULATOR, VAE_JAMOTTON, COTE_MC_WGAN_GP and
#           VOLNAR_VINK (= MICE_VV), plus the training data as reference.
# Inputs  : Interactions/fr_tpl2_policies_{train_preped,test}.RDS,
#           Interactions/column_prep_for_AE.RDS and Interactions/GeneratedData/.
# Outputs : Interactions/Results/combined_results_raw_new_<time>.RDS and
#           Interactions/Results/Comparsion_results_<time>.RDS
# Run on  : UT HPC via data_comparsion_interactions_new_other_methods.sh; the
#           number of cores is passed as the last command-line argument.
# Paper   : arXiv:2509.02171, case studies (evaluation metrics and results).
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

# On an error in batch mode, write last.dump.rda (for post-mortem debugging) and quit.
dump_and_quit <- function() {
  # Save debugging info to file last.dump.rda
  dump.frames(to.file = TRUE)
  # Quit R with error status
  q(status = 1)
}
options(error = dump_and_quit)

# Simulated claim counts and true model -----------------------------------
# Simulates Poisson claim counts with log-mean `formula(data)` (same as in
# data preparation); used to give the test set claim counts from the true model.
generate_claims <- function(data,formula,seed= 2024){
  set.seed(seed)
  data$number_of_claims_artificial = rpois(n = nrow(data),lambda = exp(formula(data)))
  return(data)
}

# Intercept of the true log claim frequency.
formula_constant <- function(data){
  return(rep(-3,times = nrow(data)))
}

# Main-effects part of the true linear predictor (see data_preparation_interactions.R).
formula_linear <- function(data){
  data$expected_means = formula_constant(data)
  
  #Adding numeric variables
  data$expected_means = data$expected_means+0.0075*(data$vehicle_age-5) #Beta_vehicle_age = 0.01 centered at 5
  data$expected_means = data$expected_means-0.0075*(data$driver_age-35) #Beta_driver_age = -0.01 centered at 35
  data$expected_means = data$expected_means-0.0075*(data$bonus_malus-100) # #Beta_bonus_malus = -0.01 but centered at 100 (so for 50, it is +0.05 and for 150 it is -0.05)
  #Adding categorical variables
  data$expected_means = data$expected_means+0.15*ifelse(data$area %in% c("A","C","E"),1,0)-0.5*ifelse(data$area %in% c("B","F"),1,0) #D remains at 0 increase or decrease
  data$expected_means = data$expected_means-0.5*ifelse(data$vehicle_power %in% c("4","5","6"),1,0)-0.4*ifelse(data$vehicle_power %in% c("7","8","9"),1,0)+0.15*ifelse(data$vehicle_power %in% c("12","13","14"),1,0)+0.3*ifelse(data$vehicle_power %in% c("15"),1,0)#9,10,11 give 0
  data$expected_means = data$expected_means-0.5*ifelse(data$vehicle_brand %in% c("B3","B4","B5"),1,0)+0.20*ifelse(data$vehicle_brand %in% c("B10","B11"),1,0)+0.6 *ifelse(data$vehicle_brand %in% c("B13","B14"),1,0)#B1,B6 and B12 at 0
  data$expected_means = data$expected_means+0.45*ifelse(data$vehicle_gas %in% c("Diesel"),1,0)#Regular set to 0
  # data$expected_means = data$expected_means-0.10*ifelse(substr(data$region,2,2) %in% c("1"),1,0)-0.02*ifelse(substr(data$region,2,2) %in% c("2","3","4"),1,0)+0.05*ifelse(substr(data$region,2,2) %in% c("7","8","9"),1,0) #region with R5* set to 0
  
  return(data$expected_means)
}

# True linear predictor of the interactions case study: main effects plus the
# interaction terms (see data_preparation_interactions.R).
formula_num_cat_interactions <- function(data){
  data$expected_means = formula_linear(data)
  
  #Adding interactions between Bonus_Malus and AREA
  #Adding increase in coefficient if  AREA is A, B, C
  data$expected_means = data$expected_means + 0.0015*data$bonus_malus*ifelse(data$area %in% c("A","B","C"),1,0)
  #Adding decrease in coefficient if AREA is D or E
  data$expected_means = data$expected_means - 0.003*data$bonus_malus*ifelse(data$area %in% c("D","E"),1,0)
  #F remains with no interactions effect
  
  #Adding interaction between VECHILE_AGE and VEHICLE_POWER
  #Adding increase in coefficient if power level is high 10+
  data$expected_means = data$expected_means + 0.015*data$vehicle_age*ifelse(data$vehicle_power %in% c("10","11","12","13","14","15"),1,0)
  #Adding decrease in coefficient if power level is 4 or 5
  data$expected_means = data$expected_means - 0.015*data$vehicle_age*ifelse(data$vehicle_power %in% c("4","5"),1,0)
  #6, 7, 8, 9 reamin with no intraction effect
  
  #Adding interaction between vehicle gas and power
  #Increase if diesel and low power vehicle
  data$expected_means = data$expected_means + 0.15*ifelse(data$vehicle_gas == "Diesel" & data$vehicle_power %in% c("4","5","6","7"),1,0)
  #Decrease if petrol and high power vehicle
  data$expected_means = data$expected_means - 0.25*ifelse(data$vehicle_gas == "Regular" & data$vehicle_power %in% c("10","11","12","13","14","15"),1,0)
  
  #Adding interaction between area and vehicle_brand
  #increase by 0.4 for B1,B4,B10 and area A, B, D
  data$expected_means = data$expected_means + 0.4*ifelse(data$area %in% c("A","B","D") & data$vehicle_brand %in% c("B1","B4","B10"),1,0)
  #increase by 0.2 for B2, B6, B11, B12 and area C, D, E
  data$expected_means = data$expected_means + 0.2*ifelse(data$area %in% c("C","D","E") & data$vehicle_brand %in% c("B2","B6","B11","B12"),1,0)
  #decrease by 0.6 for B3, B5, B13, B14 and area A, C, E or F
  data$expected_means = data$expected_means - 0.6*ifelse(data$area %in% c("A","C","E","F") & data$vehicle_brand %in% c("B3","B5","B13","B14"),1,0)
  #decrease by 0.3 for B1, B2, B12 and area F
  data$expected_means = data$expected_means - 0.3*ifelse(data$area %in% c("F") & data$vehicle_brand %in% c("B1","B2","B12"),1,0)
  
  
  
  return(data$expected_means)
}

# Helper functions: model diagnostics and metrics -------------------------
# Splits the terms of a fitted GLM into correct (in the true model), incorrect
# (not in the true model) and missing (true terms not selected).
# Also returns `missing_main_effects`: variables of selected interaction terms
# whose main effect was not selected.
correct_number_of_terms = function(glm_terms, correct_terms) {
  correct_terms_in = glm_terms[glm_terms %in% correct_terms]
  incorrect_terms_in = glm_terms[!(glm_terms %in% correct_terms)]
  missing_terms_in = correct_terms[!(correct_terms %in% glm_terms)]
  missing_main_effects_in = unique(unlist(sapply(
    #First collect all interactions terms fitted in the glm, then split to get the variables used in interaction
    strsplit(x = glm_terms[grepl("_[1-9]_and_", glm_terms)], split = "_[1-9]_and_", perl = TRUE), function(x) {
      #Then check if either of the variables in the interaction are not present as main effect in the glm terms
      return(x[!x %in% glm_terms])
    }, simplify = TRUE)))#Lastly sum up the number of cases where main effect is missing
  return(
    list(
      "correct_terms" = correct_terms_in,
      "incorrect_terms" = incorrect_terms_in,
      "missing_terms" = missing_terms_in,
      "missing_main_effects" = missing_main_effects_in
    )
  )
}

# Applies each function in `list_of_metric_functions` to (predictions, actuals).
compute_metrics <- function(list_of_metric_functions,
                            data,
                            preds_col,
                            actual_col) {
  metrics = sapply(list_of_metric_functions, function(x) {
    x(preds = data[[preds_col]], actuals = data[[actual_col]])
  }, simplify = FALSE)
  return(metrics)
}


# Root mean squared error.
compute_rmse <- function(preds, actuals) {
  sqrt(sum((preds - actuals)^2) / length(preds))
}

# Average Poisson deviance per observation.
compute_poidev <- function(preds,actuals){
  -2 * sum(dpois(actuals, preds, log = TRUE) - dpois(actuals, actuals, 
                                                     log = TRUE), na.rm = TRUE)/length(preds[!is.na(preds)])
}

# Numeric columns: KS and Anderson-Darling tests (generated vs. training) and
# Pearson/Spearman correlation matrices within the generated data and between
# training and generated data.
numeric_cols_test <- function(actual_data,
                              generated_data,
                              numeric_cols) {
  out <- sapply(numeric_cols, function(x) {
    list(
      ks = ks.test(x = generated_data[[x]], y = actual_data[[x]]),
      #dts = twosamples::dts_test(a = generated_data[[x]], b = actual_data[[x]])
      
      ad = twosamples::ad_test(a = generated_data[[x]], b = actual_data[[x]])
      
    )
  }, simplify = FALSE)
  Correlation_matricies = list(
    "Within_Pearson" = Hmisc::rcorr(as.matrix(generated_data[,numeric_cols]),type = "pearson"),
    "Within_Spearman" = Hmisc::rcorr(as.matrix(generated_data[,numeric_cols]),type = "spearman"),
    "Between_Pearson" = Hmisc::rcorr(x = as.matrix(actual_data[,numeric_cols]),y = as.matrix(generated_data[,numeric_cols]),type = "pearson"),
    "Between_Spearman" = Hmisc::rcorr(x = as.matrix(actual_data[,numeric_cols]),y = as.matrix(generated_data[,numeric_cols]),type = "spearman")
  )
  return(list("tests"=list(out),"Correlation_matricies" = Correlation_matricies))
}

#with chisq we are expecting to stick to null hypothesis since we want to see no difference between classes
# Categorical columns: chi-square test per column (generated vs. training).
categorical_cols_test <- function(actual_data,
                                  generated_data,
                                  categorical_cols) {
  out <- sapply(categorical_cols, function(x) {
    list(chisq = chisq.test(x = generated_data[[x]],y = actual_data[[x]]))
  }, simplify = FALSE)
  return(list(out))
  
}

#Credit: https://stackoverflow.com/questions/32155751/glm-object-in-r-takes-more-ram-than-the-object-size-of-the-glm-object
# Removes the large components of a glm object to save memory.
stripGlmLR = function(cm) {
  cm$y = c()
  cm$model = c()
  
  cm$residuals = c()
  cm$fitted.values = c()
  cm$effects = c()
  cm$qr$qr = c()  
  cm$linear.predictors = c()
  cm$weights = c()
  cm$prior.weights = c()
  cm$data = c()
  
  
  cm$family$variance = c()
  cm$family$dev.resids = c()
  cm$family$aic = c()
  cm$family$validmu = c()
  cm$family$simulate = c()
  attr(cm$terms,".Environment") = c()
  attr(cm$formula,".Environment") = c()
  
  cm
}

# Builds the data sets for each synthetic proportion p in `parting_vector`:
# p = 0 -> generated data only; p > 0 -> training data + first p x n(generated)
# generated rows. If the generated data equals the training data, only "0".
create_parted_data_list = function(parting_vector,generated_data,actual_data,same_data_flag = FALSE){
  if(same_data_flag){
    #If data is same as actual_data no need to run any parting script
    parted_data_sets = list("0" = actual_data)
  }else{
    parted_data_sets = sapply(X = parting_vector,FUN = function(part){
      if(part == 0){
        return(generated_data)
      }else{
        rows_to_take = seq(floor(nrow(generated_data)*part))
        output_data = dplyr::bind_rows(actual_data,generated_data[rows_to_take,])
        return(output_data)
      }
    },simplify = FALSE)
    names(parted_data_sets) = as.character(parting_vector)
  }
  return(parted_data_sets)
}

# Evaluation of ONE generated data set --------------------------------------
# Runs the distribution tests, then for every synthetic proportion fits the
# true-formula GLM and the stepwise-AIC GLM and evaluates them on the test set.
# Returns the tests and, per proportion, the coefficient tables and metrics.
generated_single_data_comparsion <- function(actual_data,
                                             generated_data,
                                             test_data,
                                             glm_build_function_args,
                                             formula_function_ture_formula_scope,
                                             list_of_metric_functions,
                                             numeric_cols,
                                             categorical_cols,
                                             ncores,
                                             parting_vector = seq(from= 0, to = 1,by = 0.20),
                                             seed = 2024,
                                             Start_time = Sys.time()) {
  output <- list()
  
  
  # Running test 
  cat("Working on numeric columns comparsion tests\n")
  output[["numeric_col_test"]] <- numeric_cols_test(actual_data = actual_data,generated_data = generated_data,numeric_cols = numeric_cols)
  cat(paste0("Time elappsed: ", round(difftime(Sys.time(),Start_time,units = "mins"),2)," mins \n"))
  cat("Working on categorical columns comparsion tests\n")
  output[["categorical_col_test"]] <- categorical_cols_test(actual_data = actual_data,generated_data = generated_data,categorical_cols = categorical_cols)
  cat(paste0("Time elappsed: ", round(difftime(Sys.time(),Start_time,units = "mins"),2)," mins \n"))
  
  cat("Working on model fitting")
  cat("\n")
  
  # Extracting the formula values
  formula_in = formula_function_ture_formula_scope$formula
  formula_scope = formula_function_ture_formula_scope$formula_scope
  formula_scope_true =  formula_function_ture_formula_scope$formula_scope_true
  
  cat("Started working on modelling \n")
  
  # Test data get claim counts simulated from the true model (unless the test
  # data equal the training data)
  #Check if test data is different to actual/original training data
  same_data_flag_test = identical(actual_data,test_data)
  #Add number of claims to the test data
  if(same_data_flag_test){
    test_data_aug = test_data
  }else{
    test_data_aug = add_interaction_terms(generate_claims(test_data,formula_num_cat_interactions,seed = 2024))
  }
  
  #Check if actual data is same as generated data
  same_data_flag = identical(actual_data,generated_data)
  
  set.seed(seed)
  #shuffle data to avoid possible bias for parting script
  generated_data_aug = generated_data[sample(nrow(generated_data)),]
  
  cat("Parting generated data\n")
  parted_data_sets <-  create_parted_data_list(parting_vector,generated_data_aug,actual_data,same_data_flag = same_data_flag)
  cat(paste0("Time elappsed: ", round(difftime(Sys.time(),Start_time,units = "mins"),2)," mins \n"))
  
  # Fit and evaluate the GLMs for every synthetic proportion (in parallel)
  model_fitting_for_datasets = foreach::foreach(
    index = seq_along(parted_data_sets),
    .packages = c("MASS","tidyverse","foreach"),
    .export = c(
      "parted_data_sets",
      "test_data_aug",
      "glm_build_function_args",
      "formula_function_ture_formula_scope",
      "correct_number_of_terms",
      "compute_metrics",
      "list_of_metric_functions",
      "stripGlmLR"
    )
  ) %dopar% {
    
    
    # Building formula objects
    
    formula_scope = formula_function_ture_formula_scope$formula_scope
    formula_scope_true =  formula_function_ture_formula_scope$formula_scope_true
    actual_formula_true = formula_function_ture_formula_scope$actual_formula_true
    
    #GLM formula upper and lower values
    formula_glm_true = actual_formula_true
    formula_glm_upper = paste0("number_of_claims_artificial ~ 1 + ", paste0(formula_scope,collapse = " + "))
    formula_glm_lower = "number_of_claims_artificial ~ 1"
    
    glm_build_function_args[["formula"]] <- as.formula(formula_glm_lower)
    
    # Exracting data proportion
    
    data_prop = names(parted_data_sets)[index]
    cat(paste0("Working on proportion: ", paste0("'", data_prop, "'\n")))
    glm_build_function_args[["data"]] <- parted_data_sets[[index]]
    
    #Assume exposure is 1 for all observations, otherwise offset computed by the code below
    if (!is.null(glm_build_function_args[["offset"]])) {
      data = parted_data_sets[[index]]
      glm_build_function_args[["offset"]] <- rlang::eval_tidy(rlang::parse_expr(glm_build_function_args[["offset"]]))
    }
    
    cat(paste0(
      "Building true glm for proportion ",
      paste0("'", data_prop, "'\n")
    ))
    glm_build_function_args_true = glm_build_function_args
    glm_build_function_args_true[["formula"]] = formula_glm_true
    glm_true = do.call(glm, glm_build_function_args_true)
    
    cat(paste0(
      "Collecting metrics for true model with proportion ",
      paste0("'", data_prop, "'\n")
    ))
    test_data_aug$predictions = predict(glm_true, newdata = test_data_aug, type = "response")
    metrics_true = compute_metrics(
      list_of_metric_functions = list_of_metric_functions,
      data = test_data_aug,
      preds_col = "predictions",
      actual_col = "number_of_claims_artificial"
    )
    metrics_true[["number_correct_variables"]] = correct_number_of_terms(all.vars(terms(glm_true)),formula_scope_true)
    
    rm(glm_build_function_args_true)
    cat(paste0("Time elappsed: ", round(
      difftime(Sys.time(), Start_time, units = "mins"), 2
    ), " mins \n"))
    
    
    cat(paste0(
      "Building stepwise glm for proportion ",
      paste0("'", data_prop, "'\n")
    ))
    glm_build_function_args[["formula"]] = formula_glm_upper
    glm_step_start = do.call(glm, glm_build_function_args)
    glm_stepwise = MASS::stepAIC(
      glm_step_start,
      scope = list(
        upper = as.formula(formula_glm_upper),
        lower = as.formula(formula_glm_lower)
      ),
      direction = "both"
    )
    # glm_stepwise = glm_step_start
    cat(paste0("Time elappsed: ", round(
      difftime(Sys.time(), Start_time, units = "mins"), 2
    ), " mins \n"))
    
    cat(paste0(
      "Collecting metrics for stepwise model with proportion ",
      paste0("'", data_prop, "'\n")
    ))
    
    test_data_aug$predictions = predict(glm_stepwise, newdata = test_data_aug, type = "response")
    metrics = compute_metrics(
      list_of_metric_functions = list_of_metric_functions,
      data = test_data_aug,
      preds_col = "predictions",
      actual_col = "number_of_claims_artificial"
    )
    metrics[["number_correct_variables"]] = correct_number_of_terms(attr(terms(formula(glm_stepwise)), "term.labels"),formula_scope_true)
    cat(paste0("Time elappsed: ", round(
      difftime(Sys.time(), Start_time, units = "mins"), 2
    ), " mins \n"))
    
    cat(paste0(
      "Collecting results for proportion ",
      paste0("'", data_prop, "'\n")
    ))
    
    # True model coefficient comparison
    results = list()
    
    glm_true_results = list()
    
    glm_true_results[["object_simlyfied"]] = as.character(formula(glm_true))
    glm_true_results[["object_summary"]] = summary(glm_true)$coefficients
    glm_true_results[["metrics"]] = metrics_true
    
    glm_stepwise_results = list()
    
    glm_stepwise_results[["object_simlyfied"]] = as.character(formula(glm_stepwise))
    glm_stepwise_results[["object_summary"]] = summary(glm_stepwise)$coefficients
    glm_stepwise_results[["metrics"]] = metrics
    
    results[["glm_true"]] = glm_true_results
    results[["glm_stepwise"]] = glm_stepwise_results
    
    results[["data_prop"]] = data_prop
    
    return(results)
  }
  
  data_props_ordered = c()
  for(i in seq_along(model_fitting_for_datasets)){
    data_props_ordered = c(data_props_ordered,paste0("data_prop_",model_fitting_for_datasets[[i]][["data_prop"]]))
  }
  
  names(model_fitting_for_datasets) = data_props_ordered
  
  output[["model_fitting"]] = model_fitting_for_datasets
  
  cat("All done \n")
  cat(paste0("Time elappsed: ", round(difftime(Sys.time(),Start_time,units = "mins"),2)," mins \n"))
  return(output)
}

# Splits the rows of `all_data` into `parts` interleaved subsets
# (row i goes to part i %% parts); returns a list of data frames.
split_part <- function(all_data,parts){
  vector_of_nums = split(seq(nrow(all_data)),seq(nrow(all_data))%%parts)
  output = sapply(vector_of_nums,FUN = function(x){return(all_data[x,])},simplify = FALSE)
  return(output)
}

# Evaluation of ALL data sets of one method --------------------------------
# A method's output is either a list of data sets or one 5x data set that is
# split into `parts`; each part is evaluated with generated_single_data_comparsion().
generate_full_data_comparsion <- function(ncores,
                                          actual_data,
                                          all_generated_data,
                                          parts,
                                          test_data,
                                          glm_build_function_args,
                                          formula_function_ture_formula_scope,
                                          list_of_metric_functions,
                                          numeric_cols,
                                          categorical_cols,
                                          parting_vector,
                                          seed,
                                          Start_time) {
  same_data_flag <- identical(actual_data,all_generated_data)
  
  if(methods::is(all_generated_data,"list")){
    list_data_parts = all_generated_data
  }else if(same_data_flag){
    list_data_parts = list(all_generated_data)
  }else{
    list_data_parts = split_part(all_generated_data, parts)
  }
  
  full_data_results <- foreach::foreach(
    index = seq_along(list_data_parts),
    .packages = c("tidyverse", "MASS","foreach"),
    .export = c(
      "actual_data",
      "list_data_parts",
      "test_data",
      "glm_build_function_args",
      "formula_function_ture_formula_scope",
      "numeric_cols",
      "categorical_cols",
      "parting_vector",
      "generated_single_data_comparsion",
      "create_parted_data_list",
      "numeric_cols_test",
      "categorical_cols_test",
      "correct_number_of_terms",
      "compute_metrics",
      "list_of_metric_functions",
      "stripGlmLR",
      "formula_constant",
      "formula_linear",
      "formula_num_cat_interactions",
      "add_interaction_terms",
      "generate_claims",
      "seed"
    )
  ) %dopar% {
    #testing purposes
    if(FALSE){ #!index <= 2
      cat("No processing is done \n")
      return(list())
    }else{
      generated_data = list_data_parts[[index]]
      result = generated_single_data_comparsion(
        actual_data = actual_data,
        generated_data = generated_data,
        test_data = test_data,
        glm_build_function_args = glm_build_function_args,
        formula_function_ture_formula_scope = formula_function_ture_formula_scope,
        list_of_metric_functions = list_of_metric_functions,
        numeric_cols = numeric_cols,
        ncores = ncores,
        categorical_cols = categorical_cols,
        parting_vector = parting_vector,
        seed = seed,
        Start_time = Start_time
      )
      result[["index"]] <- index
      return(result)
    }
  }
  
  index_ordered = c()
  for(i in seq_along(full_data_results)){
    index_ordered = c(index_ordered,paste0("index_",full_data_results[[i]][["index"]]))
  }
  
  names(full_data_results) = index_ordered
  
  # doParallel::stopImplicitCluster()
  
  return(full_data_results)
  
  
}

# Coefficient metrics -------------------------------------------------------
# Mean over data sets and coefficients of (beta_true - beta_gen)^2 / se_gen^2
# (standardised by the standard error of the GLM fitted on generated data).
compute_beta_difference <- function(
    true_model_coefs,
    list_of_generated_data_true_model_coefs
) {
  sum_of_diff = 0
  
  for(generated_data_true_model_coefs in list_of_generated_data_true_model_coefs){
    generated_data_true_model_coefs_smaller = generated_data_true_model_coefs %>% dplyr::select(all_of(c("Variable","Estimate","Std. Error")))
    colnames(generated_data_true_model_coefs_smaller) = c("Variable","Coefficient_GEN","MSE_GEN")
    # generated_data_true_model_coefs_smaller$Variable = stringr::str_replace(generated_data_true_model_coefs_smaller$Variable,"\"","'")
    
    coefficients_joined = dplyr::left_join(true_model_coefs,generated_data_true_model_coefs_smaller,by = "Variable")
    
    sum_of_diff = sum_of_diff + sum(coefficients_joined %>% mutate(diff = ((Coefficient - Coefficient_GEN))^2/MSE_GEN^2) %>% pull(diff))
  }
  
  return(sum_of_diff/length(list_of_generated_data_true_model_coefs)/nrow(true_model_coefs))
  
  
}

# Mean over data sets and coefficients of (beta_true - beta_gen)^2 / se_train^2
# (standardised by the training-data standard error); metric M1 in the paper.
compute_beta_difference_new <- function(
    true_model_coefs,
    training_model_coefs,
    list_of_generated_data_true_model_coefs
) {
  
  training_model_MSE = training_model_coefs %>% dplyr::select(all_of(c("Variable","Std. Error")))
  colnames(training_model_MSE) = c("Variable","MSE")
  
  sum_of_diff = 0
  
  for(generated_data_true_model_coefs in list_of_generated_data_true_model_coefs){
    generated_data_true_model_coefs_smaller = generated_data_true_model_coefs %>% dplyr::select(all_of(c("Variable","Estimate","Std. Error")))
    colnames(generated_data_true_model_coefs_smaller) = c("Variable","Coefficient_GEN","MSE_GEN")
    generated_data_true_model_coefs_smaller$MSE_TRAIN = training_model_MSE$MSE[match(generated_data_true_model_coefs_smaller$Variable ,training_model_MSE$Variable)]
    # generated_data_true_model_coefs_smaller$Variable = stringr::str_replace(generated_data_true_model_coefs_smaller$Variable,"\"","'")
    
    coefficients_joined = dplyr::left_join(true_model_coefs,generated_data_true_model_coefs_smaller,by = "Variable")
    
    sum_of_diff = sum_of_diff + sum(coefficients_joined %>% mutate(diff = ((Coefficient - Coefficient_GEN))^2/MSE_TRAIN^2) %>% pull(diff))
  }
  
  return(sum_of_diff/length(list_of_generated_data_true_model_coefs)/nrow(true_model_coefs))
  
  
}

# Relative increase of the mean squared error of the coefficients compared to
# the training-data GLM: mean over coefficients of
# (se_train^2 + mean_k (beta_gen,k - beta_train)^2) / se_train^2; metric M2 in the paper.
compute_beta_MSE_increase <- function(training_model_coefs,
                                      list_of_generated_data_true_model_coefs) {
  
  training_model_coefs_smaller = training_model_coefs %>% dplyr::select(all_of(c("Variable","Estimate","Std. Error")))
  colnames(training_model_coefs_smaller) = c("Variable","Coefficient","MSE")
  
  training_model_coefs_smaller$MSE_increase = 0
  
  for(generated_data_true_model_coefs in list_of_generated_data_true_model_coefs){
    
    training_model_coefs_smaller$Coefficient_GEN <- NULL
    training_model_coefs_smaller$MSE_GEN <- NULL
    
    generated_data_true_model_coefs_smaller = generated_data_true_model_coefs %>% dplyr::select(all_of(c("Variable","Estimate","Std. Error")))
    colnames(generated_data_true_model_coefs_smaller) = c("Variable","Coefficient_GEN","MSE_GEN")
    
    training_model_coefs_smaller = dplyr::left_join(training_model_coefs_smaller,generated_data_true_model_coefs_smaller,by = "Variable")
    
    training_model_coefs_smaller = training_model_coefs_smaller %>% mutate(MSE_increase = MSE_increase + (Coefficient_GEN - Coefficient)^2)
    
  }
  
  training_model_coefs_smaller$avg_MSE_increase = training_model_coefs_smaller$MSE^2 + (training_model_coefs_smaller$MSE_increase)/length(list_of_generated_data_true_model_coefs)
  
  return(sum(training_model_coefs_smaller$avg_MSE_increase/training_model_coefs_smaller$MSE^2)/nrow(training_model_coefs_smaller))
}

# Collects the true-formula GLM coefficient tables of all data sets
# (index_1..index_5) of `data_set` for synthetic proportion `data_prop`.
collect_list_of_true_coefficients = function(combined_results,data_set,data_prop){
  
  output = list()
  
  vec_of_indecies = names(combined_results[[data_set]])
  
  for(index in vec_of_indecies){
    if(index == "index_"){
      next
    }else{
      output[[index]] <- combined_results[[data_set]][[index]][["model_fitting"]][[data_prop]][["glm_true"]][["object_summary"]] %>% as.data.frame() %>% tibble::rownames_to_column(var = "Variable")
      
    }
  }
  
  return(output)
}

# Runs the full evaluation for every method in `list_of_generated_datasets`,
# saves the raw results and adds the coefficient metrics per proportion.
generate_comparsion <- function(ncores,
                                list_of_generated_datasets,
                                actual_data,
                                parts_vec,
                                test_data,
                                glm_build_function_args,
                                formula_function_ture_formula_scope,
                                list_of_metric_functions,
                                numeric_cols,
                                categorical_cols,
                                parting_vector,
                                seed,
                                Start_time,
                                pre_computed_results=NULL){
  if(is.null(pre_computed_results)){
    
  # Register the parallel backend (worker logs written to Interactions/WORKER_OUTFILE_*.TXT)
    if (as.character(ncores) == '-1') {
      cl = parallel::makeCluster(parallel::detectCores(),outfile = paste0("Interactions/WORKER_OUTFILE_INT_COMP_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
      parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
      doParallel::registerDoParallel(cl)
    } else if (as.character(ncores) == '1') {
      foreach::registerDoSEQ()
    } else{
      cl = parallel::makeCluster(ncores,outfile = paste0("Interactions/WORKER_OUTFILE_INT_COMP_",gsub(" |-|:|\\.","_",as.character(Sys.time())) ,".TXT"))
      parallel::clusterEvalQ(cl,.libPaths("/gpfs/helios/home/atuttar/r-libs"))
      doParallel::registerDoParallel(cl)
    }
    
    
    combined_results = sapply(X = seq_along(list_of_generated_datasets),FUN = function(index){
      data_set_name <- names(list_of_generated_datasets)[index]
      cat(paste0("Working on: ", data_set_name,"\n"))
      all_generated_data = list_of_generated_datasets[[index]]
      full_data_comparsion = generate_full_data_comparsion(
        ncores = ncores,
        actual_data = actual_data,
        all_generated_data = all_generated_data,
        parts = parts_vec[[index]],
        test_data = test_data,
        glm_build_function_args = glm_build_function_args,
        formula_function_ture_formula_scope = formula_function_ture_formula_scope,
        list_of_metric_functions = list_of_metric_functions,
        numeric_cols = numeric_cols,
        categorical_cols = categorical_cols,
        parting_vector = parting_vector,
        seed = seed,
        Start_time = Start_time
      )
      return(full_data_comparsion)
    },simplify = FALSE,USE.NAMES = TRUE)
    
    doParallel::stopImplicitCluster()
    
    names(combined_results) = names(list_of_generated_datasets)
    
    cat("Finished combined_results saving raw output\n")
    saveRDS(combined_results,paste0("Interactions/Results/combined_results_raw_new_",gsub(" |-|:|\\.","_",as.character(Start_time)),".RDS"))
  }else{
    combined_results = pre_computed_results
    # browser()
  }
  
  
  
  # Coefficients of the true-formula GLM on the training data (reference)
  training_model_coefficients = combined_results[["training"]][["index_1"]][["model_fitting"]][["data_prop_0"]][["glm_true"]][["object_summary"]] %>% as.data.frame() %>% tibble::rownames_to_column(var = "Variable")
  
  data_prop_names = paste0("data_prop_",parting_vector)
  
  true_model_coefficients = formula_function_ture_formula_scope[["true_model_coefs"]]
  
  for(data_set in names(combined_results)){
    cat(paste0("Started computing differences in coefficients for dataset ", data_set, "\n"))
    
    coefficient_comparsions <- sapply(X = data_prop_names, FUN = function(data_prop){
      if(data_set == "training" & data_prop != "data_prop_0"){
        return(NULL)
      }else{
        beta_results = list()
        cat(paste0("Working on data prop ", data_prop, "\n"))
        list_of_generated_data_true_model_coefs <- collect_list_of_true_coefficients(combined_results,data_set,data_prop)
        beta_results[["Differences_old"]]=compute_beta_difference(true_model_coefficients,list_of_generated_data_true_model_coefs)
        beta_results[["Differences_new"]]=compute_beta_difference_new(true_model_coefficients, training_model_coefficients, list_of_generated_data_true_model_coefs)
        beta_results[["MSE_increase"]] = compute_beta_MSE_increase(training_model_coefficients,list_of_generated_data_true_model_coefs)
        return(beta_results)
      }
    },USE.NAMES = TRUE,simplify = FALSE
    )
    
    # names(coefficient_comparsions) = data_prop_names
    
    combined_results[[data_set]][["Coefficient_comparsion"]] <- coefficient_comparsions
  }
  
  return(combined_results)
}

# Load data ---------------------------------------------------------------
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

#This is a custom function to add intearction terms to the model such that they can be selected in stepwise regression automatically
# Adds the interaction indicator / product columns of the true model
# (<var>_<k>_and_<var>) to a data set (or to every data set of a list), so that
# they can be used as GLM terms and in the stepwise scope.
add_interaction_terms <- function(data){
  if(!is.data.frame(data)){
    output = sapply(data,function(x) add_interaction_terms(x), simplify = FALSE,USE.NAMES = TRUE)
    return(output)
  }
  
  data_out <- data
  data_out$bonus_malus_1_and_area <- data_out$bonus_malus*ifelse(data_out$area %in% c("A","B","C"),1,0)
  data_out$bonus_malus_2_and_area <- data_out$bonus_malus*ifelse(data_out$area %in% c("D","E"),1,0)
  data_out$vehicle_age_1_and_vehicle_power <- data_out$vehicle_age*ifelse(data_out$vehicle_power %in% c("10","11","12","13","14","15"),1,0)
  data_out$vehicle_age_2_and_vehicle_power <- data_out$vehicle_age*ifelse(data_out$vehicle_power %in% c("4","5"),1,0)
  data_out$vehicle_gas_1_and_vehicle_power <- ifelse(data_out$vehicle_gas == "Diesel" & data_out$vehicle_power %in% c("4","5","6","7"),1,0)
  data_out$vehicle_gas_2_and_vehicle_power <- ifelse(data_out$vehicle_gas == "Regular" & data_out$vehicle_power %in% c("10","11","12","13","14","15"),1,0)
  data_out$area_1_and_vehicle_brand <- ifelse(data_out$area %in% c("A","B","D") & data_out$vehicle_brand %in% c("B1","B4","B10"),1,0)
  data_out$area_2_and_vehicle_brand <- ifelse(data_out$area %in% c("C","D","E") & data_out$vehicle_brand %in% c("B2","B6","B11","B12"),1,0)
  data_out$area_3_and_vehicle_brand <- ifelse(data_out$area %in% c("A","C","E","F") & data_out$vehicle_brand %in% c("B3","B5","B13","B14"),1,0)
  data_out$area_4_and_vehicle_brand <- ifelse(data_out$area %in% c("F") & data_out$vehicle_brand %in% c("B1","B2","B12"),1,0)
  
  return(data_out)
}

modelling_data <- readRDS("Interactions/fr_tpl2_policies_train_preped.RDS")

CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels <- readRDS(
  "Interactions/GeneratedData/CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels.RDS"
) %>% dplyr::select(-all_of(colnames(.)[grepl("_dim_", colnames(.))]))
CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels$vehicle_gas = ifelse(CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels$vehicle_gas == 1, "Diesel","Regular")

CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x <- fix_list_structure(readRDS("Interactions/GeneratedData/CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x.RDS"))

# MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/GeneratedData/MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS")
MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/GeneratedData/MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS")

CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x <- read_csv("Interactions/GeneratedData/CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x.csv",col_types = cols(...1 = col_skip(), vehicle_power = col_character()))

MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/GeneratedData/MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x.RDS")

REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x <- readRDS("Interactions/GeneratedData/REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x.RDS")

VAE_interactions_5x <- read_csv("Interactions/GeneratedData/fake_data_interactions_5x.csv", col_types = cols(...1 = col_skip())) %>% mutate(vehicle_power = as.character(vehicle_power))

MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x <- readRDS("Interactions/GeneratedData/MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x.RDS")

COTE_MC_WGAN_GP <- read_csv("Interactions/GeneratedData/COTE_interactions_5x.csv", col_types = cols(...1 = col_skip())) %>% mutate(vehicle_power = as.character(vehicle_power))

Volker_Vink_5x <- readRDS("Interactions/GeneratedData/Volker_Vink_Interactions_5x.RDS") %>% purrr::map(.,function(data_in){return( data_in %>% mutate(across(where(is.factor), as.character)) %>% {.[,-c(ncol(.)-1,ncol(.))]})})

test_data <- readRDS("Interactions/fr_tpl2_policies_test.RDS")

column_prep <- readRDS("Interactions/column_prep_for_AE.RDS")

# Data sets to evaluate (name = label used in the results)
list_of_generated_datasets = list(
  "training" = modelling_data,
  "CTGAN_WITH_AE" = CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels,
  "CTGAN_WITH_AE_MICE" = CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x,
  "MICE" = MICE_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x,
  "MICE_ALL_SYTHETIC" = MICE_ALL_SYN_ORIGINAL_TRAINING_DATA_INTERACTIONS_5x,
  "CTGAN" = CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x,
  "CTGAN_MICE" = REGULAR_CTGAN_WITH_MICE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x,
  "MICE_TABULATOR" = MICE_TABULATOR_TRAINING_DATA_INTERACTIONS_5x,
  "VAE_JAMOTTON" = VAE_interactions_5x,
  "COTE_MC_WGAN_GP" = COTE_MC_WGAN_GP,
  "VOLNAR_VINK" = Volker_Vink_5x
)

# Add the interaction columns to every data set
list_of_generated_datasets = sapply(list_of_generated_datasets, function(x) add_interaction_terms(x),simplify = FALSE,USE.NAMES = TRUE)

# True coefficients of the claim-frequency model with interactions (used for the
# coefficient metrics)
true_model_coefs = data.frame(
  "Variable" = c(
    "(Intercept)",
    "I(vehicle_age - 5)",
    "I(driver_age - 5)",
    "I(bonus_malus - 100)",
    "ifelse(area == \"A\", 1, 0)",
    "ifelse(area == \"B\", 1, 0)",
    "ifelse(area == \"C\", 1, 0)",
    "ifelse(area == \"E\", 1, 0)",
    "ifelse(area == \"F\", 1, 0)",
    "ifelse(vehicle_power == \"4\", 1, 0)",
    "ifelse(vehicle_power == \"5\", 1, 0)",
    "ifelse(vehicle_power == \"6\", 1, 0)",
    "ifelse(vehicle_power == \"7\", 1, 0)",
    "ifelse(vehicle_power == \"8\", 1, 0)",
    "ifelse(vehicle_power == \"9\", 1, 0)",
    "ifelse(vehicle_power == \"11\", 1, 0)",
    "ifelse(vehicle_power == \"12\", 1, 0)",
    "ifelse(vehicle_power == \"13\", 1, 0)",
    "ifelse(vehicle_power == \"14\", 1, 0)",
    "ifelse(vehicle_power == \"15\", 1, 0)",
    "ifelse(vehicle_brand == \"B2\", 1, 0)",
    "ifelse(vehicle_brand == \"B3\", 1, 0)",
    "ifelse(vehicle_brand == \"B4\", 1, 0)",
    "ifelse(vehicle_brand == \"B5\", 1, 0)",
    "ifelse(vehicle_brand == \"B6\", 1, 0)",
    "ifelse(vehicle_brand == \"B10\", 1, 0)",
    "ifelse(vehicle_brand == \"B11\", 1, 0)",
    "ifelse(vehicle_brand == \"B12\", 1, 0)",
    "ifelse(vehicle_brand == \"B13\", 1, 0)",
    "ifelse(vehicle_brand == \"B14\", 1, 0)",
    "ifelse(vehicle_gas == \"Diesel\", 1, 0)",
    "ifelse(area %in% c(\"A\", \"B\", \"C\"), bonus_malus, 0)",
    "ifelse(area %in% c(\"D\", \"E\"), bonus_malus, 0)",
    "ifelse(vehicle_power %in% c(\"10\", \"11\", \"12\", \"13\", \"14\", \"15\"), vehicle_age, 0)",
    "ifelse(vehicle_power %in% c(\"4\", \"5\"), vehicle_age, 0)",
    "ifelse(vehicle_gas == \"Diesel\" & vehicle_power %in% c(\"4\", \"5\", \"6\", \"7\"), 1, 0)",
    "ifelse(vehicle_gas == \"Regular\" & vehicle_power %in% c(\"10\", \"11\", \"12\", \"13\", \"14\", \"15\"), 1, 0)",
    "ifelse(area %in% c(\"A\", \"B\", \"D\") & vehicle_brand %in% c(\"B1\", \"B4\", \"B10\"), 1, 0)",
    "ifelse(area %in% c(\"C\", \"D\", \"E\") & vehicle_brand %in% c(\"B2\", \"B6\", \"B11\", \"B12\"), 1, 0)",
    "ifelse(area %in% c(\"A\", \"C\", \"E\", \"F\") & vehicle_brand %in% c(\"B3\", \"B5\", \"B13\", \"B14\"), 1, 0)",
    "ifelse(area == \"F\" & vehicle_brand %in% c(\"B1\", \"B2\", \"B12\"), 1, 0)"
  ),
  "Coefficient" = c(-3,
                    0.0075,
                    -0.0075,
                    -0.0075,
                    0.15,
                    -0.5,
                    0.15,
                    0.15,
                    -0.5,
                    -0.5,
                    -0.5,
                    -0.5,
                    -0.4,
                    -0.4,
                    -0.4,
                    0,
                    0.15,
                    0.15,
                    0.15,
                    0.3,
                    0,
                    -0.5,
                    -0.5,
                    -0.5,
                    0,
                    0.2,
                    0.2,
                    0,
                    0.6,
                    0.6,
                    0.45,
                    0.0015,
                    -0.003,
                    0.015,
                    -0.015,
                    0.15,
                    -0.25,
                    0.4,
                    0.2,
                    -0.6,
                    -0.3)
)

# Launching comparison ---------------------------------------
# Run the evaluation and save ------------------------------------------------
Start_Time_0 = Sys.time()
combine_results <- generate_comparsion(
  ncores = ncores,
  list_of_generated_datasets = list_of_generated_datasets,
  actual_data = add_interaction_terms(modelling_data),
  # parts_vec <- c(1, 5, 5, 5, 5, 5, 5),
  parts_vec <- c(1,rep(5,length(list_of_generated_datasets)-1)),
  test_data = test_data,
  glm_build_function_args = list(family = poisson(link = "log")),
  formula_function_ture_formula_scope = list(
    formula_scope = c(
      'area',
      'vehicle_power',
      'vehicle_age',
      'driver_age',
      'bonus_malus',
      'vehicle_brand',
      'vehicle_gas',
      'density',
      'region',
      #Adding interaction variables to the scope for stepwise regression
      'bonus_malus_1_and_area',
      'bonus_malus_2_and_area',
      'vehicle_age_1_and_vehicle_power',
      'vehicle_age_2_and_vehicle_power',
      'vehicle_gas_1_and_vehicle_power',
      'vehicle_gas_2_and_vehicle_power',
      'area_1_and_vehicle_brand',
      'area_2_and_vehicle_brand',
      'area_3_and_vehicle_brand',
      'area_4_and_vehicle_brand'
    ),
    formula_scope_true = c(
      'area',
      'vehicle_power',
      'vehicle_age',
      'driver_age',
      'bonus_malus',
      'vehicle_brand',
      'vehicle_gas',
      'bonus_malus_1_and_area',
      'bonus_malus_2_and_area',
      'vehicle_age_1_and_vehicle_power',
      'vehicle_age_2_and_vehicle_power',
      'vehicle_gas_1_and_vehicle_power',
      'vehicle_gas_2_and_vehicle_power',
      'area_1_and_vehicle_brand',
      'area_2_and_vehicle_brand',
      'area_3_and_vehicle_brand',
      'area_4_and_vehicle_brand'
    ),
    actual_formula_true = formula(
      "number_of_claims_artificial ~ 
          1 + 
          I(vehicle_age-5) + 
          I(driver_age-5) + 
          I(bonus_malus-100) + 
          ifelse(area == 'A',1,0) + 
          ifelse(area == 'B',1,0) + 
          ifelse(area == 'C',1,0) + 
          ifelse(area == 'E',1,0) + 
          ifelse(area == 'F',1,0) + 
          ifelse(vehicle_power == '4',1,0) + 
          ifelse(vehicle_power == '5',1,0) +
          ifelse(vehicle_power == '6',1,0) +
          ifelse(vehicle_power == '7',1,0) +
          ifelse(vehicle_power == '8',1,0) +
          ifelse(vehicle_power == '9',1,0) +
          ifelse(vehicle_power == '11',1,0) +
          ifelse(vehicle_power == '12',1,0) +
          ifelse(vehicle_power == '13',1,0) +
          ifelse(vehicle_power == '14',1,0) +
          ifelse(vehicle_power == '15',1,0) +
          ifelse(vehicle_brand == 'B2',1,0) +
          ifelse(vehicle_brand == 'B3',1,0) +
          ifelse(vehicle_brand == 'B3',1,0) +
          ifelse(vehicle_brand == 'B4',1,0) +
          ifelse(vehicle_brand == 'B5',1,0) +
          ifelse(vehicle_brand == 'B6',1,0) +
          ifelse(vehicle_brand == 'B10',1,0) +
          ifelse(vehicle_brand == 'B11',1,0) +
          ifelse(vehicle_brand == 'B12',1,0) +
          ifelse(vehicle_brand == 'B13',1,0) +
          ifelse(vehicle_brand == 'B14',1,0) +
          ifelse(vehicle_gas == 'Diesel',1,0) +
          ifelse(area %in% c('A','B','C'),bonus_malus,0) +
          ifelse(area %in% c('D','E'),bonus_malus,0) +
          ifelse(vehicle_power %in% c('10','11','12','13','14','15'),vehicle_age,0) +
          ifelse(vehicle_power %in% c('4','5'),vehicle_age,0) +
          ifelse(vehicle_gas == 'Diesel' & vehicle_power %in% c('4','5','6','7'),1,0) +
          ifelse(vehicle_gas == 'Regular' & vehicle_power %in% c('10','11','12','13','14','15'),1,0) +
          ifelse(area %in% c('A','B','D') & vehicle_brand %in% c('B1','B4','B10'),1,0) +
          ifelse(area %in% c('C','D','E') & vehicle_brand %in% c('B2','B6','B11','B12'),1,0) +
          ifelse(area %in% c('A','C','E','F') & vehicle_brand %in% c('B3','B5','B13','B14'),1,0) +
          ifelse(area == 'F' & vehicle_brand %in% c('B1','B2','B12'),1,0)"
    ),
    true_model_coefs = true_model_coefs
  ),
  list_of_metric_functions = list("RMSE" = compute_rmse, "PoiDev" = compute_poidev),
  numeric_cols = column_prep$col_name[column_prep$type == "numeric"],
  categorical_cols = column_prep$col_name[column_prep$type != "numeric"],
  parting_vector = seq(from = 0, to = 1, by = 0.2),
  seed = 2024,
  Start_time = Start_Time_0
  # pre_computed_results = readRDS("Interactions/Results/combined_results_raw_new_2025_01_12_13_17_13_628612.RDS")
)

saveRDS(combine_results,paste0("Interactions/Results/Comparsion_results_",gsub(" |-|:|\\.","_",as.character(Start_Time_0)),".RDS"))
