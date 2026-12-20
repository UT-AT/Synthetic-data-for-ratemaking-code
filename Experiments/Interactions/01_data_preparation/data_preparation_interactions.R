# =============================================================================
# File    : data_preparation_interactions.R
# Group   : 01 Data preparation | Interactions case study (freMTPL2freq)
# Purpose : Builds the training/test data for the "interactions" case study.
#           Same steps as data_preparation_linear.R (90/10 split, same seeds),
#           but the simulated Poisson claim counts come from the linear
#           formula PLUS interaction terms: two numeric x categorical
#           (bonus_malus x area, vehicle_age x vehicle_power) and two
#           categorical x categorical (vehicle_gas x vehicle_power,
#           area x vehicle_brand).
# Inputs  : freMTPL2freq, pulled with cellar::cellar_pull("fr_tpl2_policies");
#           Experiments/fr_tpl2_policies_Auto_encoders.RDS
#           (pre-trained autoencoders; the training code below is commented
#           out and kept for reference only).
# Outputs : Experiments/Interactions/fr_tpl2_policies_train_preped_with_AE.RDS
#           and Experiments/Interactions/InputData/fr_tpl2_policies_train_with_AE.csv.
# Paper   : arXiv:2509.02171, case studies (simulated claim counts,
#           interaction formula) and the autoencoder methodology section.
# Usage   : Run interactively with the project root as working directory.
# =============================================================================

library(tidyverse)
#library(mice)
library(rlang)
library(keras)
library(tensorflow)
set.seed(2024)

# Functions for generating true model claims ------------------------------

# Simulates the artificial claim counts: Poisson draws with log-mean given by
# `formula(data)`; adds them as column `number_of_claims_artificial`.
generate_claims <- function(data,formula,seed= 2024){
  set.seed(seed)
  data$number_of_claims_artificial = rpois(n = nrow(data),lambda = exp(formula(data)))
  return(data)
}

# Intercept of the log claim frequency (exp(-3) ~ 5% base frequency).
formula_constant <- function(data){
  return(rep(-3,times = nrow(data)))
}

# Main-effects part of the linear predictor (identical to the linear case
# study). DENSITY and REGION are intentionally left out of the true model.
formula_linear <- function(data){
  data$expected_means = formula_constant(data)
  
  #Adding numeric variables
  data$expected_means = data$expected_means+0.0075*(data$vehicle_age-5) #Beta_vehicle_age = 0.01 centered at 5
  data$expected_means = data$expected_means-0.0075*(data$driver_age-35) #Beta_driver_age = -0.01 centered at 35
  data$expected_means = data$expected_means-0.0075*(data$bonus_malus-100) # #Beta_bonus_malus = -0.01 but centered at 100 (so for 50, it is +0.05 and for 150 it is -0.05)
  
  #Adding categorical variables
  data$expected_means = data$expected_means+0.15*ifelse(data$area %in% c("A","C","E"),1,0)-0.5*ifelse(data$area %in% c("B","F"),1,0) #D remains at 0 increase or decrease
  data$expected_means = data$expected_means-0.5*ifelse(data$vehicle_power %in% c("4","5","6"),1,0)-0.4*ifelse(data$vehicle_power %in% c("7","8","9"),1,0)+0.15*ifelse(data$vehicle_power %in% c("12","13","14"),1,0)+0.3*ifelse(data$vehicle_power %in% c("15"),1,0)#10,11 give 0
  data$expected_means = data$expected_means-0.5*ifelse(data$vehicle_brand %in% c("B3","B4","B5"),1,0)+0.20*ifelse(data$vehicle_brand %in% c("B10","B11"),1,0)+0.6 *ifelse(data$vehicle_brand %in% c("B13","B14"),1,0)#B1,B2,B6 and B12 at 0
  data$expected_means = data$expected_means+0.45*ifelse(data$vehicle_gas %in% c("Diesel"),1,0)#Regular set to 0
  # data$expected_means = data$expected_means-0.10*ifelse(substr(data$region,2,2) %in% c("1"),1,0)-0.02*ifelse(substr(data$region,2,2) %in% c("2","3","4"),1,0)+0.05*ifelse(substr(data$region,2,2) %in% c("7","8","9"),1,0) #region with R5* set to 0
  
  return(data$expected_means)
}

# Linear predictor of the "interactions" case study: linear main effects plus
# the four interaction terms used to generate the claim counts.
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

# General data prep -------------------------------------------------------

# Load the original freMTPL2freq portfolio.
freMTPL2freq <- cellar::cellar_pull("fr_tpl2_policies")

options(pillar.print_max = 400)

# 90% / 10% split into training ("learn") and test sets (same seed as the
# linear case study, so both case studies share the same split).
set.seed(100)
ll <- sample (c (1: nrow ( freMTPL2freq )) , round (0.9* nrow ( freMTPL2freq )) , replace = FALSE )
learn <- freMTPL2freq [ll ,]
test <- freMTPL2freq [-ll ,]

# Keep only the covariates and add the simulated claim counts.
modelling_data <- learn %>% dplyr::select(-c(num_claims,exposure,policy_id))

# modelling_data$expected_mean <- formula_num_cat_interactions(modelling_data)
# hist(modelling_data$expected_mean)
modelling_data <- generate_claims(data = modelling_data,formula = formula_num_cat_interactions,seed = 2024)
# hist(modelling_data$number_of_claims_artificial)
# modelling_data %>% filter(number_of_claims_artificial >= 1) %>% nrow()/nrow(modelling_data) #0.06040524

# hist(formula_linear(modelling_data),breaks = 100)
# hist(formula_num_cat_interactions(modelling_data),breaks = 100)


# Column metadata used by the autoencoders: variable type, number of distinct
# values and the target (encoded) dimension for each categorical variable.
column_prep = data.frame(col_name = colnames(modelling_data))
column_prep$type = c("factor","factor","numeric","numeric","numeric","factor","factor","numeric","factor","numeric")
column_prep$dimension_org = apply(modelling_data,MARGIN = 2,function(x)length(unique(x)))
column_prep$dimension_to = c(2,4,0,0,0,4,2,0,7,0)

saveRDS(test,"Experiments/Interactions/fr_tpl2_policies_test.RDS")
saveRDS(learn,"Experiments/Interactions/fr_tpl2_policies_train_raw.RDS")
saveRDS(modelling_data,"Experiments/Interactions/fr_tpl2_policies_train_preped.RDS")
saveRDS(column_prep,"Experiments/Interactions/column_prep_for_AE.RDS")
write.csv(modelling_data,"Experiments/Interactions/InputData/fr_tpl2_policies_train_No_AE.csv",row.names = FALSE)

# # Auto Encoder setup ------------------------------------------------------

# Autoencoder section based on Delong, Kozack (2023) code:
# https://github.com/LukaszDelong/Autoencoders/blob/main/categorical_autoencoders.R

# #Auto Encoder NN params
AE_hyperparams = data.frame(
  epoch=100,
  batch_size=1000,
  learning_rate=0.001
)

train_autoEncoder<- function(column,dataset,AE_hyperparams,column_prep,seed){
  Sys.setenv(PYTHONHASHSEED = seed)
  set.seed(seed)
  reticulate::py_set_seed(seed)
  tensorflow::tf$random$set_seed(seed)
  
  if(column_prep$type[which(column_prep$col_name == column)]!="factor"){
    return(NULL)
  }
  
  dimension_org = column_prep$dimension_org[which(column_prep$col_name == column)]
  dimension_to = column_prep$dimension_to[which(column_prep$col_name == column)]
  
  col_org_mtx = fastDummies::dummy_cols(dataset %>% select(all_of(column)),column) %>% select(-all_of(column)) %>% data.matrix()
  
  if(dimension_to < dimension_org){
    col_noise_mtx = col_org_mtx
  }else if(dimension_to == dimension_org){
    message(paste0("Use dummy encoding instead for column ", column,"."))
    return(NULL)
  }else{
    message(paste0("For column ", column," supplied dimension is bigger than original dimension. Adding salt and pepper noise to the output"))
    props = dataset %>% group_by(across(all_of(column))) %>% summarise(count = n()) %>% mutate(prop = count/sum(count))
    sample_mtx = sample(x=props[,column],size = nrow(dataset),replace = TRUE,prob = props$prop) %>% fastDummies::dummy_cols() %>% select(-all_of(column)) %>% data.matrix()
  }
  
  Input = layer_input(shape = c(dimension_org),name=paste0("Input_",column))
  
  Output = Input %>%
    layer_dense(units = dimension_to,activation = "linear",use_bias = FALSE,name = "encoder") %>%
    layer_dense(units = dimension_org,activation = "softmax",use_bias = TRUE)
  
  AutoEncoder_Model = keras_model(inputs = Input,outputs = Output)
  
  summary(AutoEncoder_Model)
  
  AutoEncoder_Model %>% compile(optimizer=optimizer_nadam(learning_rate=AE_hyperparams$learning_rate),
                                loss="categorical_crossentropy")
  
  CBs=list(callback_early_stopping(monitor="val_loss", min_delta=0,
                                   patience=15, verbose=1, mode=c("min"),
                                   restore_best_weights=TRUE))
  
  network=AutoEncoder_Model %>% fit(col_noise_mtx,col_org_mtx,
                                    epochs=AE_hyperparams$epoch,
                                    batch_size=AE_hyperparams$batch_size,
                                    verbose = 1,
                                    validation_data=list(col_noise_mtx,col_org_mtx),
                                    callbacks=CBs)
  
  
  output = list()
  #output[["matrix"]] = col_org_mtx
  output[["model"]] = AutoEncoder_Model
  output[["trained_network"]] = network
  
  if(dimension_to>dimension_org){
    output[["noise_mtx"]] = col_noise_mtx
  }
  
  return(output)
}


# Training Auto Encoders --------------------------------------------------

Auto_Encoders  = list()

modelling_data_with_AE = modelling_data

for(row in seq(nrow(column_prep))){
  col_prep = column_prep[row,]
  AE = col_prep$col_name
  Auto_Encoders[[AE]] = train_autoEncoder(column =  AE,
                                          dataset = modelling_data,
                                          AE_hyperparams = AE_hyperparams,
                                          column_prep = column_prep,
                                          seed = 2014)
  if(!is.null(Auto_Encoders[[AE]])){
    AE = col_prep$col_name
    Auto_Encoders[[AE]][["encoder"]] = keras_model(inputs=Auto_Encoders[[AE]][["model"]]$input, outputs=get_layer(Auto_Encoders[[AE]][["model"]], "encoder")$output)
    Auto_Encoders[[AE]][["representation"]] = Auto_Encoders[[AE]][["encoder"]] %>%  predict(fastDummies::dummy_cols(modelling_data %>% select(all_of(AE)),AE) %>% select(-all_of(AE)) %>% data.matrix()) %>% as.data.frame() %>% {cbind(modelling_data %>% select(all_of(AE)),.)} %>% {.[!duplicated(.),]} %>% {setNames(object = .,nm = c(AE,paste0(AE,"_dim_",seq(ncol(.)-1))))}
    modelling_data_with_AE = left_join(x=modelling_data_with_AE,y = Auto_Encoders[[AE]][["representation"]] ,by = AE)
    
  }
}

Auto_Encoders[["column_prep"]] <- column_prep

saveRDS(Auto_Encoders,"Experiments/Interactions/fr_tpl2_policies_Auto_encoders.RDS")

modelling_data_with_AE$vehicle_gas = ifelse(modelling_data_with_AE$vehicle_gas =="Diesel",1,0)


# By passing auto encoder training -----------------------------------------


# Replace each categorical column by its saved AE representation
# (looked up per level), instead of retraining the autoencoders.
fr_tpl2_policies_Auto_encoders <- readRDS("Experiments/Interactions/fr_tpl2_policies_Auto_encoders.RDS")

modelling_data_with_AE = modelling_data

for(AE in names(fr_tpl2_policies_Auto_encoders)){
  if(AE == "column_prep"){
    next
  }
  representation <- fr_tpl2_policies_Auto_encoders[[AE]]$representation
  modelling_data_with_AE = bind_cols(modelling_data_with_AE %>% select(-all_of(AE)),representation[match(modelling_data_with_AE[[AE]],representation[[AE]]),] %>% select(-all_of(AE)))
}

# Binary encoding of vehicle_gas (Diesel = 1, Regular = 0), then save.
modelling_data_with_AE$vehicle_gas = ifelse(modelling_data_with_AE$vehicle_gas =="Diesel",1,0)
saveRDS(modelling_data_with_AE,"Experiments/Interactions/fr_tpl2_policies_train_preped_with_AE.RDS")
write.csv(modelling_data_with_AE,"Experiments/Interactions/InputData/fr_tpl2_policies_train_with_AE.csv",row.names = FALSE)
