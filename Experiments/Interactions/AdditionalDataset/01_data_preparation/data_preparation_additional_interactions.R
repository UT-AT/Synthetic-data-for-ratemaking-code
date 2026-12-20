# =============================================================================
# File    : data_preparation_additional_interactions.R
# Group   : 01 Data preparation | Additional dataset ("mccase"), interactions
# Purpose : Same as data_preparation_additional_linear.R (Swedish motorcycle
#           data, dataOhlsson from Ohlsson & Johansson 2010), but the
#           simulated Poisson claim counts include interaction terms:
#           geoZone x bonusMalus (categorical x categorical) and
#           vehicleAge x vehicleClass (numeric x categorical). Also trains one
#           autoencoder per categorical variable for CTGAN_WITH_AE.
# Inputs  : insuranceData::dataOhlsson.
# Outputs : Experiments/Interactions/AdditionalDataset/InputData/mccase_training_interactions.{RDS,csv},
#           .../InputData/mccase_testing_interactions.RDS,
#           .../mccase_training_Auto_encoders.RDS, .../mccase_training_column_prep.RDS,
#           .../InputData/mccase_training_with_AE_interactions.{RDS,csv}.
# Requires: keras + tensorflow (Python virtualenv "r-tensorflow" via reticulate).
# Usage   : Run interactively with the project root as working directory.
# =============================================================================

library(dplyr)

#Prepare data used in Jamotton, Hainaut 2024 
#(original data source from book Non-Life Insurance Pricing with Generalized Linear Models; Ohlsson,Johansson 2010)

# Load data ---------------------------------------------------------------
# install.packages("insuranceData")
library(insuranceData)
data("dataOhlsson")

#Rename column names to english equivalents
dataOhlsson <- dataOhlsson %>% rename(
  ownerAge = agarald,
  gender = kon,
  geoZone = zon,
  vehicleClass = mcklass,
  vehicleAge = fordald,
  bonusMalus = bonuskl,
  numberOfClaims = antskad,
  claimCost = skadkost
)

#Setting correct data types
dataOhlsson <- dataOhlsson %>% mutate(
  ownerAge = as.numeric(ownerAge),
  gender = as.factor(gender),
  geoZone = as.factor(geoZone),
  vehicleClass = as.factor(vehicleClass),
  vehicleAge = as.numeric(vehicleAge),
  bonusMalus = as.factor(bonusMalus),
  numberOfClaims = as.numeric(numberOfClaims),
  claimCost = as.numeric(claimCost)
)

#Since exposure and original claim and cost counts are not going to be used, these are discarded
dataOhlsson <- dataOhlsson %>% select(-c(duration, numberOfClaims, claimCost))

# Simulate claim counts ---------------------------------------------------
#Assume all policies have exposure of 1 year
#Creating function to add linear formula expected mean to the function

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

# Main-effects part of the linear predictor (same as the linear variant):
# vehicleAge, ownerAge, geoZone, vehicleClass, bonusMalus (gender unused).
formula_linear <- function(data){
  data$expected_means = formula_constant(data)
  
  #Adding numeric variables
  data$expected_means = data$expected_means+0.0075*(data$vehicleAge-5) #Beta_vehicle_age = 0.01 centered at 5
  data$expected_means = data$expected_means-0.0075*(data$ownerAge-35) #Beta_driver_age = -0.01 centered at 35
  

  #Effects taken based on data from the book.
  #Adding categorical variables
  data$expected_means = data$expected_means+0.15*ifelse(data$geoZone %in% c("1","2"),1,0)-0.5*ifelse(data$geoZone %in% c("5","6","7"),1,0) #zones 3 and 4 remain as baseline
  data$expected_means = data$expected_means-0.3*ifelse(data$vehicleClass %in% c("1","2"),1,0)+0.15*ifelse(data$vehicleClass %in% c("4"),1,0)+0.35*ifelse(data$vehicleClass %in% c("5"),1,0) +0.55*ifelse(data$vehicleClass %in% c("6","7"),1,0)#3 remains as baseline
  data$expected_means = data$expected_means+0.25*ifelse(data$bonusMalus %in% c("1","2"),1,0)+0.125*ifelse(data$bonusMalus %in% c("3","4"),1,0)#classe 5,6,7 remain as baseline
  
  #Gender is not used
  
  return(data$expected_means)
}

# Linear predictor with interactions: main effects plus
# geoZone x bonusMalus and vehicleAge x vehicleClass terms.
formula_num_cat_interactions <- function(data){
  data$expected_means = formula_linear(data)
  
  #Adding interactions between Bonus_Malus and geoZone
  #Adding decreaseing coefficients for zones 1,2 (high density) and high bonus malus classes 5,6,7
  data$expected_means = data$expected_means - 0.25*ifelse(data$geoZone %in% c("1","2"),1,0)*ifelse(data$bonusMalus %in% c("5","6","7"),1,0)
  #Opposite for cases with zones 1,2 (high density) and low bonus malus classes 1,2
  data$expected_means = data$expected_means + 0.25*ifelse(data$geoZone %in% c("1","2"),1,0)*ifelse(data$bonusMalus %in% c("1","2"),1,0)
  #Additional cases for average bonus malus classes in northern and island territories (zones 5,6,7)
  data$expected_means = data$expected_means + 0.25*ifelse(data$geoZone %in% c("5","6","7"),1,0)*ifelse(data$bonusMalus %in% c("3","4"),1,0)
  
  #Adding interaction between vehicleAge and vehicleClass
  
  #Increasing trend if older vehicle and higher class values
  data$expected_means = data$expected_means + 0.015*data$vehicleAge*ifelse(data$vehicleClass %in% c("5","6","7"),1,0)
  #Decreasing trend if older vehicle and lower class values
  data$expected_means = data$expected_means - 0.01*data$vehicleAge*ifelse(data$vehicleClass %in% c("1","2","3"),1,0)
  #Power class 4 remains untouched
  
  return(data$expected_means)
}


dataOhlsson= generate_claims(data = dataOhlsson,formula = formula_num_cat_interactions,seed = 2024)
table(dataOhlsson$number_of_claims_artificial)
#     0     1     2     3 
# 60400  3983   162     3 
sum(dataOhlsson$number_of_claims_artificial)/nrow(dataOhlsson)
# 0.0696381

# Train/test split --------------------------------------------------------
#Although dataset is very small (64k obs), it will have to be split into training and test set to be used in the experiments
set.seed(2026)
split_dict = rsample::initial_split(dataOhlsson,prop = 0.9,strata = "number_of_claims_artificial",pool = 0.1)
training_data = rsample::training(split_dict)
testing_data = rsample::testing(split_dict)
training_data %>% summarise(number_of_claims_sum = sum(number_of_claims_artificial),obs = n(),unique_claims = paste0(unique(number_of_claims_artificial),collapse = "; "),freq = sum(number_of_claims_artificial)/n())
#   number_of_claims_sum   obs unique_claims       freq
# 1                 4076 58093    0; 1; 2; 3 0.07016336
testing_data %>% summarise(number_of_claims_sum = sum(number_of_claims_artificial),obs = n(),unique_claims = paste0(unique(number_of_claims_artificial),collapse = "; "),freq = sum(number_of_claims_artificial)/n())
#   number_of_claims_sum  obs unique_claims       freq
# 1                  419 6455    0; 1; 2; 3 0.06491092

# Save the prepared training/test data (CSV copy is the CTGAN input without AE).
saveRDS(training_data,"Experiments/Interactions/AdditionalDataset/InputData/mccase_training_interactions.RDS")
write.csv(training_data,"Experiments/Interactions/AdditionalDataset/InputData/mccase_training_interactions.csv")
saveRDS(testing_data,"Experiments/Interactions/AdditionalDataset/InputData/mccase_testing_interactions.RDS")

# # Auto Encoder setup ------------------------------------------------------

modelling_data = training_data

# Column metadata used by the autoencoders: variable type, number of distinct
# values and target (encoded) dimension of each variable.
column_prep = data.frame(col_name = colnames(modelling_data))
#gender remains binary variable
column_prep$type = c("numeric","numeric","factor","factor","numeric","factor","numeric")
column_prep$dimension_org = apply(modelling_data,MARGIN = 2,function(x)length(unique(x)))
column_prep$dimension_to = c(0,2,3,3,0,3,0) #For numeric variables dimension_to is set to 0 since they will not be encoded


reticulate::use_virtualenv("r-tensorflow")
#Follow guide on https://tensorflow.rstudio.com/install/ to install tensorflow
library(keras)
library(tensorflow)


#Auto Encoder NN params
# Autoencoder training hyper-parameters.
AE_hyperparams = data.frame(
  epoch=100,
  batch_size=1000,
  learning_rate=0.001
)

# Trains a one-hidden-layer autoencoder for one categorical column: one-hot
# input -> linear encoder layer of size `dimension_to` (no bias) -> softmax
# decoder, cross-entropy loss with early stopping. Returns NULL for numeric
# columns and for columns where the encoding would not reduce the dimension.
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

# Train an autoencoder for every categorical column and add the encoded
# representation (one row per level) to the training data.
Auto_Encoders  = list()

modelling_data_with_AE = modelling_data

for(row in seq(nrow(column_prep))){
  print(paste0("Training Auto Encoder for column ",row," of ",nrow(column_prep)))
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

# Save the autoencoders and the AE-encoded training data (gender as 0/1;
# original categorical columns removed).
saveRDS(Auto_Encoders,"Experiments/Interactions/AdditionalDataset/mccase_training_Auto_encoders.RDS")
saveRDS(column_prep,"Experiments/Interactions/AdditionalDataset/mccase_training_column_prep.RDS")

modelling_data_with_AE$gender = ifelse(modelling_data_with_AE$gender =="M",1,0)
modelling_data_with_AE = modelling_data_with_AE %>% select(-c(names(Auto_Encoders)[!grepl("column_prep",names(Auto_Encoders))]))
saveRDS(modelling_data_with_AE,"Experiments/Interactions/AdditionalDataset/InputData/mccase_training_with_AE_interactions.RDS")
write.csv(modelling_data_with_AE,"Experiments/Interactions/AdditionalDataset/InputData/mccase_training_with_AE_interactions.csv")


