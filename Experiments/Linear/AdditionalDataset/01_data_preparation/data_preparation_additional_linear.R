# =============================================================================
# File    : data_preparation_additional_linear.R
# Group   : 01 Data preparation | Additional dataset ("mccase"), linear formula
# Purpose : Prepares the additional data set: the Swedish motorcycle data
#           (dataOhlsson from Ohlsson & Johansson 2010, as used by Jamotton &
#           Hainaut 2024). Claim counts are replaced by Poisson counts
#           simulated from a known linear formula (exposure = 1), the data are
#           split 90/10 (stratified), and one autoencoder per categorical
#           variable is trained for the CTGAN_WITH_AE generator.
# Inputs  : insuranceData::dataOhlsson.
# Outputs : Experiments/Linear/AdditionalDataset/InputData/mccase_training_linear.{RDS,csv},
#           .../InputData/mccase_testing_linear.RDS,
#           .../mccase_training_Auto_encoders.RDS, .../mccase_training_column_prep.RDS,
#           .../InputData/mccase_training_with_AE_linear.{RDS,csv}.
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

# reticulate::use_condaenv("CUDA118")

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

# Linear predictor of the additional data set: centred numeric effects of
# vehicleAge and ownerAge plus grouped effects of geoZone, vehicleClass and
# bonusMalus (gender has no effect).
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

dataOhlsson= generate_claims(data = dataOhlsson,formula = formula_linear,seed = 2024)
table(dataOhlsson$number_of_claims_artificial)
#     0     1     2     3 
# 60400  3983   162     3 
sum(dataOhlsson$number_of_claims_artificial)/nrow(dataOhlsson)
# 0.06686497

# Train/test split --------------------------------------------------------
#Although dataset is very small (64k obs), it will have to be split into training and test set to be used in the experiments
set.seed(2026)
split_dict = rsample::initial_split(dataOhlsson,prop = 0.9,strata = "number_of_claims_artificial",pool = 0.1)
training_data = rsample::training(split_dict)
testing_data = rsample::testing(split_dict)
training_data %>% summarise(number_of_claims_sum = sum(number_of_claims_artificial),obs = n(),unique_claims = paste0(unique(number_of_claims_artificial),collapse = "; "),freq = sum(number_of_claims_artificial)/n())
#   number_of_claims_sum   obs unique_claims       freq
# 1                 3907 58093    0; 1; 2; 3 0.06725423
testing_data %>% summarise(number_of_claims_sum = sum(number_of_claims_artificial),obs = n(),unique_claims = paste0(unique(number_of_claims_artificial),collapse = "; "),freq = sum(number_of_claims_artificial)/n())
#   number_of_claims_sum  obs unique_claims       freq
# 1                  409 6455       0; 1; 2 0.06336174

# Save the prepared training/test data (CSV copy is the CTGAN input without AE).
saveRDS(training_data,"Experiments/Linear/AdditionalDataset/InputData/mccase_training_linear.RDS")
write.csv(training_data,"Experiments/Linear/AdditionalDataset/InputData/mccase_training_linear.csv")
saveRDS(testing_data,"Experiments/Linear/AdditionalDataset/InputData/mccase_testing_linear.RDS")

# # Auto Encoder setup ------------------------------------------------------

modelling_data = training_data

# Column metadata used by the autoencoders: variable type, number of distinct
# values, target (encoded) dimension and base level of each variable.
column_prep = data.frame(col_name = colnames(modelling_data))
#gender remains binary variable
column_prep$type = c("numeric","numeric","factor","factor","numeric","factor","numeric")
column_prep$dimension_org = apply(modelling_data,MARGIN = 2,function(x)length(unique(x)))
column_prep$dimension_to = c(0,2,3,3,0,3,0) #For numeric variables dimension_to is set to 0 since they will not be encoded
column_prep$baselevel = c(NA,"M","3","3",NA,"5",NA)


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
saveRDS(Auto_Encoders,"Experiments/Linear/AdditionalDataset/mccase_training_Auto_encoders.RDS")
saveRDS(column_prep,"Experiments/Linear/AdditionalDataset/mccase_training_column_prep.RDS")

modelling_data_with_AE$gender = ifelse(modelling_data_with_AE$gender =="M",1,0)
modelling_data_with_AE = modelling_data_with_AE %>% select(-c(names(Auto_Encoders)[!grepl("column_prep",names(Auto_Encoders))]))
saveRDS(modelling_data_with_AE,"Experiments/Linear/AdditionalDataset/InputData/mccase_training_with_AE_linear.RDS")
write.csv(modelling_data_with_AE,"Experiments/Linear/AdditionalDataset/InputData/mccase_training_with_AE_linear.csv")

