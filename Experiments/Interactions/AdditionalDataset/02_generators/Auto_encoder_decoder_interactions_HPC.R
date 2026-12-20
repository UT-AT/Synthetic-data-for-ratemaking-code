# =============================================================================
# File    : Auto_encoder_decoder_interactions_HPC.R
# Group   : 02 Generators | CTGAN_WITH_AE post-processing | Additional dataset (mccase), interactions
# Purpose : Decodes the CTGAN_WITH_AE sample back to categorical labels. For
#           every AE-encoded variable, each synthetic row is assigned the level
#           whose autoencoder representation (encoding centre) is nearest in
#           Euclidean distance (nearest-centroid decoding).
# Inputs  : Interactions/AdditionalDataset/mccase_training_Auto_encoders.RDS,
#           Interactions/AdditionalDataset/GeneratedData/CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x.csv
# Outputs : Interactions/AdditionalDataset/labels_for_CTGAN_WITH_AE_..._Interactions_5x.RDS and
#           Interactions/AdditionalDataset/GeneratedData/CTGAN_WITH_AE_..._interactions_5x_with_labels.RDS
# Run on  : UT HPC via Auto_encoder_decoder_interactions_HPC.sh (absolute HPC paths).
# =============================================================================

# library(tidyverse)
# #library(mice)
# library(rlang)
# #library(keras)
# #library(tensorflow)
set.seed(2024)

# Setup: HPC working directory and R library ------------------------------
setwd("/gpfs/helios/home/atuttar/ActuarialDataGeneration")
.libPaths("/gpfs/helios/home/atuttar/r-libs")
library(tidyverse,lib.loc = "/gpfs/helios/home/atuttar/r-libs")
library(rlang,lib.loc = "/gpfs/helios/home/atuttar/r-libs")
library(foreach, lib.loc = "/gpfs/helios/home/atuttar/r-libs")
library(stringr, lib.loc = "/gpfs/helios/home/atuttar/r-libs")

ncores = 16


# Load the trained autoencoders and the encoded CTGAN_WITH_AE sample -------
#Load saved Auto_Encoders and datasets
Auto_Encoders <- readRDS("/gpfs/helios/home/atuttar/ActuarialDataGeneration/Interactions/AdditionalDataset/mccase_training_Auto_encoders.RDS")

CTGAN_with_AE <- read_csv("/gpfs/helios/home/atuttar/ActuarialDataGeneration/Interactions/AdditionalDataset/GeneratedData/CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x.csv")
CTGAN_with_AE <- CTGAN_with_AE %>% select(-c("...1"))

column_prep <- Auto_Encoders[["column_prep"]]

Auto_Encoders[["column_prep"]] <- NULL

# Nearest-centroid decoding helpers ---------------------------------------
#Define functions for adding distance to Encoded mapping and functions to add labels based on smallest distance to encoding center
# Minkowski distance (default p = 2, Euclidean) between every row of `p1`
# and the point `p2`.
distance_function<- function(p1,p2,...){
  p = list(...)$p
  p = ifelse(is.null(p),2,p)
  out <- p1 %>% apply(MARGIN = 1,FUN = function(x){abs(x-p2)^p}) %>% lapply(FUN = function(x){(sum(x))^(1/p)}) %>% unlist()
  return(out)
}

# Adds column dist_<label> with the distance of each row's encoded
# coordinates (`point_cols`) to one level's encoding centre
# (`point_and_label`: first element = level label, rest = coordinates).
add_distances<- function(data,point_cols,point_and_label,distance_function,...){
  #... used for distance function parameters
  #Point_and_label is assumed to have first col be the label
  label=point_and_label[,1]
  coords = point_and_label[,-1]
  colname = paste0("dist_",label)
  data_for_dist = data %>% select(all_of(point_cols))
  data_with_distaces <- data %>% mutate(!!rlang::sym(colname):=distance_function(p1=data_for_dist,p2=coords,list(...)))
  return(data_with_distaces)
}

# For each row, returns the level whose encoding centre is closest
# (nearest-centroid decoding), as a one-column data frame.
add_label_for_each <- function(data_with_dist,label_col_name ="label"){
  dist_cols = colnames(data_with_dist)[grepl("dist_",colnames(data_with_dist))]
  dist_labels = stringr::str_split(dist_cols,"dist_") %>% unlist() %>% {.[-which(. == "")]}
  labels = dist_labels[apply(data_with_dist %>% select(all_of(dist_cols)), MARGIN = 1, FUN = which.min)]
  labels_out = data.frame(labels)
  colnames(labels_out) <- label_col_name
  return(labels_out)
}


# Adds the distance columns for all levels (`centers`) of one variable.
process_centers <- function(data,point_cols,centers,distance_function,...){
  for(center_row in seq(nrow(centers))){
    center = centers[center_row,]
    cat(paste0("Wokring on (",paste0(center,collapse = "; "),")\n"))
    data <- add_distances(data = data,point_cols = point_cols,point_and_label=center,distance_function=distance_function,list(...))
  }
  return(data)
}

cat("STARTING CLUSTER")

# Register the parallel backend (one foreach worker per categorical variable)
if(as.character(ncores) == '-1'){
  doParallel::registerDoParallel(parallel::detectCores())
}else if(as.character(ncores) == '1'){
  foreach::registerDoSEQ()
}else{
  doParallel::registerDoParallel(ncores)
}

# foreach::getDoParRegistered()
# foreach::getDoParWorkers()

# Decode every AE-encoded categorical variable -----------------------------
labels = foreach(
  AE = names(Auto_Encoders),
  .combine = cbind,
  .packages = c("dplyr", "rlang", "stringr")
) %dopar% {
  output_label = process_centers(
    data = CTGAN_with_AE,
    point_cols = colnames(CTGAN_with_AE)[grepl(AE, colnames(CTGAN_with_AE))],
    centers = Auto_Encoders[[AE]]$representation,
    distance_function = distance_function
  ) %>% add_label_for_each(label_col_name = AE)
  return(output_label)
}

# doParallel::stopImplicitCluster()
# parallel::stopCluster(cl)
# 
# rm(cl,ncores)

cat("SAVING")

# Save the decoded labels and the CTGAN_WITH_AE sample with labels attached
saveRDS(labels,"/gpfs/helios/home/atuttar/ActuarialDataGeneration/Interactions/AdditionalDataset/labels_for_CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_Interactions_5x.RDS")
#labels <- readRDS("Experiments/Interactions/labels_for_CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256.RDS")

CTGAN_with_AE <- dplyr::bind_cols(CTGAN_with_AE,labels)

saveRDS(CTGAN_with_AE,"/gpfs/helios/home/atuttar/ActuarialDataGeneration/Interactions/AdditionalDataset/GeneratedData/CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_interactions_5x_with_labels.RDS")