# =============================================================================
# File    : ctgan_with_AE_generating_HPC.py
# Group   : 02 Generators | CTGAN_WITH_AE | Additional dataset (mccase), linear
# Purpose : Samples synthetic data from the trained CTGAN_WITH_AE model: 5 times
#           the number of training rows (i.e. 5 synthetic data sets), with
#           fixed numpy/torch seeds.
# Inputs  : CTGAN_models/CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_linear.pkl, InputData/mccase_training_with_AE_linear.csv (for its size)
# Outputs : GeneratedData/CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_linear_5x.csv
#           (still AE-encoded; decoded by Auto_encoder_decoder_*_HPC.R)
# Run on  : UT HPC GPU node via ctgan_with_AE_generating_HPC.sh; all paths are absolute HPC paths.
# =============================================================================

from sdv.single_table import CTGANSynthesizer
from sdv.datasets.local import load_csvs
from sdv.metadata import Metadata

#Set the randomness seeds
import numpy as np
import torch

#Generate new data using the model

# %% Load the training data (only its size is used) and the SDV metadata
data = load_csvs(folder_name="/gpfs/helios/home/atuttar/ActuarialDataGeneration/Linear/AdditionalDataset/InputData")
metadata = Metadata.load_from_json(filepath='/gpfs/helios/home/atuttar/ActuarialDataGeneration/Linear/AdditionalDataset/linear_metadata.json')
Policies_preped = data['mccase_training_with_AE_linear']


# %% Load the trained model
synthesizer = CTGANSynthesizer.load(filepath="/gpfs/helios/home/atuttar/ActuarialDataGeneration/Linear/AdditionalDataset/CTGAN_models/CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_linear.pkl")

# %% Sample 5 x the training size with fixed seeds and save as CSV
np.random.seed(18022024)
torch.manual_seed(18022024)
synthesizer.reset_sampling()
syntheticSample = synthesizer.sample(num_rows=5*len(Policies_preped),batch_size = 100)

syntheticSample.to_csv("/gpfs/helios/home/atuttar/ActuarialDataGeneration/Linear/AdditionalDataset/GeneratedData/CTGAN_WITH_AE_500E_1000B_DISC_2x256_GEN_2x256_linear_5x.csv")
