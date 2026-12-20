# =============================================================================
# File    : ctgan_generating_HPC.py
# Group   : 02 Generators | CTGAN | Linear case study (freMTPL2freq)
# Purpose : Samples synthetic data from the trained CTGAN model: 5 times
#           the number of training rows (i.e. 5 synthetic data sets), with
#           fixed numpy/torch seeds.
# Inputs  : CTGAN_models/CTGAN_500E_1000B_DISC_2x256_GEN_2x256_linear.pkl, InputData/fr_tpl2_policies_train_No_AE.csv (for its size)
# Outputs : GeneratedData/CTGAN_500E_1000B_DISC_2x256_GEN_2x256_linear_5x.csv
# Run on  : UT HPC GPU node via ctgan_generating_HPC.sh; all paths are absolute HPC paths.
# =============================================================================

from sdv.single_table import CTGANSynthesizer
from sdv.datasets.local import load_csvs
from sdv.metadata import Metadata

#Set the randomness seeds
import numpy as np
import torch

#Generate new data using the model

# %% Load the training data (only its size is used) and the SDV metadata
data = load_csvs(folder_name="/gpfs/helios/home/atuttar/ActuarialDataGeneration/Linear/InputData")
metadata = Metadata.load_from_json(filepath='/gpfs/helios/home/atuttar/ActuarialDataGeneration/Linear/linear_No_AE_metadata.json')
Policies_preped = data['fr_tpl2_policies_train_No_AE']
Policies_preped = Policies_preped.drop(Policies_preped.columns[0],axis = 1)
Policies_preped["vehicle_power"]=Policies_preped["vehicle_power"].astype(str)


# %% Load the trained model
synthesizer = CTGANSynthesizer.load(filepath="/gpfs/helios/home/atuttar/ActuarialDataGeneration/Linear/CTGAN_models/CTGAN_500E_1000B_DISC_2x256_GEN_2x256_linear.pkl")

# %% Sample 5 x the training size with fixed seeds and save as CSV
np.random.seed(18022024)
torch.manual_seed(18022024)
synthesizer.reset_sampling()
syntheticSample = synthesizer.sample(num_rows=5*len(Policies_preped),batch_size = 100)

syntheticSample.to_csv("/gpfs/helios/home/atuttar/ActuarialDataGeneration/Linear/GeneratedData/CTGAN_500E_1000B_DISC_2x256_GEN_2x256_linear_5x.csv")