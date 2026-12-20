# =============================================================================
# File    : ctgan_training_HPC_interactions.py
# Group   : 02 Generators | CTGAN | Additional dataset (mccase), interactions
# Purpose : Trains the CTGAN generator (SDV CTGANSynthesizer: 500 epochs,
#           batch size 1000, 2x256 generator and discriminator, pac = 10)
#           on the prepared training data (categorical columns as categories)
#           and saves the fitted model.
# Inputs  : InputData/mccase_training_interactions.csv, SDV metadata Interactions_No_AE_metadata.json
# Outputs : CTGAN_models/CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions.pkl
# Run on  : UT HPC GPU node via ctgan_training_HPC_interactions.sh; all paths are absolute HPC paths.
# =============================================================================

import time
from sdv.datasets.local import load_csvs
from sdv.metadata import Metadata
from sdv.single_table import CTGANSynthesizer


start_time = time.time()
# %% Load the training data and the SDV metadata
data = load_csvs(folder_name="/gpfs/helios/home/atuttar/ActuarialDataGeneration/Interactions/AdditionalDataset/InputData")

metadata = Metadata.load_from_json(filepath='/gpfs/helios/home/atuttar/ActuarialDataGeneration/Interactions/AdditionalDataset/Interactions_No_AE_metadata.json')
Policies_preped = data['mccase_training_interactions']
Policies_preped = Policies_preped.drop(Policies_preped.columns[0],axis = 1)
Policies_preped["gender"] = Policies_preped["gender"].astype(str)
Policies_preped["geoZone"] = Policies_preped["geoZone"].astype(str)
Policies_preped["vehicleClass"] = Policies_preped["vehicleClass"].astype(str)
Policies_preped["bonusMalus"] = Policies_preped["bonusMalus"].astype(str)

# %% Configure the CTGAN synthesizer
synthesizer = CTGANSynthesizer(
    metadata=metadata,
    enforce_rounding=True,
    epochs=500,
    verbose=True,
    enforce_min_max_values=True,
    cuda=True,
    batch_size=1000,
    discriminator_dim = (256,256),
    generator_dim= (256,256),
    log_frequency=False,
    pac=10,
 
)

# %% Train the model, save it and report the run time (seconds)
synthesizer.fit(Policies_preped)

synthesizer.save(filepath="/gpfs/helios/home/atuttar/ActuarialDataGeneration/Interactions/AdditionalDataset/CTGAN_models/CTGAN_500E_1000B_DISC_2x256_GEN_2x256_interactions.pkl")

end_time = time.time()
print(end_time-start_time)
