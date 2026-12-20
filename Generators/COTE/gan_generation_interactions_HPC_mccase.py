# =============================================================================
# File    : gan_generation_interactions_HPC_mccase.py
# Group   : 02 Generators | COTE_MC_WGAN_GP | Additional dataset (mccase), interactions
# Purpose : Samples synthetic data from the trained COTE_MC_WGAN_GP generator:
#           rebuilds the one-hot column layout of the training data (needed for
#           the column names), loads the generator checkpoint, draws
#           5 x 58,093 rows (5 x training size), converts the one-hot output
#           back to categorical columns and de-standardises the continuous
#           columns (rounded to whole years).
# Inputs  : ./datasets/mccase_training_interactions.csv,
#           ./training_iterations/20260801_mccase_multi_gan_interactions/gen/gen_1_10_09_0_0_False
# Outputs : ./COTE_mccase_interactions_5x.csv
# Run on  : UT HPC via gan_generation_interactions_HPC_mccase.sh (run from the COTE/ folder).
# =============================================================================

# %% Rebuild the prepared training data (same steps as the trainer)
import torch
from torch.autograd.variable import Variable
from gan_scripts.generator2_v2 import Generator2
import pandas as pd
import numpy as np
from gan_scripts.undo_dummy import back_from_dummies

policy1 = pd.read_csv("./datasets/mccase_training_interactions.csv")
policy1['number_of_claims_artificial'] = policy1['number_of_claims_artificial'].astype('category')
policy1 = policy1.drop(policy1.columns[0],axis = 1)
policy1["gender"] = policy1["gender"].astype('category')
policy1["geoZone"] = policy1["geoZone"].astype('category')
policy1["vehicleClass"] = policy1["vehicleClass"].astype('category')
policy1["bonusMalus"] = policy1["bonusMalus"].astype('category')
policy1["ownerAge"] = policy1["ownerAge"].astype(float)
policy1["vehicleAge"] = policy1["vehicleAge"].astype(float)

policy_cat = pd.get_dummies(policy1.loc[:,["number_of_claims_artificial",
                                           "gender",
                                           "geoZone",
                                           "vehicleClass",
                                           "bonusMalus"
                                           ]],prefix_sep="__")
cont_vars = policy1[['ownerAge','vehicleAge']]

# Center and scale continuous variables
#MISTAKE MADE AT CENTERING OF VARIABLES
#cont_vars2 = (cont_vars - np.mean(cont_vars))/np.std(cont_vars)
# np.mean(cont_vars) aggregates all columns to singe value but we need mean for each column
#FIXED code:
cont_vars2 = (cont_vars - cont_vars.mean())/np.std(cont_vars,axis = 0)
pol_dat = pd.concat([cont_vars2.reset_index(drop=True), policy_cat], axis=1) 
# Split the data in to train, test, and validation sets (80,10,10)
np.random.seed(seed=123)
all_inds = np.arange(0,(pol_dat.shape[0]-1))
test_inds = np.random.choice(all_inds, size=np.floor(pol_dat.shape[0]*.15).astype('int'), replace=False, p=None)
second_inds = np.setdiff1d(all_inds, test_inds)
val_inds = np.random.choice(second_inds, size=np.floor(pol_dat.shape[0]*.15).astype('int'), replace=False, p=None)
third_inds = np.setdiff1d(all_inds, np.concatenate((val_inds,test_inds)))
#best_test_inds = np.random.choice(third_inds, size=np.floor(pol_dat.shape[0]*.15).astype('int'), replace=False, p=None)
train_inds = np.setdiff1d(all_inds, np.concatenate((val_inds,test_inds)))

test = pol_dat.iloc[test_inds]
val = pol_dat.iloc[val_inds]
best_test = pol_dat.iloc[val_inds] 
train = pol_dat.iloc[train_inds]

pol_dat = train

# Parses a comma-separated string such as '100,100' into a list of ints.
def parse_int_list(comma_separated_ints):
    if comma_separated_ints is None or comma_separated_ints == "":
        return []
    return [int(i) for i in comma_separated_ints.split(",")]
  

# %% Load the trained generator (architecture must match the training run)
generator = Generator2(
    noise_size = 61,
    output_size =  [1]*len(parse_int_list("0,1")) +  parse_int_list("4,2,7,7,7"),
    hidden_sizes = parse_int_list("100,100,100"),
    bn_decay = 0.9
)

generator.load_state_dict(torch.load("./training_iterations/20260801_mccase_multi_gan_interactions/gen/gen_1_10_09_0_0_False"))
generator.eval()

# %% Sample, decode one-hot columns and undo the standardisation
#Size of rows specified by hand
noise = Variable(torch.FloatTensor(58093*5, 61).normal_())
generated_data = generator(noise, training = False)

df1 = pd.DataFrame(generated_data.data.numpy())
df1.columns = list(pol_dat)


df2 = back_from_dummies(df1)
df2['number_of_claims_artificial'] = df2['number_of_claims_artificial'].astype('int')
df2

cont_vars_gen_normalized = df2[['ownerAge','vehicleAge']]
cont_vars_gen_original = np.round((cont_vars_gen_normalized)*np.std(cont_vars)+cont_vars.mean())
df2[['ownerAge','vehicleAge']] = cont_vars_gen_original
df2

# Save the synthetic sample
df2.to_csv("./COTE_mccase_interactions_5x.csv")
