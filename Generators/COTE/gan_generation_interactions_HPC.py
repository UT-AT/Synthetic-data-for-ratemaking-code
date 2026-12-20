# =============================================================================
# File    : gan_generation_interactions_HPC.py
# Group   : 02 Generators | COTE_MC_WGAN_GP | interactions
# Purpose : Samples synthetic data from the trained COTE_MC_WGAN_GP generator:
#           rebuilds the one-hot column layout of the training data (needed for
#           the column names), loads the generator checkpoint, draws
#           5 x training size, converts the one-hot output
#           back to categorical columns and de-standardises the continuous
#           columns (rounded to whole years).
# Inputs  : ./datasets/fr_tpl2_policies_train_No_AE_interactions.csv",
#           ./training_iterations/20250116_multi_gan_interactions/gen/gen_1_10_09_0_0_False
# Outputs : ./COTE_interactions_5x.csv
# Run on  : UT HPC via gan_generation_linear_HPC.sh (run from the COTE/ folder).
# =============================================================================

# %% Rebuild the prepared training data (same steps as the trainer)
import torch
from torch.autograd.variable import Variable
from gan_scripts.generator2_v2 import Generator2
import pandas as pd
import numpy as np
from gan_scripts.undo_dummy import back_from_dummies

def parse_int_list(comma_separated_ints):
    # Same helper as in the trainer: '100,100' -> [100, 100]
    if comma_separated_ints is None or comma_separated_ints == "":
        return []
    return [int(i) for i in comma_separated_ints.split(",")]

# %% 1. Training layout (identical to the trainer's data preparation) ------------------
policy1 = pd.read_csv("./datasets/fr_tpl2_policies_train_No_AE_interactions.csv")
policy1['number_of_claims_artificial'] = policy1['number_of_claims_artificial'].astype('category')
policy1['vehicle_power'] = policy1['vehicle_power'].astype('category')
policy_cat = pd.get_dummies(policy1.loc[:, ["number_of_claims_artificial",
                                            "vehicle_power",
                                            "vehicle_brand",
                                            "vehicle_gas",
                                            "area",
                                            "region"]], prefix_sep="__")
cont_vars = policy1[['vehicle_age', 'driver_age', "bonus_malus", "density"]]
cont_vars2 = (cont_vars - cont_vars.mean()) / np.std(cont_vars)
pol_dat = pd.concat([cont_vars2.reset_index(drop=True), policy_cat], axis=1)
# same split as the trainer; only the column names of the training part are used here
np.random.seed(seed=123)
all_inds = np.arange(0, (pol_dat.shape[0] - 1))
test_inds = np.random.choice(all_inds, size=np.floor(pol_dat.shape[0] * .15).astype('int'), replace=False, p=None)
second_inds = np.setdiff1d(all_inds, test_inds)
val_inds = np.random.choice(second_inds, size=np.floor(pol_dat.shape[0] * .15).astype('int'), replace=False, p=None)
train_inds = np.setdiff1d(all_inds, np.concatenate((val_inds, test_inds)))
pol_dat = pol_dat.iloc[train_inds]

# %% 2. Generator of the original training run ---------------------------------------------
var_locs = "0,1,2,3"
variable_sizes = "5,12,11,2,6,22"
z_size = 61
generator = Generator2(
    noise_size=z_size,
    output_size=[1] * len(parse_int_list(var_locs)) + parse_int_list(variable_sizes),
    hidden_sizes=parse_int_list("100,100,100"),
    bn_decay=0.9
)
generator.load_state_dict(torch.load("./training_iterations/20250116_multi_gan_interactions/gen/gen_1_10_09_0_0_False"))
generator.eval()
assert pol_dat.shape[1] == 4 + sum(parse_int_list(variable_sizes)), \
    "one-hot layout does not match the generator output (" + str(pol_dat.shape[1]) + " columns)"

# %% 3. Sample 5 x training size, decode and save ------------------------------------------------
np.random.seed(18022024)
torch.manual_seed(18022024)
n_rows = 5 * policy1.shape[0]
with torch.no_grad():
    noise = Variable(torch.FloatTensor(n_rows, z_size).normal_())
    generated_data = generator(noise, training=False)

df1 = pd.DataFrame(generated_data.data.numpy())
df1.columns = list(pol_dat)
df2 = back_from_dummies(df1)
df2['number_of_claims_artificial'] = df2['number_of_claims_artificial'].astype('int')

num_cols = ['vehicle_age', 'driver_age', 'bonus_malus', 'density']
df2[num_cols] = np.round(df2[num_cols] * np.std(cont_vars) + cont_vars.mean())

# Save the synthetic sample
df2.to_csv("./COTE_interactions_5x.csv")
