# =============================================================================
# File    : gan_scripts/auto_loader.py
# Group   : 02 Generators | COTE_MC_WGAN_GP (multi-categorical WGAN-GP) | building block
# Purpose : PyTorch Dataset over the prepared (one-hot encoded) policy data,
#           returning the dummy-coded part and the continuous columns separately.
# =============================================================================

# Save a module init file that contains a custom function that we'll use
# to verify that import works.

from __future__ import print_function

from torch.utils.data import Dataset
import pandas as pd
import numpy as np
import torch


# Dataset wrapper: `cont_locs` are the column positions of the continuous
# variables; `small_test` optionally limits the length (for quick tests).
class PolicyDataset(Dataset):
    def __init__(self, data, cont_locs, small_test = None):
      self.policy = data.drop(data.columns[cont_locs], axis=1, inplace = False)
      self.cont = data.iloc[:,cont_locs]
      self.small_test = small_test
      self.cont_locs = cont_locs

    # Returns [dummy-coded columns, continuous columns] of one row as float tensors
    def __getitem__(self,index):
      if len(self.cont_locs) > 0:
          return [torch.from_numpy(self.policy.iloc[index].values).float(),
                  torch.from_numpy(self.cont.iloc[index].values).float()]
      else:
          return [torch.from_numpy(self.policy.iloc[index].values).float(),
                  0]
    def __len__(self):
      if self.small_test is not None:
          return self.small_test
      return len(self.policy.index)
    
    # Column means / standard deviations of both parts (as tensors)
    def getDatasetMeans(self):
      return [(torch.from_numpy(self.policy.mean(axis=0).values)).float(),(torch.from_numpy(self.cont.mean(axis=0).values)).float()]
      
    def getDatasetSDs(self):
      return [(torch.from_numpy(self.policy.std(axis=0).values)).float(),(torch.from_numpy(self.cont.std(axis=0).values)).float()]
