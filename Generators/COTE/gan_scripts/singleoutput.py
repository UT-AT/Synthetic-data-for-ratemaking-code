# =============================================================================
# File    : gan_scripts/singleoutput.py
# Group   : 02 Generators | COTE_MC_WGAN_GP (multi-categorical WGAN-GP) | building block
# Purpose : Single linear output layer (copy of rcamino/multi-categorical-gans).
# =============================================================================

"""
This script is an exact copy from
https://github.com/rcamino/multi-categorical-gans/tree/master/multi_categorical_gans/methods/general
"""

from __future__ import print_function

import torch.nn as nn

# Single linear output (optionally followed by an activation).
class SingleOutput(nn.Module):

    def __init__(self, previous_layer_size, output_size, activation=None):
        super(SingleOutput, self).__init__()
        if activation is None:
            self.model = nn.Linear(previous_layer_size, output_size)
        else:
            self.model = nn.Sequential(nn.Linear(previous_layer_size, output_size), activation)

    def forward(self, hidden, training=False, temperature=None):
        return self.model(hidden)