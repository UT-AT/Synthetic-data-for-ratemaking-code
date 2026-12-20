# =============================================================================
# File    : gan_scripts/encoder.py
# Group   : 02 Generators | COTE_MC_WGAN_GP (multi-categorical WGAN-GP) | building block
# Purpose : Fully connected encoder used by autoencoder.py (see class docstring).
# =============================================================================

# Encoder

from __future__ import print_function

import torch.nn as nn
import torch.nn.functional as F

# Stack of linear layers mapping a data row to a code of size z_size (see docstring).
class Encoder(nn.Module):
    """
    Encodes a given batch of data.
    
    Init: 
      data_size: size of the dataset to be encoded
      z_size:    size of the z vector
      hidden_sizes: list of hidden sizes, if empty (default) then there will
                    be one layer with data_size in_features,
                    and z_size out_features
    
    Forward:
      inputs: batch of data
    
    Returns:
      Encoded data
    """
    def __init__(self, data_size, z_size, hidden_sizes=[112]):
        super(Encoder, self).__init__()

        hidden_activation = nn.ReLU()

        previous_layer_size = data_size

        layer_sizes = list(hidden_sizes) + [z_size]
        layers = []

        for layer_size in layer_sizes:
            layers.append(nn.Linear(previous_layer_size, layer_size))
            previous_layer_size = layer_size

        self.model = nn.Sequential(*layers)
        
    def forward(self, inputs):      
        return self.model(inputs)