# =============================================================================
# File    : gan_scripts/multioutput.py
# Group   : 02 Generators | COTE_MC_WGAN_GP (multi-categorical WGAN-GP) | building block
# Purpose : Multi-categorical output layer of the generator, extended with identity
#           heads for continuous variables (see docstring below).
# =============================================================================

"""
This script is very similar to the scrip at
https://github.com/rcamino/multi-categorical-gans/tree/master/multi_categorical_gans/methods/general

My changes are on lines 23-26 to allow for a continous variable
"""

from __future__ import print_function

import torch
import torch.nn as nn
import torch.nn.functional as F
from torch.distributions.one_hot_categorical import OneHotCategorical


# One linear head per variable: identity activation for continuous variables
# (size 1), categorical activation for multi-level variables.
class MultiCategorical(nn.Module):

    def __init__(self, input_size, variable_sizes):
        super(MultiCategorical, self).__init__()
        self.output_layers = nn.ModuleList()
        self.output_activations = nn.ModuleList()

        for i, variable_size in enumerate(variable_sizes):
            if variable_size == 1:
                self.output_layers.append(nn.Linear(input_size, variable_size))
                self.output_activations.append(nn.LeakyReLU(negative_slope=1))
            else: 
                self.output_layers.append(nn.Linear(input_size, variable_size))
                self.output_activations.append(CategoricalActivation())

    def forward(self, inputs, training=True, temperature=None, concat=True):
        outputs = []
        for output_layer, output_activation in zip(self.output_layers, self.output_activations):
            logits = output_layer(inputs)
            if type(output_activation) == torch.nn.modules.activation.LeakyReLU:
                output = output_activation(logits)
            else:
                output = output_activation(logits, training=training, temperature=temperature)
            outputs.append(output)

        if concat:
            return torch.cat(outputs, dim=1)
        else:
            return outputs


# Gumbel-softmax if a temperature is given, softmax while training, and a
# one-hot sample in evaluation mode.
class CategoricalActivation(nn.Module):

    def __init__(self):
        super(CategoricalActivation, self).__init__()

    def forward(self, logits, training=True, temperature=None):
        # gumbel-softmax (training and evaluation)
        if temperature is not None:
            return F.gumbel_softmax(logits, hard=not training, tau=temperature)
        # softmax training
        elif training:
            return F.softmax(logits, dim=1)
        # softmax evaluation
        else:
            return OneHotCategorical(logits=logits).sample()