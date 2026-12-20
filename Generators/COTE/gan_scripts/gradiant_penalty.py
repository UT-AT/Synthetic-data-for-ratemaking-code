# =============================================================================
# File    : gan_scripts/gradiant_penalty.py
# Group   : 02 Generators | COTE_MC_WGAN_GP (multi-categorical WGAN-GP) | building block
# Purpose : WGAN-GP gradient penalty (copy of rcamino/multi-categorical-gans).
# =============================================================================

"""
This script is an exact copy of the script found at
https://github.com/rcamino/multi-categorical-gans/tree/master/multi_categorical_gans/methods/general
"""

from __future__ import print_function

import torch

from torch.autograd.variable import Variable

# Penalty * E[(||grad D(x_hat)||_2 - 1)^2] at random interpolates x_hat between
# real and fake batches (Gulrajani et al. 2017).
def calculate_gradient_penalty(discriminator, penalty, real_data, fake_data):
    real_data = real_data.data
    fake_data = fake_data.data

    alpha = torch.rand(len(real_data), 1)
    alpha = alpha.expand(real_data.size())

    interpolates = alpha * real_data + ((1 - alpha) * fake_data)
    interpolates = Variable(interpolates, requires_grad=True)
    discriminator_interpolates = discriminator(interpolates)

    gradients = torch.autograd.grad(outputs=discriminator_interpolates,
                                    inputs=interpolates,
                                    grad_outputs= torch.ones_like(discriminator_interpolates),
                                    create_graph=True, retain_graph=True, only_inputs=True)[0]

    return ((gradients.norm(2, dim=1) - 1) ** 2).mean() * penalty