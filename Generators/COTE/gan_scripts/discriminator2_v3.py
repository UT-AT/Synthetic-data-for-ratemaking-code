# =============================================================================
# File    : gan_scripts/discriminator2_v3.py
# Group   : 02 Generators | COTE_MC_WGAN_GP (multi-categorical WGAN-GP) | building block
# Purpose : Critic (discriminator) of the COTE_MC_WGAN_GP generator. Besides the
#           usual fully connected LeakyReLU layers it supports "minibatch_xxxy":
#           the (ridge-stabilised) least-squares coefficients of the claim count
#           on the covariates are computed for every batch and appended to each
#           row, so the critic can compare real and fake batches also through
#           their regression structure. Column layout is specific to
#           freMTPL2freq: design ~ vehicle_age + driver_age + vehicle_power +
#           vehicle_brand + vehicle_gas + region + density + bonus_malus.
# Used by : gan_trainer_multi_HPC.py and gan_trainer_multi_interactions_HPC.py
# =============================================================================

"""
This script is very similar to the scrip at
https://github.com/rcamino/multi-categorical-gans/tree/master/multi_categorical_gans/methods/general
I changed it so that you can choose the options you want, e.g. critic or not critic

Also the minibatch_xxxy is completly new
"""

from __future__ import print_function

import torch.nn as nn
import torch
import numpy as np
import pandas as pd
from gan_scripts.undo_dummy import back_from_dummies
from patsy import dmatrices

# Critic network; with mini_batch=True the input is widened by add_rows regression features.
class Discriminator2(nn.Module):

    def __init__(self,
                 input_size,                # Number of columns in data
                 hidden_sizes= (256, 128),   # Size of hidden layers for discriminator
                 bn_decay=0.01,             # Batch norm decay parameter
                 critic=False,              # If false then sigmoid output, if true linear ourput
                 leaky_param = 0.2,         # parameter for leakyRelu
                 mini_batch = True,
                 add_rows = 56 # Is there minibach averaging? 
                 ):
        super(Discriminator2, self).__init__()

        hidden_activation = nn.LeakyReLU(leaky_param)
        
        if mini_batch:
            previous_layer_size = input_size + add_rows
        else:
            previous_layer_size = input_size
        
        layers = []

        for layer_number, layer_size in enumerate(hidden_sizes):
            layers.append(nn.Linear(previous_layer_size, layer_size))
            if layer_number > 0 and bn_decay > 0:
                layers.append(nn.BatchNorm1d(layer_size, momentum=(1 - bn_decay)))
            layers.append(hidden_activation)
            previous_layer_size = layer_size

        layers.append(nn.Linear(previous_layer_size, 1))

        # the critic has a linear output
        if not critic:
            layers.append(nn.Sigmoid())
        self.mini_batch = mini_batch
        self.model = nn.Sequential(*layers)
        self.add_rows = add_rows
        
    # Appends the batch's regression coefficients (X'X + 1e-4 I)^-1 X'y, padded with
    # tiny noise to length add_rows, to every row of the batch.
    def minibatch_xxxy(self,inputs):    
        def xpxixpy(X,y,size):
            xpp = np.dot(np.linalg.inv(np.dot(X.T,X)+ np.diag(np.repeat(.0001,X.shape[1]))), np.dot(X.T,y))
            xpp = np.append(np.squeeze(xpp).astype(dtype = 'float32'),np.random.normal(0,.0000001,size - len(xpp)))
            return torch.FloatTensor(xpp)
            
        # Batch tensor -> data frame (the triple-quoted block below is disabled old code)
        df1 = pd.DataFrame(inputs.data.numpy())
        """
        df1.columns = ['CarAge', 'DriverAge', 'ClaimNb_0', 'ClaimNb_1', 'ClaimNb_2', 'ClaimNb_3', 'ClaimNb_4',
                        'Power_d', 'Power_e', 'Power_f', 'Power_g', 'Power_h', 'Power_i', 'Power_j', 'Power_k',
                         'Power_l', 'Power_m', 'Power_n', 'Power_o', 'Brand_Fiat', 'Brand_Japanese (except Nissan) or Korean',
                          'Brand_Mercedes, Chrysler or BMW', 'Brand_Opel, General Motors or Ford', 'Brand_Renault, Nissan or Citroen',
                           'Brand_Volkswagen, Audi, Skoda or Seat', 'Brand_other', 'Gas_Diesel', 'Gas_Regular', 'Region_R11',
                            'Region_R23', 'Region_R24', 'Region_R25', 'Region_R31', 'Region_R52', 'Region_R53', 'Region_R54', 'Region_R72',
                             'Region_R74', 'ExposureCat_1', 'ExposureCat_2', 'ExposureCat_3', 'ExposureCat_4', 'ExposureCat_5', 'ExposureCat_6',
                             'ExposureCat_7', 'ExposureCat_8', 'ExposureCat_9', 'ExposureCat_10', 'ExposureCat_11', 'ExposureCat_12', 'DensityCat_1',
                              'DensityCat_2', 'DensityCat_3', 'DensityCat_4', 'DensityCat_5']
        df2 = back_from_dummies(df1)
        df2['ClaimNb'] = df2['ClaimNb'].astype('int')
        y, X = dmatrices('ClaimNb ~ CarAge + DriverAge + Power + Brand + Gas + Region + DensityCat',
                         data=df2,
                         return_type='dataframe')
        """
        
        # Name the one-hot columns '<variable>__<level>' so they can be un-dummied
        df1.columns = ['vehicle_age', 'driver_age', 'bonus_malus', 'density',
       'number_of_claims_artificial__0', 'number_of_claims_artificial__1',
       'number_of_claims_artificial__2', 'number_of_claims_artificial__3',
       'number_of_claims_artificial__4', 'vehicle_power__4',
       'vehicle_power__5', 'vehicle_power__6', 'vehicle_power__7',
       'vehicle_power__8', 'vehicle_power__9', 'vehicle_power__10',
       'vehicle_power__11', 'vehicle_power__12', 'vehicle_power__13',
       'vehicle_power__14', 'vehicle_power__15', 'vehicle_brand__B1',
       'vehicle_brand__B10', 'vehicle_brand__B11', 'vehicle_brand__B12',
       'vehicle_brand__B13', 'vehicle_brand__B14', 'vehicle_brand__B2',
       'vehicle_brand__B3', 'vehicle_brand__B4', 'vehicle_brand__B5',
       'vehicle_brand__B6', 'vehicle_gas__Diesel', 'vehicle_gas__Regular',
       'region__R11', 'region__R21', 'region__R22', 'region__R23',
       'region__R24', 'region__R25', 'region__R26', 'region__R31',
       'region__R41', 'region__R42', 'region__R43', 'region__R52',
       'region__R53', 'region__R54', 'region__R72', 'region__R73',
       'region__R74', 'region__R82', 'region__R83', 'region__R91',
       'region__R93', 'region__R94']
        # Back to one column per variable and build the regression design matrix
        df2 = back_from_dummies(df1)
        df2['number_of_claims_artificial'] = df2['number_of_claims_artificial'].astype('int')
        y, X = dmatrices('number_of_claims_artificial ~ vehicle_age + driver_age + vehicle_power + vehicle_brand + vehicle_gas + region + density + bonus_malus',
                             data=df2,
                             return_type='dataframe')
        df2['Exposure'] = 1

        # Avoid a degenerate all-zero response in the batch
        if (np.sum(y) == 0).bool():
            y[:1] = 1
        return torch.cat((inputs, xpxixpy(X,y,self.add_rows).repeat(len(inputs),1)), 1)
    
    # Alternative MedGAN minibatch averaging (not used: forward() calls minibatch_xxxy)
    def minibatch_averaging(self, inputs):
        """
        This method is explained in the MedGAN paper.
        """
        mean_per_feature = torch.mean(inputs, 0)
        mean_per_feature_repeated = mean_per_feature.repeat(len(inputs), 1)
        return torch.cat((inputs, mean_per_feature_repeated), 1)

    
    # Critic score per row (linear output when critic=True)
    def forward(self, inputs):
        if self.mini_batch:
           inputs = self.minibatch_xxxy(inputs)
            #inputs = self.minibatch_averaging(inputs)
        return self.model(inputs).view(-1)

                        
       
            
    
    
