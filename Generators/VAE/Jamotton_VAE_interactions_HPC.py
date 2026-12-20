# -*- coding: utf-8 -*-
# =============================================================================
# File    : Jamotton_VAE_interactions_HPC.py
# Group   : 02 Generators | VAE_JAMOTTON | Interactions case study (freMTPL2freq)
# Purpose : Variational autoencoder generator of Jamotton & Hainaut (2024),
#           adapted to this study's data (exposure fixed to 1, claim count as
#           a categorical variable). Continuous variables are quantile-normalised
#           and min-max scaled to [-1, 1], categorical variables one-hot encoded;
#           the VAE (15 latent dimensions, 75 epochs, batch 256) is trained and
#           5 x training size synthetic policies are decoded from N(0,1) draws
#           mapped through the quantile transform of the latent codes.
# Inputs  : ./InputData/fr_tpl2_policies_train_No_AE_interactions.csv
# Outputs : ./saved_model/*_weights_22.h5 (model weights),
#           ./GeneratedData/fake_data_interactions_5x.csv
# Run on  : UT HPC via Jamotton_VAE_interactions_HPC.sh (run from the VAE/ folder).
# =============================================================================
"""
Jamotton, C., & Hainaut, D. (2024). 
Variational AutoEncoder for synthetic insurance data. 
Intelligent Systems with Applications, 24, 200455.
"""

# %% libraries

import pandas as pd
import numpy as np
import tensorflow as tf
import time

from keras.layers import Layer, Dense, Input # , concatenate
from keras import backend as K
from keras.models import Model
from keras.losses import CategoricalCrossentropy
from sklearn.preprocessing import MinMaxScaler, QuantileTransformer
from collections import Counter
from tensorflow.keras.utils import plot_model

# %% import data

filepath = './InputData/'
filename = 'fr_tpl2_policies_train_No_AE_interactions'
filetype = '.csv'
data = pd.read_csv(filepath+filename+filetype, sep=",")
data = data.assign(exposure=1)

# print dataset overview
pd.set_option('display.max_columns', None)
print(data.head(5))

data.columns

# we add a column with the claim frequency
data = data.assign(Frequency=data['number_of_claims_artificial']/data["exposure"])

# select continuous and discrete variables (inputs to the VAE)
covariate_con = ['vehicle_age', 'driver_age', 'bonus_malus','density']
covariate_cat = ['vehicle_power', 'vehicle_brand', 'vehicle_gas', 'region',"area","number_of_claims_artificial"]

n_con = len(covariate_con)

covariates = covariate_con+covariate_cat

for nom in covariate_cat:
    data[nom] = data[nom].astype("category")

print(data.dtypes)

# split into input (X) and output/target (Y) variables
X = data[covariates]
Y = data['number_of_claims_artificial']

print(Counter(Y))

# %% preprocessing step (scaling and ohe)

# scale all numeric features using scikit-learn's MinMaxScaler() and QuantileTransformer()
if len(covariate_con) >= 1:
    data_con = X[covariate_con]
    scale_q = QuantileTransformer(random_state=0, output_distribution='normal')
    data_con = scale_q.fit_transform(data_con)
    scaler_mM = MinMaxScaler(feature_range=(-1, 1))
    data_con = scaler_mM.fit_transform(data_con)
    data_con = pd.DataFrame(data_con, columns=covariate_con)
    print(data_con)
else:
    data_con = pd.DataFrame()
data_con = data_con.astype(np.float32)

# one-hot encode categorical features
if len(covariate_cat) >= 1:
    # print the number of modalities in each nominal/ordinal variable
    for nom in covariate_cat:
        print(str(nom)+": "+str(data[nom].nunique())+" modalities")
    data[covariate_cat].describe()
    xoh = pd.get_dummies(data[covariate_cat], drop_first=False)
else:
    xoh = pd.DataFrame()

# preprocessed data
data_pre = pd.concat([data_con, xoh], axis=1)
data_pre.head(5)
data_pre.describe()

# %% model details

# stacked autoencoder
tf.compat.v1.reset_default_graph()
K.clear_session()

# input layer dimensions
input_dim = data_pre.shape[1]
print('Input and output layers dimension:', input_dim)

# encoder has 1 hidden layer with input_dim neurons
encoder_dim = [input_dim]
# encoder with multiple hidden layer e.g.,
# encoder_dim = [input_dim, 20, 10]

# Number of latent dimension parameters
# *if latent_dim=2, latent space is a plane
latent_space_dim = 15
print('Latent space dimension:', latent_space_dim)

# decoder has 1 hidden layer with input_dim/output_dim neurons
decoder_dim = [input_dim]
# decoder with multiple hidden layer e.g.,
# encoder_dim = [10, 20, input_dim]

# output layer dimensions
output_dim = input_dim

# set seed (numpy and tensorflow)
np.random.seed(2025)
tf.random.set_seed(2025)

# %% VAE encoder network

# input layer of the encoder
encoder_input = Input(shape=(input_dim,), name='encoder_input')

# activation encoding layer
encoder = Dense(encoder_dim[0], activation=tf.nn.selu,
                name='encoding_layer_0',
                kernel_initializer=tf.keras.initializers.lecun_normal())(encoder_input)
# in case of multiple hidden layer in encoder
for i in range(1, len(encoder_dim)):
    encoder = Dense(encoder_dim[i], activation=tf.nn.selu,
                    name='encoding_layer_'+str(i),
                    kernel_initializer=tf.keras.initializers.lecun_normal())(encoder)
# %% VAE latent layer

# build bottleneck/latent layer architecture
print('Laten space dimension:', latent_space_dim)

# parameters of the statistical distribution assumed to have produced the
# encoder_input, to generate a latent space point z
z_mean = Dense(latent_space_dim, name='z_mean', kernel_initializer='zeros')(encoder)
z_log_var = Dense(latent_space_dim, name='z_log_var', kernel_initializer=tf.keras.initializers.Constant(0.1))(encoder)

# Reparameterisation trick: z = mu + exp(log_var / 2) * eps, eps ~ N(0, I).
class Sampling(Layer):
    """
    Custom sampling layer. This sampling layer is the bottleneck layer of VAE.

    Parameters.
    ----------
    Layer : It sample random latent vectors z from the latent Gaussian distribution.
    It uses the output from two dense layers z_mean and z_log_var as
    input, and converts them into normal distribution before passing them to
    the decoder layer.
        mean = z_mu
        std  = exp(0.5 * z_log_var)

    Returns
    -------
    To make the gradient descent possible, we use a reparameterization trick:
        z_mean + std * epsilon

    """

    def call(self, args):
        z_mean, z_log_var = args
        # number of policies per batch
        batch = tf.shape(z_mean)[0]
        # dimension of the latent space
        dim = tf.shape(z_mean)[1]
        # generate eps ~ N(0,1)
        epsilon = tf.random.normal(shape=(batch, dim), mean=0, stddev=1.)
        # exp(0.5*log(sigma^(2))) = exp(log(sigma^(2*1/2))) = exp(log(sigma)) = sigma = std
        std = tf.math.exp(0.5 * z_log_var)
        # return z_mean + element-wise product
        return z_mean + std * epsilon


# encoder output, latent representation z
z = Sampling(name='z')([z_mean, z_log_var])

# latent features z, calculated from the learned distribution, complete the
# encoder part of the model
encoder_model = Model(inputs=encoder_input, outputs=[z_mean, z_log_var, z],
                      name="encoder_model")
# **outputs = [z_mean, z_log_var, z] helps to extract z_mean, z_log_var and z
# through Model() or model.predict()

# encoder architecture
encoder_model.summary()

# %% VAE decoder network

# check requirement for idx and idy
if not all(data_pre[data_pre.columns[0:n_con]].columns == covariate_con):
    print('The input data is reorganized to contain the continuous features in the first p_c columns!')
    # re-organise data
    for i in covariate_con:
        data_pre = data_pre[[i] + [c for c in data_pre.columns if c != i]]
data_pre.head()

# define continuous columns indices
idx = []
for i in range(0, n_con):
    idx.append(i)
data_pre[data_pre.columns[idx]]

# define the number of modalities in each discrete variable
modalities = []
for col in covariate_cat:
    modalities.append(len(np.unique(data[col].values)))
print(modalities)

# create a layer which holds the input z
decoder_input = Input(shape=(latent_space_dim,), name='decoder_input')

# In case of multiple hidden layer in the decoder network
if len(decoder_dim) > 1:
    # we apply reverse operation to the initial stack of convolution layers
    decoder = Dense(decoder_dim[0], activation=tf.nn.selu,
                    name='decoding_layer_0',
                    kernel_initializer=tf.keras.initializers.lecun_normal())(decoder_input)
    for i in range(1, len(decoder_dim)-1):
        decoder = Dense(decoder_dim[i], activation=tf.nn.selu,
                        name='decoding_layer_'+str(i),
                        kernel_initializer=tf.keras.initializers.lecun_normal())(decoder)
    decoder_output = Dense(decoder_dim[len(decoder_dim)-1],
                           activation=tf.nn.selu,  # softmax
                           name='decoding_layer_'+str(i+1),
                           kernel_initializer=tf.keras.initializers.lecun_normal())(decoder)
    # numeric variables
    x1 = tf.slice(decoder_output, [0,0],[-1, len(idx)])
    x1 = Dense(len(idx), activation=tf.keras.activations.tanh,
               name='decoding_layer_numeric',
               kernel_initializer=tf.keras.initializers.glorot_uniform())(x1)
    
    # # all ohe discrete variables passed through a single softmax activation
    # x2 = tf.slice(decoder_output, [0,len(idx)],[-1, output_dim-len(idx)])
    # x2 = Dense(output_dim-len(idx), activation=tf.keras.activations.softmax,
    #             name='decoding_layer_discrete')(x2)
    
    # discrete variables passed through softmax activation functions by sub-group
    j=0
    x1 = [x1] # numeric variables
    for i in range(0,len(modalities)):
        x2 = tf.slice(decoder_output, [0,len(idx)+j],[-1, modalities[i]])
        x2 = Dense(modalities[i], activation=tf.keras.activations.softmax,
                    name='decoding_layer_'+covariate_cat[i],
                    kernel_initializer=tf.keras.initializers.glorot_normal())(x2)
        j=sum(modalities[0:i+1])
        x1.append(x2)

# In case of a single hidden layer in the decoder network
if len(decoder_dim) == 1:
    decoder_output = Dense(decoder_dim[0],
                            activation=tf.keras.activations.selu,
                            name='decoding_layer_0',
                            kernel_initializer=tf.keras.initializers.lecun_normal())(decoder_input)
    x1 = tf.slice(decoder_output, [0,0],[-1, len(idx)])
    x1 = Dense(len(idx), activation=tf.keras.activations.tanh,
               name='decoding_layer_numeric',
               kernel_initializer=tf.keras.initializers.glorot_uniform())(x1)
    # # all ohe discrete variables passed through a single softmax activation
    # x2 = tf.slice(decoder_output, [0,len(idx)],[-1, output_dim-len(idx)])
    # x2 = Dense(output_dim-len(idx), activation=tf.keras.activations.softmax,
    #             name='decoding_layer_discrete')(x2)
    
    # discrete variables passed through softmax activation functions by sub-group
    j=0
    x1 = [x1] # numeric variables
    for i in range(0,len(modalities)):
        x2 = tf.slice(decoder_output, [0,len(idx)+j],[-1, modalities[i]])
        x2 = Dense(modalities[i], activation=tf.keras.activations.softmax,
                    name='decoding_layer_'+covariate_cat[i],
                    kernel_initializer=tf.keras.initializers.glorot_normal())(x2)
        j=sum(modalities[0:i+1])
        x1.append(x2)

# tf.slice(decoder_output, [0,0],[-1, 3])
# [0][0]
# [0] starting at row 0
# [0] starting at column 0
# [-1][3]
# [-1] values of all row
# [3] values of 3 columns

# create the decoder model that links the input and output of the decoder.
decoder_model = Model(inputs=decoder_input, outputs=x1,
                      name='decoder_model')
decoder_model.summary()

# we apply the decoder model to the sample from the latent distribution 'z' to
# recover the reconstructed x: x > e(x)= z > d(z) = x^
z_decoded = decoder_model(z)


# %% VAE loss function

# loss function works with eagerly execution enabled
if tf.executing_eagerly() is True:
    print('Eagerly execution enabled')

# indices of the modalities columns per categorical variable
ii = []
ind = 0
for i in range(0, len(modalities)):
    ind = np.linspace(start=ind, stop=ind+modalities[i]-1,
                      num=modalities[i], dtype=int)
    ii.append(ind)
    # print(data_pre[data_pre.columns[ii[i]]])
    # tf.gather(data_pre, indices=ii[i], axis=1)
    
    # starting indice for the next multiclass variable
    ind = ind[len(ind)-1]+1
jj = [y+len(idx) for y in ii]

# set the boundaries of each continuous variable
min_x = []
max_x = []
for col in covariate_con:
    min_x.append(min(data_pre[col]))
    max_x.append(max(data_pre[col]))

# to deal with imbalanced categorical variables (gives bad results see mse_bce_weighted)
weight = []
nr = data.shape[0]
for col in covariate_cat:
    val = np.array(list(Counter(data[col]).values()))
    ww = (nr-val)/nr
    weight.append(ww/(len(ww)-1))


# Adds the VAE loss (reconstruction of continuous and categorical parts + KL term)
# to the model; see the docstring and vae_loss() for the available loss types.
class CustomVariationalLayer(Layer):
    """
    Custom layer to set up the loss.

    tf.reduce_sum() is used to sum over the latent dimensions.
    tf.reduce_mean() is used to average over the batches.

    """
    @tf.function
    def vae_loss(self, mu, log_var, x, x_hat, wgt, std, loss_type, ii, idx, min_x, max_x, weights):
        
        # reconstructed numeric variables
        x_hat_num = x_hat[0]
        ## with x_hat[0] = numeric values
        ## with x_hat[1] = zone
        ## with x_hat[2] = class ...
        
        # initialise cross-entropy and mean square error
        bce = 0.
        mse = 0.
        
        if loss_type == 'mse_bce': # gave the best results
            
            # mean-squared for continuous columns
            # mse = tf.reduce_sum(tf.square(tf.gather(x, indices=idx, axis=1) - x_hat_num), axis=1) # reduce sum by variables
            for i in range(0,len(idx)):
                x_real = tf.gather(x, indices=idx[i], axis=1)
                x_rec = tf.gather(x_hat_num, indices=idx[i], axis=1)
                # make sure the reconstructed values are whithin the bounds
                x_rec = tf.clip_by_value(x_rec, min_x[i], max_x[i])
                mse += tf.reduce_sum(tf.square(x_real - x_rec)) # /tf.gather(std, indices=idx[i])
            MSE = mse
            
            # categorical cross-entropy for categorical columns
            cce = CategoricalCrossentropy()
            for i in range(0,len(ii)):
                x_real = tf.gather(x, indices=jj[i], axis=1)
                x_rec = x_hat[i+1]
                bce += tf.reduce_sum(cce(x_real, x_rec))
            BCE = bce
            
            reconstruction_loss = tf.reduce_sum(MSE + 2*BCE)

        # if loss_type == ... (see deleted versions)

        # KL divergence
        kl_loss = - 0.5 * (tf.reduce_sum(1 + log_var - tf.square(mu) - tf.math.exp(log_var), axis=1))
        beta = 1

        # ELBO = reconstruction loss + KL divergence
        ELBO = tf.reduce_mean(reconstruction_loss + beta*kl_loss)
        return ELBO, reconstruction_loss, kl_loss, MSE, BCE

    def call(self, inputs):
        # must add as inputs z_mean and z_log_var otherwise model.fit won't work with eager execution enabled
        mu = inputs[0]
        log_var = inputs[1]
        # encoder input (initial data) = x
        x = inputs[2]
        # decoder output (initial data reconstruction) = z_decoded = x^
        x_hat = inputs[3]
        # covariance matrix X
        wgt = np.array(inputs[4])
        # standard error X
        std = inputs[5]
        loss_type = inputs[6]
        ii = inputs[7]
        idx = inputs[8]
        min_x = inputs[9]
        max_x = inputs[10]
        weights = inputs[11]

        loss, reconstruction_loss, kl_loss, MSE, BCE = self.vae_loss(mu, log_var, x, x_hat, wgt, std, loss_type, ii, idx, min_x, max_x, weights)
        self.add_loss(loss, inputs=inputs)
        self.add_metric(loss, name='total_loss', aggregation='mean')
        self.add_metric(MSE, name='mean_squared_error', aggregation='mean')
        self.add_metric(BCE, name='cross_entropy', aggregation='mean')
        self.add_metric(reconstruction_loss, name='reconstruction_loss', aggregation='mean')
        self.add_metric(kl_loss, name='Kullback_Leibler_loss', aggregation='mean')
        
        return inputs[2]  # Not used
    
# We apply our custom loss layer to the input data x and the encoded-decoded
# output x^ (i.e., the decoded latent distribution sample)

# covariance matrix
cov_matrix = pd.DataFrame(np.cov(data_pre.astype(np.float32), rowvar=False),
                          columns=data_pre.columns,
                          index=data_pre.columns)
# standard deviations
std_x = np.std(data_pre, axis=0).values

y = CustomVariationalLayer(name='custom_loss_layer')([z_mean, z_log_var,
                                                      encoder_input, z_decoded,
                                                      cov_matrix, std_x,
                                                      'mse_bce',
                                                      ii, idx,
                                                      min_x, max_x,
                                                      weight])

# *rmq* any variables/values used inside the CustomVariationalLayer must be
# given as input (len(ii) could have been replaced by len(covariate_cat) in 
# the loop for categorical columns but produces an error).

# %% VAE model

tf.executing_eagerly()
tf.config.run_functions_eagerly(True)

# VAE model architecture
vae = Model(encoder_input, y)
vae.summary()

#plot_model(vae, show_shapes=True, show_layer_names=True, rankdir='TB',
#           expand_nested=True, dpi=50)

weightpath = "./saved_model/"
# %% VAE training

# model number
no = str(22)

# we don't specify an external loss at compile time
vae.compile(optimizer="rmsprop", loss=None, run_eagerly=True)
vae.summary()

# fit model
start = time.time()
hist = vae.fit(x=data_pre.astype(np.float32), y=None, shuffle=True, epochs=75, batch_size=256)
end = time.time()
print(round((end - start)/60))

# # save weights of model number no
encoder_model.save_weights(weightpath+'encoder_model_weights_'+no+'.h5')
decoder_model.save_weights(weightpath+'decoder_model_weights_'+no+'.h5')
vae.save_weights(weightpath+'vae_model_weights_'+no+'.h5')

# # load weights of model number no
# encoder_model.load_weights(weightpath+'encoder_model_weights_'+no+'.h5')
# decoder_model.load_weights(weightpath+'decoder_model_weights_'+no+'.h5')
# vae.load_weights(weightpath+'vae_model_weights_'+no+'.h5')

# # evaluate the model
# scores = vae.evaluate(data_pre)

# %% VAE latent space

# extract latent features
latent_x_mean, latent_x_log_var, latent_features = encoder_model.predict(data_pre.astype(np.float32))
latent_features = pd.DataFrame(latent_features)

# # export latent features
# latent_features.to_csv(filepath+'latent_features.csv')
# pd.DataFrame(latent_x_mean).to_csv(filepath+'latent_x_mean.csv')
# pd.DataFrame(latent_x_log_var).to_csv(filepath+'latent_x_log_var.csv')

# # import latent_features (and their means and log var)
# latent_features = pd.read_csv(filepath+'latent_features.csv')
# latent_x_mean = pd.read_csv(filepath+'latent_x_mean.csv').to_numpy()
# latent_x_log_var = pd.read_csv(filepath+'latent_x_log_var.csv').to_numpy()

# %% synthetic policies generation qt(z)

# some of the latent codes have multiple modes
# normalize the latent codes
qt = QuantileTransformer(random_state=0, output_distribution='normal')
z_N01 = pd.DataFrame(qt.fit_transform(latent_features), columns=latent_features.columns)

generator_model = decoder_model

# number of policies to generate
nbr_policies = X.shape[0]*5

# sample latent_space_dim from independent N(0,1)
policy_i = pd.DataFrame(tf.random.normal(shape=[nbr_policies, latent_space_dim],
                                          mean=np.zeros(latent_space_dim),
                                          stddev=np.full(latent_space_dim, 1)),
                        columns=latent_features.columns)

# inverse scaler
policy_i = pd.DataFrame(qt.inverse_transform(policy_i),columns=z_N01.columns)

# synthetic tabular data
generated_policies = pd.DataFrame(np.concatenate(generator_model.predict(policy_i),axis=1), columns=data_pre.columns)
generated_policies.head()

# inverse MinMaxScaler and quantileTransformer for numeric variables
generated_policies[covariate_con] = scaler_mM.inverse_transform(generated_policies[covariate_con])
generated_policies[covariate_con] = scale_q.inverse_transform(generated_policies[covariate_con])

# round discrete variables (OwnersAge, VehiculeAge but NOT Duration)
discrete_var = ['vehicle_age', 'driver_age', 'bonus_malus','density']
for i in discrete_var:
    generated_policies[i] = np.round(generated_policies[i].values)
generated_policies.head(20)

# reverse one-hot-encoding
# ** only works with drop_first=False
# Converts the one-hot columns of each categorical variable back to the level
# with the largest output (column-name suffix after the last '_').
def reverse_ohe(df):
    new_df = df.copy()
    for cat in covariate_cat:
        sub_df = df.loc[:, df.columns.str.startswith(cat)]
        arg_max = np.argmax(np.array(sub_df), axis=1)
        mod = []
        for c in sub_df.columns:
            mod.append(str(c.split('_')[len(c.split('_'))-1]))
        new_col = []
        for i in new_df.index:
            new_col.append(mod[arg_max[i]])
        new_df.insert(0, cat, new_col, True)
    return new_df[covariate_cat+covariate_con]


filepath = './GeneratedData/'
# reverse one-hot-encoding
fake_data = reverse_ohe(generated_policies)
fake_data.head()

# # export fake policies
fake_data.to_csv(filepath+'fake_data_interactions_5x.csv')

# # import fake policies
# fake_data = pd.read_csv(filepath+'fake_data.csv')