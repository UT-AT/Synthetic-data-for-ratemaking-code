#!/bin/bash
# =============================================================================
# File    : gan_trainer_multi_interactions_HPC.sh
# Group   : 02 Generators | Interactions case study | Slurm job script
# Purpose : Runs gan_trainer_multi_interactions_HPC.py with Python 3.9.9 in its virtual environment
#           on the UT HPC cluster (partition amd, 24:00:00, 10 CPUs, 60G memory).
#           Arguments of the training run of 16.01.2025 (training_iterations/
#           20250116_*), which includes the area column like COTE_interactions_5x.csv;
#           the commented python line is the earlier call without area (data_size 56).
#           All GAN hyper-parameters are passed as command-line options below.
# Usage   : sbatch gan_trainer_multi_interactions_HPC.sh   (absolute HPC paths; adjust before use)
# =============================================================================
#SBATCH --job-name="COTE_INT_TRAIN_HPC"
#SBATCH --mail-user=artur.tuttar@ut.ee
#SBATCH --mail-type=all
#SBATCH --partition=amd
#SBATCH -t 24:00:00
#SBATCH --cpus-per-task=10
#SBATCH --mem=60G

cd /gpfs/helios/home/atuttar/ActuarialDataGeneration/COTE

module load any/python/3.9.9

source /gpfs/helios/home/atuttar/COTE/bin/activate

#python gan_trainer_multi_HPC.py --num_epochs 500 --batch_size 500 --disc_epochs 2 --gen_epochs 1 --z_size 55 --data_size 56 --disc_bn_decay 0 --disc_leaky_param 0.2 --mini_batch 1 --critic 'True' --gen_bn_decay 0.9 --gen_l2_regularization 0 --disc_l2_regularization 0 --gen_learning_rate 0.001 --disc_learning_rate 0.001 --loss_penalty 10 --var_locs 0,1,2,3 --variable_sizes 5,12,11,2,22 --generator_hidden_sizes 100,100,100 --discriminator_hidden_sizes 100 --auto_encoder_loc './saved_parameters/autoencoder_190220' --disc_save_loc './training_iterations/20250115_multi_gan_linear/disc/disc_1_10_09_0_0_False' --gen_save_loc './training_iterations/20250115_multi_gan_linear/gen/gen_1_10_09_0_0_False' --disc_optim_save_loc './training_iterations/20250115_multi_gan_linear/disc_optim/disc_optim_1_10_09_0_0_False' --gen_optim_save_loc './training_iterations/20250115_multi_gan_linear/disc_optim/dis_optim_1_10_09_0_0_False' --save_bool 'True' --fig_save_path './training_iterations/20250115_multi_gan_linear/figs/fig_110_09_0_0_False' > ./output_files/20250115_multi_gan_linear110_09_0_0_False 2>&1
python gan_trainer_multi_interactions_HPC.py --num_epochs 500 --batch_size 500 --disc_epochs 2 --gen_epochs 1 --z_size 61 --data_size 62 --disc_bn_decay 0 --disc_leaky_param 0.2 --mini_batch 1 --critic 'True' --gen_bn_decay 0.9 --gen_l2_regularization 0 --disc_l2_regularization 0 --gen_learning_rate 0.001 --disc_learning_rate 0.001 --loss_penalty 10 --var_locs 0,1,2,3 --variable_sizes 5,12,11,2,6,22 --generator_hidden_sizes 100,100,100 --discriminator_hidden_sizes 100 --auto_encoder_loc './saved_parameters/autoencoder_190220' --disc_save_loc './training_iterations/20250116_multi_gan_interactions/disc/disc_1_10_09_0_0_False' --gen_save_loc './training_iterations/20250116_multi_gan_interactions/gen/gen_1_10_09_0_0_False' --disc_optim_save_loc './training_iterations/20250116_multi_gan_interactions/disc_optim/disc_optim_1_10_09_0_0_False' --gen_optim_save_loc './training_iterations/20250116_multi_gan_interactions/disc_optim/dis_optim_1_10_09_0_0_False' --save_bool 'True' --fig_save_path './training_iterations/20250116_multi_gan_interactions/figs/fig_110_09_0_0_False' > ./output_files/20250116_multi_gan_interactions110_09_0_0_False 2>&1