#!/bin/bash
# =============================================================================
# File    : Jamotton_VAE_interactions_HPC_mccase.sh
# Group   : 02 Generators | Additional dataset (mccase), interactions | Slurm job script
# Purpose : Runs Jamotton_VAE_interactions_HPC_mccase.py with Python 3.9.9 in its virtual environment
#           on the UT HPC cluster (partition amd, 24:00:00, 2 CPUs, 30G memory).
# Usage   : sbatch Jamotton_VAE_interactions_HPC_mccase.sh   (absolute HPC paths; adjust before use)
# =============================================================================
#SBATCH --job-name="VAE_INT_TRAIN_HPC"
#SBATCH --mail-user=artur.tuttar@ut.ee
#SBATCH --mail-type=all
#SBATCH --partition=amd
#SBATCH -t 24:00:00
#SBATCH --cpus-per-task=2
#SBATCH --mem=30G

cd /gpfs/helios/home/atuttar/ActuarialDataGeneration/VAE

module load any/python/3.9.9

source /gpfs/helios/home/atuttar/VAE_TF_2_14/bin/activate

python Jamotton_VAE_interactions_HPC_mccase.py > ./output_files/20260801_VAE_interactions 2>&1