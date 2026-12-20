#!/bin/bash
# =============================================================================
# File    : REGULAR_CTGAN_MICE_data_augmentation_Interactions_HPC.sh
# Group   : 02 Generators | Additional dataset (mccase), interactions | Slurm job script
# Purpose : Runs REGULAR_CTGAN_MICE_data_augmentation_Interactions_HPC.R with R CMD BATCH (R 4.4.1)
#           on the UT HPC cluster (partition amd, 72:00:00, 12 CPUs, 198G memory).
#           The argument -12 is read by the script as its number of cores.
# Usage   : sbatch REGULAR_CTGAN_MICE_data_augmentation_Interactions_HPC.sh   (absolute HPC paths; adjust before use)
# =============================================================================
#SBATCH --job-name="INT_REG_CTG_MICE_aug_HPC"
#SBATCH --mail-user=artur.tuttar@ut.ee
#SBATCH --mail-type=all
#SBATCH --partition=amd
#SBATCH -t 72:00:00
#SBATCH --cpus-per-task=12
#SBATCH --mem=198G

module load spack
spack load cmake@3.26.3%gcc@=11.4.1 arch=linux-rhel9-zen2

module load any/R/4.4.1
R CMD BATCH -12 /gpfs/helios/home/atuttar/ActuarialDataGeneration/Interactions/AdditionalDataset/GeneratorScripts/REGULAR_CTGAN_MICE_data_augmentation_Interactions_HPC.R