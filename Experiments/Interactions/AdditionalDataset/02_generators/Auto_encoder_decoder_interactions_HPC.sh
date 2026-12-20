#!/bin/bash
# =============================================================================
# File    : Auto_encoder_decoder_interactions_HPC.sh
# Group   : 02 Generators | Additional dataset (mccase), interactions | Slurm job script
# Purpose : Runs Auto_encoder_decoder_interactions_HPC.R with R CMD BATCH (R 4.4.1)
#           on the UT HPC cluster (partition amd, 72:00:00, 16 CPUs, 32G memory).
# Usage   : sbatch Auto_encoder_decoder_interactions_HPC.sh   (absolute HPC paths; adjust before use)
# =============================================================================
#SBATCH --job-name="INT_Encode_Decode_int_HPC"
#SBATCH --mail-user=artur.tuttar@ut.ee
#SBATCH --mail-type=end
#SBATCH --partition=amd
#SBATCH -t 72:00:00
#SBATCH --cpus-per-task=16
#SBATCH --mem=32G

module load spack
spack load cmake@3.26.3%gcc@=11.4.1 arch=linux-rhel9-zen2

module load any/R/4.4.1
R CMD BATCH /gpfs/helios/home/atuttar/ActuarialDataGeneration/Interactions/AdditionalDataset/GeneratorScripts/Auto_encoder_decoder_interactions_HPC.R