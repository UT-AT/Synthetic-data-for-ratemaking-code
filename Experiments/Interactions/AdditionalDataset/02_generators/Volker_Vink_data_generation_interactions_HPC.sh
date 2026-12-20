#!/bin/bash
# =============================================================================
# File    : Volker_Vink_data_generation_interactions_HPC.sh
# Group   : 02 Generators | Additional dataset (mccase), interactions | Slurm job script
# Purpose : Runs Volker_Vink_data_generation_interactions_HPC.R with R CMD BATCH (R 4.4.1)
#           on the UT HPC cluster (partition amd, 24:00:00, 1 CPUs, 100G memory).
#           The argument -12 is read by the script as its number of cores.
# Usage   : sbatch Volker_Vink_data_generation_interactions_HPC.sh   (absolute HPC paths; adjust before use)
# =============================================================================
#SBATCH --job-name="Volker_Vink_int_Gen_HPC"
#SBATCH --mail-user=artur.tuttar@ut.ee
#SBATCH --mail-type=all
#SBATCH --partition=amd
#SBATCH -t 24:00:00
#SBATCH --cpus-per-task=1
#SBATCH --mem=100G

module load spack
spack load cmake@3.26.3%gcc@=11.4.1 arch=linux-rhel9-zen2

module load any/R/4.4.1
R CMD BATCH -12 /gpfs/helios/home/atuttar/ActuarialDataGeneration/Interactions/AdditionalDataset/GeneratorScripts/Volker_Vink_data_generation_interactions_HPC.R