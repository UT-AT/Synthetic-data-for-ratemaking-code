#!/bin/bash
# =============================================================================
# File    : Additional_tests_interactions.sh
# Group   : 03 Analysis | Additional dataset (mccase), interactions | Slurm job script
# Purpose : Runs Additional_tests_interactions.R with R CMD BATCH (R 4.4.1)
#           on the UT HPC cluster (partition amd, 24:00:00, 5 CPUs, 64G memory).
#           The argument -12 is read by the script as its number of cores.
# Usage   : sbatch Additional_tests_interactions.sh   (absolute HPC paths; adjust before use)
# =============================================================================
#SBATCH --job-name="Int_additional_tests"
#SBATCH --mail-user=artur.tuttar@ut.ee
#SBATCH --mail-type=all
#SBATCH --partition=amd
#SBATCH -t 24:00:00
#SBATCH --cpus-per-task=5
#SBATCH --mem=64G

module load spack
spack load cmake@3.26.3%gcc@=11.4.1 arch=linux-rhel9-zen2

module load any/R/4.4.1
R CMD BATCH -12 /gpfs/helios/home/atuttar/ActuarialDataGeneration/Interactions/AdditionalDataset/Additional_tests_interactions.R