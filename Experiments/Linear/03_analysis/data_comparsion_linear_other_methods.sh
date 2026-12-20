#!/bin/bash
# =============================================================================
# File    : data_comparsion_linear_other_methods.sh
# Group   : 03 Analysis | Linear case study | Slurm job script
# Purpose : Runs data_comparsion_linear_other_methods.R with R CMD BATCH (R 4.4.1)
#           on the UT HPC cluster (partition amd, 72:00:00, 6 CPUs, 128G memory).
#           The argument -6 is read by the script as its number of cores.
# Usage   : sbatch data_comparsion_linear_other_methods.sh   (absolute HPC paths; adjust before use)
# =============================================================================
#SBATCH --job-name="ADG_lin_Comp"
#SBATCH --mail-user=artur.tuttar@ut.ee
#SBATCH --mail-type=all
#SBATCH --partition=amd
#SBATCH -t 72:00:00
#SBATCH --cpus-per-task=6
#SBATCH --mem=128G

module load spack
spack load cmake@3.26.3%gcc@=11.4.1 arch=linux-rhel9-zen2

module load any/R/4.4.1
R CMD BATCH -6 /gpfs/helios/home/atuttar/ActuarialDataGeneration/Linear/data_comparsion_linear_other_methods.R