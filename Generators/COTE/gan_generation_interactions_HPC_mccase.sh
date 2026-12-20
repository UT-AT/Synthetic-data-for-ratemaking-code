#!/bin/bash
# =============================================================================
# File    : gan_generation_interactions_HPC_mccase.sh
# Group   : 02 Generators | Additional dataset (mccase), interactions | Slurm job script
# Purpose : Runs gan_generation_interactions_HPC_mccase.py with Python 3.9.9 in its virtual environment
#           on the UT HPC cluster (partition amd, 24:00:00, 10 CPUs, 60G memory).
# Usage   : sbatch gan_generation_interactions_HPC_mccase.sh   (absolute HPC paths; adjust before use)
# =============================================================================
#SBATCH --job-name="COTE_INT_GEN_HPC"
#SBATCH --mail-user=artur.tuttar@ut.ee
#SBATCH --mail-type=all
#SBATCH --partition=amd
#SBATCH -t 24:00:00
#SBATCH --cpus-per-task=10
#SBATCH --mem=60G

cd /gpfs/helios/home/atuttar/ActuarialDataGeneration/COTE

module load any/python/3.9.9

source /gpfs/helios/home/atuttar/COTE/bin/activate

python gan_generation_interactions_HPC_mccase.py > ./output_files/20260801_mccase_generation_multi_gan_interactions110_09_0_0_False 2>&1