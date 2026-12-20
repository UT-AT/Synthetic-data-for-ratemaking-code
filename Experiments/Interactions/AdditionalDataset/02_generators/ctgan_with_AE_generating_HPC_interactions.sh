#!/bin/bash
# =============================================================================
# File    : ctgan_with_AE_generating_HPC_interactions.sh
# Group   : 02 Generators | Additional dataset (mccase), interactions | Slurm job script
# Purpose : Runs ctgan_with_AE_generating_HPC_interactions.py with Python 3.9.9 in its virtual environment
#           on the UT HPC cluster (partition gpu, 04:00:00, 3 CPUs, 10G memory, GPU a100-40g:1).
# Usage   : sbatch ctgan_with_AE_generating_HPC_interactions.sh   (absolute HPC paths; adjust before use)
# =============================================================================
#SBATCH --job-name="Data_generation_interactions"
#SBATCH --mail-user=artur.tuttar@ut.ee
#SBATCH --mail-type=end
#SBATCH --partition=gpu
#SBATCH -t 04:00:00
#SBATCH --gres=gpu:a100-40g:1
#SBATCH --cpus-per-task=3
#SBATCH --mem=10G

cd /gpfs/helios/home/atuttar/ActuarialDataGeneration/Interactions/AdditionalDataset

module load any/python/3.9.9

source /gpfs/helios/home/atuttar/CTGAN_ENV/bin/activate

module load cuda/11.8.0

python /gpfs/helios/home/atuttar/ActuarialDataGeneration/Interactions/AdditionalDataset/GeneratorScripts/ctgan_with_AE_generating_HPC_interactions.py