#!/bin/bash
#SBATCH --job-name=ecec-verify
#SBATCH --partition=day
#SBATCH --account=pi_nrs36
#SBATCH --cpus-per-task=4
#SBATCH --mem-per-cpu=28G
#SBATCH --time=4:00:00
#SBATCH --output=slurm/logs/verify_refactor_%j.out
#SBATCH --error=slurm/logs/verify_refactor_%j.err

module load R/4.4.1-foss-2022b
export R_LIBS_USER=~/R/libs

# Run from clone sbatch was called in (repo root), or ECEC_PROJECT_DIR
cd "${ECEC_PROJECT_DIR:-${SLURM_SUBMIT_DIR}}"

Rscript src/main.R -r speed_test -a 1
