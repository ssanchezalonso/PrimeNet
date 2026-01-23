#!/bin/bash
#SBATCH --partition=scavenge
#SBATCH --job-name=PRIMENET
#SBATCH --ntasks=1
#SBATCH --mem-per-cpu=15g
#SBATCH --time=10:00:00
#SBATCH --mail-type=ALL
#SBATCH --mail-user=sara.sanchez.alonso@yale.edu

${PRIMENET_REPO}/PRIMENET_Processing.sh \
--path="${StudyFolder}" \
--iterations="${Iterations}" \
--function="${FunctionToRun}"


