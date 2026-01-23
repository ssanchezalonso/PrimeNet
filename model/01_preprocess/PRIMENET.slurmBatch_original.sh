#!/bin/bash
#SBATCH --partition=day
#SBATCH --job-name=PRIMENET
#SBATCH --ntasks=1 --nodes=1
#SBATCH --mem-per-cpu=30g
#SBATCH --time=23:59:00
#SBATCH --mail-type=ALL
#SBATCH --mail-user=sara.sanchez.alonso@yale.edu

${PRIMENET_REPO}/PRIMENET_Processing.sh \
--path="${StudyFolder}" \
--iterations="${Iterations}" \
--function="${FunctionToRun}"
