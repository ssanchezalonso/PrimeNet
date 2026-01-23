# PrimeNet

PrimeNet is an end-to-end machine learning pipeline for classifying brain state (movie-watching vs. resting-state) from whole-brain functional connectivity (FC). The project combines feature selection, supervised learning (SVM), and rigorous evaluation (accuracy + ROC/AUC) to build a reproducible workflow for high-dimensional neuroimaging data.

This repository contains the analysis code used in:

**Sanchez-Alonso, S., Rosenberg, M. D., & Aslin, R. N. (2021).**  
*PrimeNet: Classification of movie vs. resting-state fMRI using functional connectivity.*  
NeuroImage, 229, 117630. https://doi.org/10.1016/j.neuroimage.2020.117630

---

## Project Overview

### What PrimeNet does
- Loads functional connectivity matrices and associated participant metadata
- Performs quality control and confound-aware feature selection
- Trains a supervised classifier to distinguish **Movie** vs **Rest**
- Evaluates performance using **Accuracy** and **ROC/AUC**
- Runs repeated train/test splits and permutation-style robustness checks

### Why it matters
Functional connectivity is extremely high-dimensional and sensitive to confounds (e.g., motion, scan quality), which makes it easy to overfit. PrimeNet is designed to support **stable generalization** through careful evaluation design, reproducible scripts, and systematic threshold tuning.

---

## Repository Tour (Where to Start)

If you only look at a few files, start here:

### Core pipeline + training/evaluation
- `PRIMENET.Permutations.GeneralScript.R`  
  Main orchestration script (recommended entry point)

- `PRIMENET.Permutations_baseCode.R`  
  Base implementation of training/evaluation loop

- `PRIMENET.Permutations.pvalueOptimization.R`  
  Threshold sweep for feature/edge selection

### Key visualizations
- `PRIMENET.ACC_AUC_ROCcurves_Visualization.R`  
  Plots model performance (accuracy/AUC)

- `PRIMENET.SVM_ROCcurves_Visualization.R`  
  ROC curve generation and diagnostics

- `PRIMENET.FCMatrixes_Visualization.R`  
  FC matrix visualization and sanity checks

### Additional analyses (extensions / sub-studies)
- `PRIMENET.AgeAnalysis_*.R`  
  Age-related analyses and visualizations

- `PRIMENET.Bilingual_*.R` and `PRIMENET.Permutations.*bilingualism*.R`  
  Bilingualism-related analyses and permutations

- `PRIMENET.NetworkAnalyses_*.R`, `PRIMENET.ParcelAnalyses_*.R`  
  Network- and parcel-level analyses

---

## Requirements

### Software
- **R** (>= 4.0 recommended)

### R Packages
A helper file is included to document required packages:
- `PRIMENET.RPackages.R`

To install packages, open R and run:
```r
source("PRIMENET.RPackages.R")
