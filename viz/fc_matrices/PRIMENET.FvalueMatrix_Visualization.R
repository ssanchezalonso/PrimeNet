#---------------------------------------------------------------
#--------------- Load necessary datasets -----------------------
#---------------------------------------------------------------  
library(rattle)
library(ggplot2)  
library(extrafont)

# Check lowest pvalue
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_13July2019")
term2_pmat = read.csv("full_pmat_term2_untresholded___N125_80perc_all.csv", header=FALSE)
dim(term2_pmat)
max(term2_pmat)
sprintf("%10.10f", min(term2_pmat))

#---------------------------------------------------------------
#----- Visualization of F-Value Matrix (FDR Correction) --------
#--------------------------------------------------------------- 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
pmat <- read.csv("full_pmat_term8_untresholded___N125_80perc_all.csv", header=FALSE)

names <- colnames(pmat)
names.pair <- paste(names[row(pmat)], names[col(pmat)], sep=".")
i <- lower.tri(pmat)
df <- data.frame(names.pair[i], p.value=pmat[i])
df$fdr <- p.adjust(df$p.value, method="fdr")
df

# Convert vector of pvalues into full  matrix
p_mat<-matrix(0, nrow=718,ncol=718)
p_mat[lower.tri(p_mat, diag=FALSE)] <- df$fdr
p_mat <- t(p_mat)
diag(p_mat) <- 1
p_mat[lower.tri(p_mat, diag=FALSE)] <- df$fdr
p_mat
write.table(p_mat, paste0("full_pmat_term8_untresholded___N125_80perc_all__fdrCorrected.csv"), row.names=FALSE, col.names=FALSE, sep=",")
max(p_mat)

#---------------------------------------------------------------
#----- Visualization of F-Value Matrix (set diagonal) ----------
#--------------------------------------------------------------- 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
fmat <- read.csv("iter1__CVresults_pmat_term2___N125_80perc_all_CV-9e-07-LOOCV-157_scalar_vct_1iter.csv", header=FALSE)
fmat=as.matrix(fmat, header=FALSE)
head(fmat); class(fmat)
diag = max(fmat)
diag(fmat) <- diag
write.table(fmat, file = "iter1__CVresults_pmat_term2___N125_80perc_all_CV-9e-07-LOOCV-157_scalar_vct_1iter_diagMax.csv", row.names=FALSE, col.names=FALSE, sep=",")

