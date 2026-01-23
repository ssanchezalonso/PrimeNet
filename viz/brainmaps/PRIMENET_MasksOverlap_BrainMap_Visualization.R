#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
library(gdata)
library(R.matlab)

#---------------------------------------------------------------
#------------- Mask for single dataset (1 iter)  ---------------
#---------------------------------------------------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
pmask_mat <- read.csv("iter1__CVresults_pmat_term2___N125_80perc_all_CV-9e-07-LOOCV-157.csv", header=FALSE)
pmask_mat=as.matrix(pmask_mat, header=FALSE)
head(pmask_mat); class(pmask_mat)
diag(pmask_mat) <- 1 
write.table(pmask_mat, file = "iter1__CVresults_pmat_term2___N125_80perc_all_CV-9e-07-LOOCV-157_scalar.csv", row.names=FALSE, col.names=FALSE, sep=",")


#---------------------------------------------------------------
#--------------------- Mask for 1050 iterations  ---------------
#---------------------------------------------------------------

## ------------------------------- Term 2 ------------------------------------------
## Convert vector to matrix to create a final file with selected features
#setwd("/Users/ss2569/Desktop/pmatsTerm2")
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/analysis/model2/pmats_term2")
setwd("/Users/ss2569/Desktop/PRIMENET_NI_N78_movie1TP/pmats")

# Sum all pmask (for a specific term)
file_names = list.files(getwd())
file_names = file_names[grepl("CVresults_pmat_term2",file_names)]
file_names
length(file_names)
#file_names = file_names[1:1000]

pmask_mat = matrix(0,nrow=718,ncol=718)
for (filename in file_names) {
  pmask <- read.csv(filename, header=FALSE)
  pmask_temp = pmask + pmask_mat
  pmask_mat <- pmask_temp
  write.csv(pmask_mat, file = "pmask_term2_movieTP_sum_565iter_p1.9e-07.csv")
}

#pmask_mat = read.csv("pmask_term2_sum_532iter_p1.9e-07.csv", header=TRUE)
max(pmask_mat)
# 565

# add diagonal 
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
#pmask_mat = read.csv("pmask_term2_sum_1050iter_p1.9e-07.csv", header=FALSE)
diag(pmask_mat) <- 565
write.table(pmask_mat, file = "pmask_term2_movieTP_sum_N63_565iter_p1.9e-07_withDiagonal.csv", row.names=FALSE, col.names=FALSE, sep=",")


# Create a scalar matrix in which you binarize edges that appeared in at least 853 iterations
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/analysis/model2/pmats_term2")
setwd("/Users/ss2569/Desktop/PRIMENET_NI_N78_movie1TP/pmats")

# ---# IMPORTANT!!!!: Remember to remove first row/columns
# Make sure that you remove first row and first column
pmask_mat <- read.csv("pmask_term2_movieTP_sum_565iter_p1.9e-07.csv", header=FALSE) 
pmask_mat=as.matrix(pmask_mat, header=FALSE)
head(pmask_mat); class(pmask_mat)
pmask_mat[pmask_mat < 565 ] <- 0
pmask_mat[pmask_mat >= 565] <- 1
#diag(pmask_mat) <- 1 
write.table(pmask_mat, file = "pmask_term2_movieTP_sum_n63_565iter_p1.9e-07_scalar.csv", row.names=FALSE, col.names=FALSE, sep=",")

# MANUALLY: Sum edges per column and create  scalar vector with number of edges per parcel and the following name:
# pmask_term2_movieTP_sum_n63_565iter_p1.9e-07_scalar_vct.csv

# ==> This is the file that you use for visualization of parcels with numbers of connections (edges)
# Next step: ciftiConversion file (run convert csv vector to pscalar)

# ---Create a binarized scalar vector
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/analysis/model2_ver2/pmats_term2")
pmask_scalar <- read.csv("pmask_term2_movieDM_sum_1000iter_p1.9e-07_scalar_vct.csv", header=FALSE)
pmask_scalar[pmask_scalar > 0] <- 1
write.table(pmask_scalar, file = "pmask_term2_movieDM_sum_1000iter_p1.9e-07_scalar.csv", row.names=FALSE, col.names=FALSE, sep=",")


## ------------------------------- Term 8 ------------------------------------------
setwd("/Users/ss2569/Desktop/pmatsTerm8")

# Sum all pmask (for a specific term)
file_names = NULL
file_names = list.files(getwd())
file_names = file_names[grepl("CV-3e-07",file_names)]
file_names
length(file_names)

pmask_mat = matrix(0,nrow=718,ncol=718)
for (filename in file_names) {
  pmask <- read.csv(filename, header=FALSE)
  pmask_temp = pmask + pmask_mat
  pmask_mat <- pmask_temp
  write.csv(pmask_mat, file = "pmask_term8_sum_1004iter_p3e-07.csv")
}

max(pmask_mat)

pmask_mat <- read.csv("pmask_term8_sum_n1004_p0001.csv", header=FALSE)
pmask_mat=as.matrix(pmask_mat, header=FALSE)
head(pmask_mat); class(pmask_mat)
pmask_mat[pmask_mat < 500 ] <- 0
pmask_mat[pmask_mat >=  500] <- 1
diag(pmask_mat) <- 1 
write.table(pmask_mat, file = "pmask_term8_sum_1004iter_p3e-07_scalar.csv", row.names=FALSE, col.names=FALSE, sep=",")

