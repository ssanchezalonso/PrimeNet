#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
library(gdata)
library(R.matlab)


#---------------------------------------------------------------
#-------------- Generate Files by Age Group --------------------
#---------------------------------------------------------------
# Group1_2 = 6-7 y.olds
# Group6_7 = 11-12 y.olds
# Group11_12 = 16-17 y.olds

#---------------------------------------------------------------
#-----------  Group1_2 = 6-7 y.olds ----------------------------
#---------------------------------------------------------------

#--- Output is Pconn File -------

#--- FC Matrix - Thresholded - Movie-Rest ------
# Note that step to calculate difference between movie and rest for each subject was already calculated
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn")
subject.names = c("NDARAE012DGA|NDARCA153NKE|NDARGL800LDW|NDARKP815KPZ|NDARLL720BGU|NDARUG323DM3|NDARUV041YCY|NDARXB692PXC|NDARYL124VM6|NDARCM135DVC|NDARDC704GKW|NDARDV245WJG|NDAREK801BPB|NDARFM749LF3|NDARGX443CEU|NDARGZ038DRL|NDARHD931FNA|NDARJE686DJL|NDARJV377HG4|NDARKN509RP9|NDARRY280KNW|NDARUW816MP3|NDARVB151GXF|NDARVC711ZK0|NDARXR346UT5|NDARXU018RGY")
#subject.names = c("NDARAE012DGA|NDARCA153NKE")

files = NULL; filesList = NULL
files <- list.files(pattern = subject.names)  #load the file names into the workspace
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE)
})

no.sub = length(filesList)

library(abind)
array.list <- abind(filesList)
group1.array <-array(array.list,dim= c(718,718,no.sub))
dim(group1.array)
#group1.array[[1]]

difference.group1 = rowSums(group1.array, dims = 2)
difference.group1 = difference.group1/no.sub
diag(difference.group1) <- max(difference.group1)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(difference.group1, paste0("fcmatrices_movie_rest_Group1-2_mean_pmask_term2_sum_1050iter_p1.9e-07_pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Scalar -Thresholded - Movie-Rest -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
movie.rest.difference <- read.csv("fcmatrices_movie_rest_Group1-2_mean_pmask_term2_sum_1050iter_p1.9e-07_pconn.csv", header=FALSE) ; movie.rest.difference <- as.matrix(movie.rest.difference); diag(movie.rest.difference) <- 0

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(movie.rest.difference)){
  sum.edges = sum(movie.rest.difference[,i]); num.edges <- sum(movie.rest.difference[i,]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}

fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group1-2_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# -------------------------------
# -- Group6_7 = 11-12 y.olds ----
# -------------------------------
#--- Output is Pconn File -------

# Note that step to calculate difference between movie and rest for each subject was already calculated
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn")
subject.names = c("NDARAV610EY3|NDARCF052AE0|NDARCW933FD5|NDAREE675XRY|NDARGB000CW8|NDARGK041TPB|NDARHU896TWV|NDARKF909WM5|NDARMA449YB6|NDARMK825WAX|NDARNE758RD6|NDARNR734JZH|NDARRG199RU4|NDARRK882CLT|NDARRU979UBW|NDARTH473LF8|NDARUJ779NM0|NDARXZ902NFM|NDARYA503XVQ|NDARYM277DEA|NDARBG188RA5|NDARCA690EBC|NDARCL590LPD|NDARDY150ZP9|NDARFW972KFQ|NDARRC295CHW|NDARRW680PHD|NDARUR987CDM|NDARXR637JER")

files = NULL; filesList = NULL
files <- list.files(pattern = subject.names)  #load the file names into the workspace
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE)
})

no.sub = length(filesList)

library(abind)
array.list <- abind(filesList)
group6_7.array <-array(array.list,dim= c(718,718,no.sub))
dim(group6_7.array)

difference.group6_7 = rowSums(group6_7.array, dims = 2)
difference.group6_7 = difference.group6_7/no.sub
diag(difference.group6_7) <- max(difference.group6_7)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(difference.group6_7, paste0("fcmatrices_movie_rest_Group6_7_mean_pmask_term2_sum_1050iter_p1.9e-07_pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
movie.rest.difference <- read.csv("fcmatrices_movie_rest_Group6_7_mean_pmask_term2_sum_1050iter_p1.9e-07_pconn.csv", header=FALSE) ; movie.rest.difference <- as.matrix(movie.rest.difference); diag(movie.rest.difference) <- 0

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(movie.rest.difference)){
  sum.edges = sum(movie.rest.difference[,i]); num.edges <- sum(movie.rest.difference[i,]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}

fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group6_7_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# ---------------------------------
# -- Group11_12 = 16-17 y.olds ----
# ---------------------------------

#--- Output is Pconn File -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn")
subject.names = c("NDARFM619GTV|NDARMA449JDZ|NDARTG679NKQ|NDARTX659HAF|NDARWR247CE1|NDARWR678HLF|NDARGB441VVD|NDARKY667THK|NDARMV319CAT|NDARNF873FCV|NDARRJ989YPA|NDARUC851WHU|NDARUM791WPF|NDARVC195NLH|NDARVT488RXJ|NDARXV294YRJ")

files = NULL; filesList = NULL
files <- list.files(pattern = subject.names)  #load the file names into the workspace
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE)
})

no.sub = length(filesList)

library(abind)
array.list <- abind(filesList)
group11_12.array <-array(array.list,dim= c(718,718,no.sub))
dim(group11_12.array)

difference.group11_12 = rowSums(group11_12.array, dims = 2)
difference.group11_12 = difference.group11_12/no.sub
diag(difference.group11_12) <- max(difference.group11_12)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(difference.group11_12, paste0("fcmatrices_movie_rest_Group11_12_mean_pmask_term2_sum_1050iter_p1.9e-07_pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
movie.rest.difference <- read.csv("fcmatrices_movie_rest_Group11_12_mean_pmask_term2_sum_1050iter_p1.9e-07_pconn.csv", header=FALSE) ; movie.rest.difference <- as.matrix(movie.rest.difference); diag(movie.rest.difference) <- 0

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(movie.rest.difference)){
  sum.edges = sum(movie.rest.difference[,i]); num.edges <- sum(movie.rest.difference[i,]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}

fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group11_12_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar.csv"), row.names=FALSE, col.names=FALSE, sep=",")







#---------------------------------------------------------------
#------------------ Generate Files by Age ----------------------
#---------------------------------------------------------------
# Age Groups: Group 1 = 5-6, Group2 = 7, Group3 = 8, Group4 = 9, group6 = 10, Group6 = 11, Group7 = 12, Group8 = 13, Group9 = 14, Group10 = 15, Group11 = 16, Group12 = 17-20

#---------------------------------------------------------------
#--------------------------- Movie1 ---------------------------
#---------------------------------------------------------------

# Movie 1
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
neuralarray_movie <-readMat(("fcmatrices_movie_n157.mat"))
neuralarray_movie<-neuralarray_movie[[1]] # dim(neuralarray_movie)

# ---------------
# -- Group 1 ----
# ---------------

#--- Output is Pconn File -------
group1.movie = neuralarray_movie[,,c(1, 9, 41, 63, 66, 115, 122, 135, 149)]
dim(group1.movie)

movie_sum.Group1 = rowSums(group1.movie, dims = 2)
class(movie_sum.Group1)

movie_sum.Group1 = movie_sum.Group1/9
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_Group1_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,movie_sum.Group1,0)
max(sig) # 1.113739
diag(sig) <- 1.113739
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_Group1_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
movie.sum.group1 <- read.csv("fcmatrices_movie_Group1_mean.csv", header=FALSE) ; movie.sum <- as.matrix(movie.sum.group1); diag(movie.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- movie.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_Group1_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# ---------------
# -- Group 2 ----
# ---------------
#--- Output is Pconn File -------

group2.movie = neuralarray_movie[,,c(15, 21, 25, 29, 32, 43, 44, 47, 53, 58, 62, 106, 123, 124, 126, 140, 142)]
dimensions = dim(group2.movie)
no.sub = dimensions[3]

movie_sum.group2 = rowSums(group2.movie, dims = 2)
class(movie_sum.group2)

movie_sum.group2 = movie_sum.group2/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(movie_sum.group2, paste0("fcmatrices_movie_Group2_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,movie_sum.group2,0)
max(sig) # 2.111123
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_Group2_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
movie.sum.group2 <- read.csv("fcmatrices_movie_Group2_mean.csv", header=FALSE) ; movie.sum <- as.matrix(movie.sum.group2); diag(movie.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- movie.sum[edges]

write.csv(sigf, file="sigf.csv")

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_Group2_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# ---------------
# -- Group 3 ----
# ---------------
#--- Output is Pconn File -------

group3.movie = neuralarray_movie[,,c(4, 6, 7, 8, 27, 46, 50, 56, 59, 76, 80, 81, 84, 85, 102, 107, 112, 117, 128, 132, 136, 137, 144, 148, 153)]
dimensions = dim(group3.movie)
no.sub = dimensions[3]

movie_sum.group3 = rowSums(group3.movie, dims = 2)
class(movie_sum.group3)

movie_sum.group3 = movie_sum.group3/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(movie_sum.group3, paste0("fcmatrices_movie_Group3_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,movie_sum.group3,0)
max(sig) # 2.991004
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_Group3_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
movie.sum.group3 <- read.csv("fcmatrices_movie_Group3_mean.csv", header=FALSE) ; movie.sum <- as.matrix(movie.sum.group3); diag(movie.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- movie.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_Group3_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# ---------------
# -- Group 4 ----
# ---------------
#--- Output is Pconn File -------

group4.movie = neuralarray_movie[,,c(13, 18, 22, 33, 38, 42, 51, 57, 65, 77, 92, 93, 104, 110, 130, 156)]
dimensions = dim(group4.movie)
no.sub = dimensions[3]

movie_sum.group4 = rowSums(group4.movie, dims = 2)
class(movie_sum.group4)

movie_sum.group4 = movie_sum.group4/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(movie_sum.group4, paste0("fcmatrices_movie_Group4_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,movie_sum.group4,0)
max(sig) # 1.882281
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_Group4_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
movie.sum.group4 <- read.csv("fcmatrices_movie_Group4_mean.csv", header=FALSE) ; movie.sum <- as.matrix(movie.sum.group4); diag(movie.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- movie.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_Group4_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------
# -- Group 5 ----
# ---------------
#--- Output is Pconn File -------

group5.movie = neuralarray_movie[,,c(2, 12, 23, 24, 35, 54, 67, 75, 90, 91, 98, 105, 131, 139, 155, 157)]
dimensions = dim(group5.movie)
no.sub = dimensions[3]

movie_sum.group5 = rowSums(group5.movie, dims = 2)
class(movie_sum.group5)

movie_sum.group5 = movie_sum.group5/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(movie_sum.group5, paste0("fcmatrices_movie_group5_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,movie_sum.group5,0)
max(sig) # 2.031204
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_Group5_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
movie.sum.group5 <- read.csv("fcmatrices_movie_group5_mean.csv", header=FALSE) ; movie.sum <- as.matrix(movie.sum.group5); diag(movie.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- movie.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_group5_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------
# -- Group 6 ----
# ---------------

#--- Output is Pconn File -------

group6.movie = neuralarray_movie[,,c(3, 11, 19, 28, 36, 40, 49, 61, 72, 74, 82, 86, 96, 99, 101, 109, 116, 145, 146, 151)]
dimensions = dim(group6.movie)
no.sub = dimensions[3]

movie_sum.group6 = rowSums(group6.movie, dims = 2)
class(movie_sum.group6)

movie_sum.group6 = movie_sum.group6/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(movie_sum.group6, paste0("fcmatrices_movie_Group6_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,movie_sum.group6,0)
max(sig) # 2.345162
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_Group6_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
movie.sum.group6 <- read.csv("fcmatrices_movie_Group6_mean.csv", header=FALSE) ; movie.sum <- as.matrix(movie.sum.group6); diag(movie.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- movie.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_Group6_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# ---------------
# -- Group 7 ----
# ---------------

#--- Output is Pconn File -------

group7.movie = neuralarray_movie[,,c(5, 10, 14, 26, 34, 94, 103, 120, 141)]
dimensions = dim(group7.movie)
no.sub = dimensions[3]

movie_sum.group7 = rowSums(group7.movie, dims = 2)
class(movie_sum.group7)

movie_sum.group7 = movie_sum.group7/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(movie_sum.group7, paste0("fcmatrices_movie_Group7_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,movie_sum.group7,0)
max(sig) # 1.314928
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_Group7_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
movie.sum.group7 <- read.csv("fcmatrices_movie_Group7_mean.csv", header=FALSE) ; movie.sum <- as.matrix(movie.sum.group7); diag(movie.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- movie.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_Group7_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# ---------------
# -- Group 8 ----
# ---------------

#--- Output is Pconn File -------

group8.movie = neuralarray_movie[,,c(16, 20, 45, 55, 60, 70, 87, 95, 100, 119, 129, 138, 152)]
dimensions = dim(group8.movie)
no.sub = dimensions[3]

movie_sum.group8 = rowSums(group8.movie, dims = 2)
class(movie_sum.group8)

movie_sum.group8 = movie_sum.group8/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(movie_sum.group8, paste0("fcmatrices_movie_Group8_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,movie_sum.group8,0)
max(sig) # 1.587483
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_Group8_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
movie.sum.group8 <- read.csv("fcmatrices_movie_Group8_mean.csv", header=FALSE) ; movie.sum <- as.matrix(movie.sum.group8); diag(movie.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- movie.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_Group8_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# ---------------
# -- Group 9 ----
# ---------------

#--- Output is Pconn File -------

group9.movie = neuralarray_movie[,,c(39, 48, 68, 79, 88, 89, 111, 150)]
dimensions = dim(group9.movie)
no.sub = dimensions[3]

movie_sum.group9 = rowSums(group9.movie, dims = 2)
class(movie_sum.group9)

movie_sum.group9 = movie_sum.group9/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(movie_sum.group9, paste0("fcmatrices_movie_Group9_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,movie_sum.group9,0)
max(sig) # 1.0415
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_Group9_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
movie.sum.group9 <- read.csv("fcmatrices_movie_Group9_mean.csv", header=FALSE) ; movie.sum <- as.matrix(movie.sum.group9); diag(movie.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- movie.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_Group9_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# ---------------
# -- Group 10 ----
# ---------------

#--- Output is Pconn File -------

group10.movie = neuralarray_movie[,,c(17, 30, 52, 69, 73, 121, 147, 154)]
dimensions = dim(group10.movie)
no.sub = dimensions[3]

movie_sum.group10 = rowSums(group10.movie, dims = 2)
class(movie_sum.group10)

movie_sum.group10 = movie_sum.group10/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(movie_sum.group10, paste0("fcmatrices_movie_Group10_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,movie_sum.group10,0)
max(sig) # 1.0415
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_Group10_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
movie.sum.group10 <- read.csv("fcmatrices_movie_Group10_mean.csv", header=FALSE) ; movie.sum <- as.matrix(movie.sum.group10); diag(movie.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- movie.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_Group10_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------
# -- Group 11 ----
# ---------------

#--- Output is Pconn File -------

group11.movie = neuralarray_movie[,,c(31, 71, 108, 113, 133, 134)]
dimensions = dim(group11.movie)
no.sub = dimensions[3]

movie_sum.group11 = rowSums(group11.movie, dims = 2)
class(movie_sum.group11)

movie_sum.group11 = movie_sum.group11/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(movie_sum.group11, paste0("fcmatrices_movie_Group11_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,movie_sum.group11,0)
max(sig) # 1.0415
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_Group11_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
movie.sum.group11 <- read.csv("fcmatrices_movie_Group11_mean.csv", header=FALSE) ; movie.sum <- as.matrix(movie.sum.group11); diag(movie.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- movie.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_Group11_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------
# -- Group 12 ----
# ---------------

#--- Output is Pconn File -------

group12.movie = neuralarray_movie[,,c(37, 64, 78, 83, 97, 114, 118, 125, 127, 143)]
dimensions = dim(group12.movie)
no.sub = dimensions[3]

movie_sum.group12 = rowSums(group12.movie, dims = 2)
class(movie_sum.group12)

movie_sum.group12 = movie_sum.group12/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(movie_sum.group12, paste0("fcmatrices_movie_Group12_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,movie_sum.group12,0)
max(sig) # 1.0415
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_Group12_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
movie.sum.group12 <- read.csv("fcmatrices_movie_Group12_mean.csv", header=FALSE) ; movie.sum <- as.matrix(movie.sum.group12); diag(movie.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- movie.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_Group12_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------- Merge all matrixes ------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
group1.movie = read.csv("fcmatrices_movie_Group1_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group2.movie = read.csv("fcmatrices_movie_Group2_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group3.movie = read.csv("fcmatrices_movie_Group3_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group4.movie = read.csv("fcmatrices_movie_Group4_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group5.movie = read.csv("fcmatrices_movie_Group5_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group6.movie = read.csv("fcmatrices_movie_Group6_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group7.movie = read.csv("fcmatrices_movie_Group7_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group8.movie = read.csv("fcmatrices_movie_Group8_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group9.movie = read.csv("fcmatrices_movie_Group9_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group10.movie = read.csv("fcmatrices_movie_Group10_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group11.movie = read.csv("fcmatrices_movie_Group11_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group12.movie = read.csv("fcmatrices_movie_Group12_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)

#movie.byAge = data.frame(cbind(group1.movie, group2.movie, group3.movie, group4.movie, group5.movie, group6.movie, group7.movie, group8.movie, group9.movie, group10.movie, group11.movie, group12.movie))
#write.table(movie.byAge, paste0("fcmatrices_movie_byAge_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")

library(tidyr)
movie.byAge = read.csv("fcmatrices_movie_byAge_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=TRUE)
colnames(movie.byAge)
head(movie.byAge)
long_DF <- movie.byAge %>% gather(Group, FC.movie, Group1:Group12)
head(long_DF)
#write.table(long_DF, paste0("fcmatrices_movie_byAge_LONG_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")



#---------------------------------------------------------------
#--------------------------- Rest ------------------------------
#---------------------------------------------------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
neuralarray_rest <-readMat(("fcmatrices_rest_n157.mat"))
neuralarray_rest<-neuralarray_rest[[1]] # dim(neuralarray_rest)


# ---------------
# -- Group 1 ----
# ---------------

#--- Output is Pconn File -------

group1.rest = neuralarray_rest[,,c(1, 9, 41, 63, 66, 115, 122, 135, 149)]
dim(group1.rest)

rest_sum.Group1 = rowSums(group1.rest, dims = 2)
class(rest_sum.Group1)

rest_sum.Group1 = rest_sum.Group1/9
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(rest_sum.Group1, paste0("fcmatrices_rest_Group1_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,rest_sum.Group1,0)
max(sig) # 1.113739
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_rest_Group1_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
rest.sum.Group1 <- read.csv("fcmatrices_rest_Group1_mean.csv", header=FALSE) ; rest.sum <- as.matrix(rest.sum.Group1); diag(rest.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- rest.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[i,]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_rest_Group1_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# ---------------
# -- Group 2 ----
# ---------------

#--- Output is Pconn File -------
group2.rest = neuralarray_rest[,,c(15, 21, 25, 29, 32, 43, 44, 47, 53, 58, 62, 106, 123, 124, 126, 140, 142)]
dimensions = dim(group2.rest)
no.sub = dimensions[3]

rest_sum.group2 = rowSums(group2.rest, dims = 2)
class(rest_sum.group2)

rest_sum.group2 = rest_sum.group2/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(rest_sum.group2, paste0("fcmatrices_rest_Group2_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,rest_sum.group2,0)
max(sig) # 2.111123
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_rest_Group2_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
rest.sum.group2 <- read.csv("fcmatrices_rest_Group2_mean.csv", header=FALSE) ; rest.sum <- as.matrix(rest.sum.group2); diag(rest.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- rest.sum[edges]

write.csv(sigf, file="sigf.csv")

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_rest_Group2_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# ---------------
# -- Group 3 ----
# ---------------

#--- Output is Pconn File -------

group3.rest = neuralarray_rest[,,c(4, 6, 7, 8, 27, 46, 50, 56, 59, 76, 80, 81, 84, 85, 102, 107, 112, 117, 128, 132, 136, 137, 144, 148, 153)]
dimensions = dim(group3.rest)
no.sub = dimensions[3]

rest_sum.group3 = rowSums(group3.rest, dims = 2)
class(rest_sum.group3)

rest_sum.group3 = rest_sum.group3/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(rest_sum.group3, paste0("fcmatrices_rest_Group3_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,rest_sum.group3,0)
max(sig) # 2.991004
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_rest_Group3_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
rest.sum.group3 <- read.csv("fcmatrices_rest_Group3_mean.csv", header=FALSE) ; rest.sum <- as.matrix(rest.sum.group3); diag(rest.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- rest.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_rest_Group3_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# ---------------
# -- Group 4 ----
# ---------------

#--- Output is Pconn File -------

group4.rest = neuralarray_rest[,,c(13, 18, 22, 33, 38, 42, 51, 57, 65, 77, 92, 93, 104, 110, 130, 156)]
dimensions = dim(group4.rest)
no.sub = dimensions[3]

rest_sum.group4 = rowSums(group4.rest, dims = 2)
class(rest_sum.group4)

rest_sum.group4 = rest_sum.group4/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(rest_sum.group4, paste0("fcmatrices_rest_Group4_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,rest_sum.group4,0)
max(sig) # 1.882281
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_rest_Group4_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
rest.sum.group4 <- read.csv("fcmatrices_rest_Group4_mean.csv", header=FALSE) ; rest.sum <- as.matrix(rest.sum.group4); diag(rest.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- rest.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_rest_Group4_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------
# -- Group 5 ----
# ---------------
#--- Output is Pconn File -------

group5.rest = neuralarray_rest[,,c(2, 12, 23, 24, 35, 54, 67, 75, 90, 91, 98, 105, 131, 139, 155, 157)]
dimensions = dim(group5.rest)
no.sub = dimensions[3]

rest_sum.group5 = rowSums(group5.rest, dims = 2)
class(rest_sum.group5)

rest_sum.group5 = rest_sum.group5/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(rest_sum.group5, paste0("fcmatrices_rest_Group5_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,rest_sum.group5,0)
max(sig) # 2.031204
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_rest_Group5_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
rest.sum.group5 <- read.csv("fcmatrices_rest_Group5_mean.csv", header=FALSE) ; rest.sum <- as.matrix(rest.sum.group5); diag(rest.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- rest.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_rest_Group5_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------
# -- Group 6 ----
# ---------------

#--- Output is Pconn File -------

group6.rest = neuralarray_rest[,,c(3, 11, 19, 28, 36, 40, 49, 61, 72, 74, 82, 86, 96, 99, 101, 109, 116, 145, 146, 151)]
dimensions = dim(group6.rest)
no.sub = dimensions[3]

rest_sum.group6 = rowSums(group6.rest, dims = 2)
class(rest_sum.group6)

rest_sum.group6 = rest_sum.group6/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(rest_sum.group6, paste0("fcmatrices_rest_Group6_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,rest_sum.group6,0)
max(sig) # 2.345162
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_rest_Group6_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
rest.sum.group6 <- read.csv("fcmatrices_rest_Group6_mean.csv", header=FALSE) ; rest.sum <- as.matrix(rest.sum.group6); diag(rest.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- rest.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_rest_Group6_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# ---------------
# -- Group 7 ----
# ---------------

#--- Output is Pconn File -------

group7.rest = neuralarray_rest[,,c(5, 10, 14, 26, 34, 94, 103, 120, 141)]
dimensions = dim(group7.rest)
no.sub = dimensions[3]

rest_sum.group7 = rowSums(group7.rest, dims = 2)
class(rest_sum.group7)

rest_sum.group7 = rest_sum.group7/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(rest_sum.group7, paste0("fcmatrices_rest_Group7_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,rest_sum.group7,0)
max(sig) # 1.314928
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_rest_Group7_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
rest.sum.group7 <- read.csv("fcmatrices_rest_Group7_mean.csv", header=FALSE) ; rest.sum <- as.matrix(rest.sum.group7); diag(rest.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- rest.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_rest_Group7_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# ---------------
# -- Group 8 ----
# ---------------

#--- Output is Pconn File -------

group8.rest = neuralarray_rest[,,c(16, 20, 45, 55, 60, 70, 87, 95, 100, 119, 129, 138, 152)]
dimensions = dim(group8.rest)
no.sub = dimensions[3]

rest_sum.group8 = rowSums(group8.rest, dims = 2)
class(rest_sum.group8)

rest_sum.group8 = rest_sum.group8/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(rest_sum.group8, paste0("fcmatrices_rest_Group8_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,rest_sum.group8,0)
max(sig) # 1.587483
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_rest_Group8_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
rest.sum.group8 <- read.csv("fcmatrices_rest_Group8_mean.csv", header=FALSE) ; rest.sum <- as.matrix(rest.sum.group8); diag(rest.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- rest.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_rest_Group8_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# ---------------
# -- Group 9 ----
# ---------------

#--- Output is Pconn File -------

group9.rest = neuralarray_rest[,,c(39, 48, 68, 79, 88, 89, 111, 150)]
dimensions = dim(group9.rest)
no.sub = dimensions[3]

rest_sum.group9 = rowSums(group9.rest, dims = 2)
class(rest_sum.group9)

rest_sum.group9 = rest_sum.group9/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(rest_sum.group9, paste0("fcmatrices_rest_Group9_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,rest_sum.group9,0)
max(sig) # 1.0415
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_rest_Group9_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
rest.sum.group9 <- read.csv("fcmatrices_rest_Group9_mean.csv", header=FALSE) ; rest.sum <- as.matrix(rest.sum.group9); diag(rest.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- rest.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_rest_Group9_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# ---------------
# -- Group 10 ----
# ---------------

#--- Output is Pconn File -------

group10.rest = neuralarray_rest[,,c(17, 30, 52, 69, 73, 121, 147, 154)]
dimensions = dim(group10.rest)
no.sub = dimensions[3]

rest_sum.group10 = rowSums(group10.rest, dims = 2)
class(rest_sum.group10)

rest_sum.group10 = rest_sum.group10/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(rest_sum.group10, paste0("fcmatrices_rest_Group10_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,rest_sum.group10,0)
max(sig) # 1.0415
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_rest_Group10_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
rest.sum.group10 <- read.csv("fcmatrices_rest_Group10_mean.csv", header=FALSE) ; rest.sum <- as.matrix(rest.sum.group10); diag(rest.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- rest.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_rest_Group10_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------
# -- Group 11 ----
# ---------------

#--- Output is Pconn File -------

group11.rest = neuralarray_rest[,,c(31, 71, 108, 113, 133, 134)]
dimensions = dim(group11.rest)
no.sub = dimensions[3]

rest_sum.group11 = rowSums(group11.rest, dims = 2)
class(rest_sum.group11)

rest_sum.group11 = rest_sum.group11/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(rest_sum.group11, paste0("fcmatrices_rest_Group11_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,rest_sum.group11,0)
max(sig) # 1.0415
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_rest_Group11_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
rest.sum.group11 <- read.csv("fcmatrices_rest_Group11_mean.csv", header=FALSE) ; rest.sum <- as.matrix(rest.sum.group11); diag(rest.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- rest.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_rest_Group11_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------
# -- Group 12 ---
# ---------------

#--- Output is Pconn File -------

group12.rest = neuralarray_rest[,,c(37, 64, 78, 83, 97, 114, 118, 125, 127, 143)]
dimensions = dim(group12.rest)
no.sub = dimensions[3]

rest_sum.group12 = rowSums(group12.rest, dims = 2)
class(rest_sum.group12)

rest_sum.group12 = rest_sum.group12/no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(rest_sum.group12, paste0("fcmatrices_rest_Group12_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,rest_sum.group12,0)
max(sig) # 1.0415
diag(sig) <- max(sig)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_rest_Group12_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
rest.sum.group12 <- read.csv("fcmatrices_rest_Group12_mean.csv", header=FALSE) ; rest.sum <- as.matrix(rest.sum.group12); diag(rest.sum) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- rest.sum[edges]

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_rest_Group12_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------- Merge all matrixes ------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
group1.rest = read.csv("fcmatrices_rest_Group1_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group2.rest = read.csv("fcmatrices_rest_Group2_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group3.rest = read.csv("fcmatrices_rest_Group3_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group4.rest = read.csv("fcmatrices_rest_Group4_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group5.rest = read.csv("fcmatrices_rest_Group5_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group6.rest = read.csv("fcmatrices_rest_Group6_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group7.rest = read.csv("fcmatrices_rest_Group7_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group8.rest = read.csv("fcmatrices_rest_Group8_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group9.rest = read.csv("fcmatrices_rest_Group9_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group10.rest = read.csv("fcmatrices_rest_Group10_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group11.rest = read.csv("fcmatrices_rest_Group11_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)
group12.rest = read.csv("fcmatrices_rest_Group12_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=FALSE)

#rest.byAge = data.frame(cbind(group1.rest, group2.rest, group3.rest, group4.rest, group6.rest, group6.rest, group7.rest, group8.rest, group9.rest, group10.rest, group11.rest, group12.rest))
#write.table(rest.byAge, paste0("fcmatrices_rest_byAge_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")

rest.byAge = read.csv("fcmatrices_rest_byAge_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv", header=TRUE)
colnames(rest.byAge)
long_DF <- rest.byAge %>% gather(Group, FC.rest, Group1:Group12)
#write.table(long_DF, paste0("fcmatrices_rest_byAge_LONG_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")




# ---------------
# -- Group 1 ----
# ---------------
group1.movie = neuralarray_movie[,,c(1, 9, 41, 63, 66, 115, 122, 135, 149)]
group1.rest = neuralarray_rest[,,c(1, 9, 41, 63, 66, 115, 122, 135, 149)]
dimensions = dim(group1.movie)
no.sub = dimensions[[3]] # 9

group1Movie_sum = rowSums(group1.movie, dims = 2)
group1Rest_sum = rowSums(group1.rest, dims = 2)
group1Movie_sum = group1Movie_sum/no.sub
group1Rest_sum = group1Rest_sum/no.sub

group1difference = group1Movie_sum - group1Rest_sum
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(group1difference, paste0("fcmatrices_movie_rest_Group1_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,group1difference,0)
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_rest_Group1_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file
#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
group1.difference <- read.csv("fcmatrices_movie_rest_Group1_mean.csv", header=FALSE) ; group1.difference <- as.matrix(group1.difference); diag(group1.difference) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- group1.difference[edges]

dim(group1.difference)
dim(mask)

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group1_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")




# ---------------
# -- Group 2 ----
# ---------------
group2.movie = neuralarray_movie[,,c(15, 21, 25, 29, 32, 43, 44, 47, 53, 58, 62, 106, 123, 124, 126, 140, 14)]
group2.rest = neuralarray_rest[,,c(15, 21, 25, 29, 32, 43, 44, 47, 53, 58, 62, 106, 123, 124, 126, 140, 14)]
dimensions = dim(group2.movie)
no.sub = dimensions[[3]] # 17

group2Movie_sum = rowSums(group2.movie, dims = 2)
group2Rest_sum = rowSums(group2.rest, dims = 2)
group2Movie_sum = group2Movie_sum/no.sub
group2Rest_sum = group2Rest_sum/no.sub

group2difference = group2Movie_sum - group2Rest_sum
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(group2difference, paste0("fcmatrices_movie_rest_Group2_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,group2difference,0)
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_rest_Group2_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file
#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
group2.difference <- read.csv("fcmatrices_movie_rest_Group2_mean.csv", header=FALSE) ; group2.difference <- as.matrix(group2.difference); diag(group2.difference) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- group2.difference[edges]

dim(group2.difference)
dim(mask)

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group2_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------
# -- Group 3 ----
# ---------------
group3.movie = neuralarray_movie[,,c(4, 6, 7, 8, 27, 46, 50, 56, 59, 76, 80, 81, 84, 85, 102, 107, 112, 117, 128, 132, 136, 137, 144, 148, 153)]
group3.rest = neuralarray_rest[,,c(4, 6, 7, 8, 27, 46, 50, 56, 59, 76, 80, 81, 84, 85, 102, 107, 112, 117, 128, 132, 136, 137, 144, 148, 153)]
dimensions = dim(group3.movie)
no.sub = dimensions[[3]]

group3Movie_sum = rowSums(group3.movie, dims = 2)
group3Rest_sum = rowSums(group3.rest, dims = 2)
group3Movie_sum = group3Movie_sum/no.sub
group3Rest_sum = group3Rest_sum/no.sub

group3_difference = group3Movie_sum - group3Rest_sum
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(group3_difference, paste0("fcmatrices_movie_rest_Group3_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,group3_difference,0)
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_rest_Group3_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file
#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
group3.difference <- read.csv("fcmatrices_movie_rest_Group3_mean.csv", header=FALSE) ; group3.difference <- as.matrix(group3.difference); diag(group3.difference) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- group3.difference[edges]

dim(group3.difference)
dim(mask)

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group3_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# ---------------
# -- Group 4 ----
# ---------------
group4.movie = neuralarray_movie[,,c(13, 18, 22, 33, 38, 42, 51, 57, 65, 77, 92, 93, 104, 110, 130, 156)]
group4.rest = neuralarray_rest[,,c(13, 18, 22, 33, 38, 42, 51, 57, 65, 77, 92, 93, 104, 110, 130, 156)]
dimensions = dim(group4.movie)
no.sub = dimensions[[3]]

group4Movie_sum = rowSums(group4.movie, dims = 2)
group4Rest_sum = rowSums(group4.rest, dims = 2)
group4Movie_sum = group4Movie_sum/no.sub
group4Rest_sum = group4Rest_sum/no.sub

group4_difference = group4Movie_sum - group4Rest_sum
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(group4_difference, paste0("fcmatrices_movie_rest_Group4_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,group4_difference,0)
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_rest_Group4_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file
#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
group4.difference <- read.csv("fcmatrices_movie_rest_Group4_mean.csv", header=FALSE) ; group4.difference <- as.matrix(group4.difference); diag(group4.difference) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- group4.difference[edges]

dim(group4.difference)
dim(mask)

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group4_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------
# -- Group 5 ----
# ---------------
group5.movie = neuralarray_movie[,,c(2, 12, 23, 24, 35, 54, 67, 75, 90, 91, 98, 105, 131, 139, 155, 157)]
group5.rest = neuralarray_rest[,,c(2, 12, 23, 24, 35, 54, 67, 75, 90, 91, 98, 105, 131, 139, 155, 157)]
dimensions = dim(group5.movie)
no.sub = dimensions[[3]]

group5Movie_sum = rowSums(group5.movie, dims = 2)
group5Rest_sum = rowSums(group5.rest, dims = 2)
group5Movie_sum = group5Movie_sum/no.sub
group5Rest_sum = group5Rest_sum/no.sub

group5_difference = group5Movie_sum - group5Rest_sum
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(group5_difference, paste0("fcmatrices_movie_rest_Group5_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,group5_difference,0)
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_rest_Group5_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file
#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
group5.difference <- read.csv("fcmatrices_movie_rest_Group5_mean.csv", header=FALSE) ; group5.difference <- as.matrix(group5.difference); diag(group5.difference) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- group5.difference[edges]

dim(group5.difference)
dim(mask)

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group5_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------
# -- Group 6 ----
# ---------------
group6.movie = neuralarray_movie[,,c(3, 11, 19, 28, 36, 40, 49, 61, 72, 74, 82, 86, 96, 99, 101, 109, 116, 145, 146, 151)]
group6.rest = neuralarray_rest[,,c(3, 11, 19, 28, 36, 40, 49, 61, 72, 74, 82, 86, 96, 99, 101, 109, 116, 145, 146, 151)]
dimensions = dim(group6.movie)
no.sub = dimensions[[3]]

group6Movie_sum = rowSums(group6.movie, dims = 2)
group6Rest_sum = rowSums(group6.rest, dims = 2)
group6Movie_sum = group6Movie_sum/no.sub
group6Rest_sum = group6Rest_sum/no.sub

group6_difference = group6Movie_sum - group6Rest_sum
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(group6_difference, paste0("fcmatrices_movie_rest_Group6_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,group6_difference,0)
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_rest_Group6_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file
#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
group6.difference <- read.csv("fcmatrices_movie_rest_Group6_mean.csv", header=FALSE) ; group6.difference <- as.matrix(group6.difference); diag(group6.difference) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- group6.difference[edges]

dim(group6.difference)
dim(mask)

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group6_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------
# -- Group 7 ----
# ---------------
group7.movie = neuralarray_movie[,,c(5, 10, 14, 26, 34, 94, 103, 120, 141)]
group7.rest = neuralarray_rest[,,c(5, 10, 14, 26, 34, 94, 103, 120, 141)]
dimensions = dim(group7.movie)
no.sub = dimensions[[3]]

group7Movie_sum = rowSums(group7.movie, dims = 2)
group7Rest_sum = rowSums(group7.rest, dims = 2)
group7Movie_sum = group7Movie_sum/no.sub
group7Rest_sum = group7Rest_sum/no.sub

group7_difference = group7Movie_sum - group7Rest_sum
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(group7_difference, paste0("fcmatrices_movie_rest_Group7_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,group7_difference,0)
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_rest_Group7_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file
#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
group7.difference <- read.csv("fcmatrices_movie_rest_Group7_mean.csv", header=FALSE) ; group7.difference <- as.matrix(group7.difference); diag(group7.difference) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- group7.difference[edges]

dim(group7.difference)
dim(mask)

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group7_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")




# ---------------
# -- Group 8 ----
# ---------------
group8.movie = neuralarray_movie[,,c(16, 20, 45, 55, 60, 70, 87, 95, 100, 119, 129, 138, 152)]
group8.rest = neuralarray_rest[,,c(16, 20, 45, 55, 60, 70, 87, 95, 100, 119, 129, 138, 152)]
dimensions = dim(group8.movie)
no.sub = dimensions[[3]]

group8Movie_sum = rowSums(group8.movie, dims = 2)
group8Rest_sum = rowSums(group8.rest, dims = 2)
group8Movie_sum = group8Movie_sum/no.sub
group8Rest_sum = group8Rest_sum/no.sub

group8_difference = group8Movie_sum - group8Rest_sum
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(group8_difference, paste0("fcmatrices_movie_rest_Group8_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,group8_difference,0)
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_rest_Group8_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file
#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
group8.difference <- read.csv("fcmatrices_movie_rest_Group8_mean.csv", header=FALSE) ; group8.difference <- as.matrix(group8.difference); diag(group8.difference) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- group8.difference[edges]

dim(group8.difference)
dim(mask)

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group8_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")




# ---------------
# -- Group 9 ----
# ---------------
group9.movie = neuralarray_movie[,,c(39, 48, 68, 79, 88, 89, 111, 150)]
group9.rest = neuralarray_rest[,,c(39, 48, 68, 79, 88, 89, 111, 150)]
dimensions = dim(group9.movie)
no.sub = dimensions[[3]]

group9Movie_sum = rowSums(group9.movie, dims = 2)
group9Rest_sum = rowSums(group9.rest, dims = 2)
group9Movie_sum = group9Movie_sum/no.sub
group9Rest_sum = group9Rest_sum/no.sub

group9_difference = group9Movie_sum - group9Rest_sum
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(group9_difference, paste0("fcmatrices_movie_rest_Group9_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,group9_difference,0)
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_rest_Group9_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file
#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
group9.difference <- read.csv("fcmatrices_movie_rest_Group9_mean.csv", header=FALSE) ; group9.difference <- as.matrix(group9.difference); diag(group9.difference) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- group9.difference[edges]

dim(group9.difference)
dim(mask)

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group9_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# ---------------
# -- Group 10 ----
# ---------------
group10.movie = neuralarray_movie[,,c(17, 30, 52, 69, 73, 121, 147, 154)]
group10.rest = neuralarray_rest[,,c(17, 30, 52, 69, 73, 121, 147, 154)]
dimensions = dim(group10.movie)
no.sub = dimensions[[3]]

group10Movie_sum = rowSums(group10.movie, dims = 2)
group10Rest_sum = rowSums(group10.rest, dims = 2)
group10Movie_sum = group10Movie_sum/no.sub
group10Rest_sum = group10Rest_sum/no.sub

group10_difference = group10Movie_sum - group10Rest_sum
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(group10_difference, paste0("fcmatrices_movie_rest_Group10_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,group10_difference,0)
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_rest_Group10_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file
#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
group10.difference <- read.csv("fcmatrices_movie_rest_Group10_mean.csv", header=FALSE) ; group10.difference <- as.matrix(group10.difference); diag(group10.difference) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- group10.difference[edges]

dim(group10.difference)
dim(mask)

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group10_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------
# -- Group 11 ----
# ---------------
group11.movie = neuralarray_movie[,,c(31, 71, 108, 113, 133, 134)]
group11.rest = neuralarray_rest[,,c(31, 71, 108, 113, 133, 134)]
dimensions = dim(group11.movie)
no.sub = dimensions[[3]]

group11Movie_sum = rowSums(group11.movie, dims = 2)
group11Rest_sum = rowSums(group11.rest, dims = 2)
group11Movie_sum = group11Movie_sum/no.sub
group11Rest_sum = group11Rest_sum/no.sub

group11_difference = group11Movie_sum - group11Rest_sum
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(group11_difference, paste0("fcmatrices_movie_rest_Group11_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,group11_difference,0)
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_rest_Group11_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file
#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
group11.difference <- read.csv("fcmatrices_movie_rest_Group11_mean.csv", header=FALSE) ; group11.difference <- as.matrix(group11.difference); diag(group11.difference) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- group11.difference[edges]

dim(group11.difference)
dim(mask)

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group11_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# ---------------
# -- Group 12 ----
# ---------------
group12.movie = neuralarray_movie[,,c(37, 64, 78, 83, 97, 114, 118, 125, 127, 143)]
group12.rest = neuralarray_rest[,,c(37, 64, 78, 83, 97, 114, 118, 125, 127, 143)]
dimensions = dim(group12.movie)
no.sub = dimensions[[3]]

group12Movie_sum = rowSums(group12.movie, dims = 2)
group12Rest_sum = rowSums(group12.rest, dims = 2)
group12Movie_sum = group12Movie_sum/no.sub
group12Rest_sum = group12Rest_sum/no.sub

group12_difference = group12Movie_sum - group12Rest_sum
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(group12_difference, paste0("fcmatrices_movie_rest_Group12_mean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,group12_difference,0)
diag(sig) <- max(sig) 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(sig, paste0("fcmatrices_movie_rest_Group12_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file
#--- Output is Scalar File -------

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
group12.difference <- read.csv("fcmatrices_movie_rest_Group12_mean.csv", header=FALSE) ; group12.difference <- as.matrix(group12.difference); diag(group12.difference) <- 0

sigf<-matrix(0,nrow=718,ncol=718)
edges<-which(mask==1)
sigf[edges] <- group12.difference[edges]

dim(group12.difference)
dim(mask)

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(sigf)){
  sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[,i]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}
fc.edges[is.na(fc.edges)] <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(fc.edges, paste0("fcmatrices_movie_rest_Group12_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")



