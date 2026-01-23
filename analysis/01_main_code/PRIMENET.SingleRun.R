#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
library(hypergeo)
library(R.matlab)
library(stats)
library(lme4)
library(traitr)
library(aod)
library(ggplot2)
library(glm2)
library(ResourceSelection)
library(nlme)
library(gdata)
library(Hmisc)

library(tidyverse)
library(kernlab)
library(ISLR)
library(RColorBrewer)
library(caTools)
library(GGally)
library(kernlab)      # SVM methodology
library(e1071)        # SVM methodology
library(ISLR)         # contains example data set "Khan"
library(ROCR)
library(abind)        # to merge arrays
library(precrec)
library(data.table)

#---------------------------------------------------------------
#------------------------ Functions ----------------------------
#---------------------------------------------------------------
# ROC plot
rocplot=function(pred, truth, ...){
  predob = prediction(pred, truth)
  perf = performance(predob, "tpr", "fpr")
  plot(perf, ...)
}


#---------------------------------------------------------------
#--------------- Load necessary datasets -----------------------
#---------------------------------------------------------------  
# --- Dataset 1
setwd("/Users/ss2569//Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
iter="1"
df <-read.csv(("rest1_movie1_selection_n157_MatchedDemographics.csv"),header=TRUE)

subjects <-read.csv(("subjects.csv"),header=FALSE)
age <-read.csv(("age.csv"),header=FALSE)
sex <-read.csv(("sex.csv"),header=FALSE)
diagnosis <-read.csv(("diagnosis.csv"),header=FALSE)

state_rest <-read.csv(("rest_state.csv"),header=FALSE)
tsnr_rest <-read.csv(("rest_tsnr.csv"),header=FALSE, fileEncoding="latin1")
mov_rest <-read.csv(("rest_mov.csv"),header=FALSE, fileEncoding="latin1")

state_movie <-read.csv(("movie1_state.csv"),header=FALSE)
tsnr_movie <-read.csv(("movie1_tsnr.csv"),header=FALSE, fileEncoding="latin1")
mov_movie <-read.csv(("movie1_mov.csv"),header=FALSE, fileEncoding="latin1")

df.training = data.frame(subjects = subjects, age = age, sex = sex, diagnosis = diagnosis, state_rest = state_rest, 
                         tsnr_rest = tsnr_rest, mov_rest = mov_rest, state_movie = state_movie, tsnr_movie = tsnr_movie, mov_movie = mov_movie)
colnames(df.training) <- c("subjects", "age", "sex", "diagnosis", "state_rest", "tsnr_rest", "mov_rest","state_movie","tsnr_movie", "mov_movie")
write.table(df.training, paste0("training_dataset_full.csv"), row.names=FALSE, col.names=FALSE, sep=",")

print("Loading FC matrixes for dataset 1 (movie scans), please wait...")
neuralarray_movie <-readMat(("fcmatrices_movie_n157.mat"))
neuralarray_movie<-neuralarray_movie[[1]] # dim(neuralarray_movie)
print("Loading FC matrixes for dataset 1 (rest scans), please wait...")
neuralarray_rest <-readMat(("fcmatrices_rest_n157.mat"))
neuralarray_rest<-neuralarray_rest[[1]] # dim(neuralarray_rest)

# --- Dataset 2
df.test <-read.csv(("rest2_movie2_selection_n136_MatchedDemographics.csv"),header=TRUE)
subjects2 <-read.csv(("subjects_n136.csv"),header=FALSE)
age2 <-read.csv(("age_n136.csv"),header=FALSE)
sex2 <-read.csv(("sex_n136.csv"),header=FALSE)
diagnosis2 <-read.csv(("diagnosis_n136.csv"),header=FALSE)

state_rest2 <-read.csv(("rest_state_n136.csv"),header=FALSE)
tsnr_rest2 <-read.csv(("rest_tsnr_n136.csv"),header=FALSE, fileEncoding="latin1")
mov_rest2 <-read.csv(("rest_mov_n136.csv"),header=FALSE, fileEncoding="latin1")

state_movie2 <-read.csv(("movie2_state_n136.csv"),header=FALSE)
tsnr_movie2 <-read.csv(("movie2_tsnr_n136.csv"),header=FALSE, fileEncoding="latin1")
mov_movie2 <-read.csv(("movie2_mov_n136.csv"),header=FALSE, fileEncoding="latin1")

df.testing = data.frame(subjects = subjects2, age = age2, sex = sex2, diagnosis = diagnosis2, state_rest = state_rest2, 
                        tsnr_rest = tsnr_rest2, mov_rest = mov_rest2, state_movie = state_movie2, tsnr_movie = tsnr_movie2, mov_movie = mov_movie2)
                        colnames(df.testing) <- c("subjects", "age", "sex", "diagnosis", "state_rest2", "tsnr_rest2", "mov_rest2","state_movie2", "tsnr_movie2", "mov_movie2")
                        write.table(df.testing, paste0("testing_dataset_full.csv"), row.names=FALSE, col.names=FALSE, sep=",")

print("Loading FC matrixes for movie 2 (test only) scans, please wait...")
neuralarray_movie2 <-readMat(("fcmatrices_movie2_n136.mat"))
neuralarray_movie2<-neuralarray_movie2[[1]] # dim(neuralarray_movie2)
print("Loading FC matrixes for rest scans (test only), please wait...")
neuralarray_rest2 <-readMat(("fcmatrices_rest_n136.mat"))
neuralarray_rest2<-neuralarray_rest2[[1]] # dim(neuralarray_rest2)


# --- Run PRIMENET iteratively
#---------------------------------------------------------------
#------------ Divide Training and Test Dataset -----------------
#---------------------------------------------------------------
# FC matrices
neuralarray_movie_train <- neuralarray_movie[,,1:125] 
neuralarray_movie_test <- neuralarray_movie[,,126:157] 
neuralarray_rest_train <- neuralarray_rest[,,1:125]
neuralarray_rest_test <- neuralarray_rest[,,126:157]

neuralarray_train <- abind(neuralarray_rest_train, neuralarray_movie_train);  train_mats<-neuralarray_train #dim(neuralarray_train) 
neuralarray_test <- abind(neuralarray_rest_test, neuralarray_movie_test)

# Second held-out dataset
neuralarray_movie2_test <- neuralarray_movie2[,,105:136] 
neuralarray_rest2_test <- neuralarray_rest2[,,105:136] 
neuralarray_test2 <- abind(neuralarray_rest2_test, neuralarray_movie2_test)#dim(neuralarray_test)

# Independent behavioral variables
rest_data <- data.frame(subjects = factor(subjects[1:125,]), age = age[1:125,], sex = factor(sex[1:125,]), diagnosis = factor(diagnosis[1:125,]),
                        behavior = factor(state_rest[1:125,]), tsnr = tsnr_rest[1:125,], mov = mov_rest[1:125,])
colnames(rest_data) <- c("subjects", "age", "sex", "diagnosis", "task", "tsnr", "mov")

movie_data <- data.frame(subjects = factor(subjects[1:125,]), age = age[1:125,], sex = factor(sex[1:125,]), diagnosis = factor(diagnosis[1:125,]),
                         behavior = factor(state_movie[1:125,]), tsnr = tsnr_movie[1:125,], mov = mov_movie[1:125,]) 
colnames(movie_data) <- c("subjects", "age", "sex", "diagnosis", "task", "tsnr", "mov")

train_data <- rbind(rest_data, movie_data)
attach(train_data)

# -------------------------------------------------------- FEATURE SELECTION --------------------------------------------------------

#---------------------------------------------------------------
#--------------------- Extract Lower Matrix --------------------
#---------------------------------------------------------------
#number of subjects    
no_sub<-length(neuralarray_train)/nrow(neuralarray_train)/ncol(neuralarray_train)

#number of nodes
no_node<-ncol(neuralarray_train)

#extract lower triangle of the matrix (no diagonal); ncol reflects number of scans
lower_mats <- matrix(0,nrow=257403,ncol=no_sub)
for(ss in 1:no_sub)
{ lower_mats[,ss]<-lowerTriangle(train_mats[,,ss], byrow=FALSE)
}
train_vcts = lower_mats

#behavior stats
train_behav<-train_data$task
length(train_behav)
#transpose train vectors
if(nrow(train_vcts)!=(no_sub))
{train_vcts<-t(train_vcts)}

#---------------------------------------------------------------
#--- Run edge-based GLM with repeated measures and covariates --
#---------------------------------------------------------------
# set new directory for storage 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/Analysis/singleIter_results")

#define data structure
df.glm = data.frame(FC = vector(mode="numeric", length=nrow(train_vcts)), task = factor(train_data$task), diagnosis = factor(train_data$diagnosis),
                     subjects = factor(train_data$subjects), age = train_data$age, tsnr = scale(train_data$tsnr, scale = TRUE),
                     mov = scale(train_data$mov, scale = TRUE)); colnames(df.glm) <- c("FC", "task", "diagnosis", "subjects", "age", "tsnr", "mov")

#initialize vectors to save output, 32 is the number of terms in model
pmats = matrix(0, nrow=ncol(train_vcts), ncol=32)
fmats = matrix(0, nrow=ncol(train_vcts), ncol=32)
# set progress bar
pb <- txtProgressBar(1, ncol(train_vcts), style = 3)

 for (i in 1:ncol(train_vcts))
{ 
  setTxtProgressBar(pb, i)
  df.glm$FC <- train_vcts[,i] # run GLM
  fit <- lme(FC~task*diagnosis*age*tsnr*mov, random=~1+task|subjects, data=df.glm, control=(msMaxIter=1000))
  result = anova(fit)
  for (k in 1:nrow(result))
  {
    fmats[i,k] <- result[k,3]
    pmats[i,k] <- result[k,4]
  }
}
close(pb)



#---------------------------------------------------------------
# ------------ Convert Vectors into Full Matrixes --------------
#---------------------------------------------------------------
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results")
# Final 718*718 matrices per term with p-values
p_mat<-matrix(0, nrow=no_node,ncol=no_node)
for (i in 1:ncol(pmats))
{
  p_mat[lower.tri(p_mat, diag=FALSE)] <- unlist(pmats[,i])
  p_mat <- t(p_mat)
  diag(p_mat) <- 1
  p_mat[lower.tri(p_mat, diag=FALSE)] <- unlist(pmats[,i])
  p_mat
  write.table(p_mat, paste0("full_pmat_term", i, "_untresholded___N125_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
}

# Final 718*718 matrixes  per term with f-values
f_mat<-matrix(0, nrow=no_node,ncol=no_node)
for (i in 1:ncol(fmats))
{
  f_mat[lower.tri(f_mat, diag=FALSE)] <- unlist(fmats[,i])
  f_mat <- t(f_mat)
  diag(f_mat) <- 1
  f_mat[lower.tri(f_mat, diag=FALSE)] <- unlist(fmats[,i])
  f_mat
  write.table(f_mat, paste0("full_fmat_term", i, "_untresholded___N125_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
}


# To generate specific matrixes
# Final 718*718 matrices per term with p-values
# p_mat2<-matrix(0, nrow=no_node,ncol=no_node)
# p_mat2[lower.tri(p_mat2, diag=FALSE)] <- unlist(pmats[,2])
# p_mat2 <- t(p_mat2)
# diag(p_mat2) <- 1
# p_mat2[lower.tri(p_mat2, diag=FALSE)] <- unlist(pmats[,2])
# p_mat2
# write.table(p_mat2, paste0("full_pmat_term2_untresholded___N125_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
# 
# 
# # Final 718*718 matrixes  per term with f-values
# f_mat2<-matrix(0, nrow=no_node,ncol=no_node)
# f_mat2[lower.tri(f_mat, diag=FALSE)] <- unlist(fmats[,2])
# f_mat2 <- t(f_mat2)
# diag(f_mat2) <- 1
# f_mat2[lower.tri(f_mat2, diag=FALSE)] <- unlist(fmats[,2])
# f_mat2
# write.table(f_mat2, paste0("full_fmat_term", i, "_untresholded___N125_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")




#---------------------------------------------------------------
#------ Select p Value Threshold and Select Final Edges --------
#---------------------------------------------------------------
# 0.05, 0.01, 0.001, 0.0001, 0.00001
thresh = c(0.05, 0.01, 0.001, 0.0001, 0.00001)
sigf<-matrix(0,nrow=718,ncol=718)

for (value in thresh){
pb <- txtProgressBar(1, 32, style = 3) 
for (i in 1:32){
  setTxtProgressBar(pb, i)
  #setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/full_fmat_untresholded___N125_80perc_all")
  pmat = paste("full_pmat_term", i, "_untresholded___N125_80perc_all.csv", sep = "")
  fmat = paste("full_fmat_term", i, "_untresholded___N125_80perc_all.csv", sep = "")
  p_mat <- read.csv(pmat, header=FALSE)
  f_mat <- read.csv(fmat, header=FALSE); f_mat <- as.matrix(f_mat)
  sig<-ifelse(p_mat<=thresh,1,0)
  sigf<-ifelse(p_mat<=thresh,f_mat,0)
  edges<-which(sig==1)
  sigf[edges] <- f_mat[edges]
  write.table(sig, paste0("CVresults_pmat_term",i, "___N125_80perc_all_CV-" ,value, "-LOOCV-157.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  write.table(sigf, paste0("CVresults_fmat_term",i, "___N125_80perc_all_CV-", value, "-LOOCV-157.csv"), row.names=FALSE, col.names=FALSE, sep=",")
}
close(pb)


#---------------------------------------------------------------
#----- Sum/Average FC value across relevant edges per subject --
#---------------------------------------------------------------
CVresults = paste("CVresults_pmat_term2___N125_80perc_all_CV-", value, "-LOOCV-157.csv", sep = "")
sig <- read.csv(CVresults, header=FALSE)

# Mask with relevant edges
edges<-which(sig==1)
mask<-matrix(0,nrow=no_node,ncol=no_node)
mask[edges]<-1

write.table(mask, paste0("mask_CVresults_fmat_term",i, "___N125_80perc_all_CV-", value, "-LOOCV-157.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# Create vectors for training dataset (80% of sample)
# Sum all relevant edges
no_sub<-length(neuralarray_train)/nrow(neuralarray_train)/ncol(neuralarray_train)
train_sum <-matrix(0,nrow=(no_sub),ncol=1)
for(ss in 1:nrow(train_sum))
{ train_sum[ss]<-sum(neuralarray_train[,,ss]*mask)/2
}#; write.csv(train_sum, file = "train_sum.csv")

# # Mean across relevant edges
# train_mean <-matrix(0,nrow=(no_sub),ncol=1)
# for(ss in 1:nrow(train_sum))
# { train_mean[ss]<-mean(train_mats[,,ss]*mask)/2
# } #; write.csv(train_mean, file = "train_mean.csv")

# Create vectors for test dataset (20% of sample)
no_sub_test<-length(neuralarray_test)/nrow(neuralarray_test)/ncol(neuralarray_test)

# Sum all relevant edges
test_sum <-matrix(0,nrow=(no_sub_test),ncol=1)
for(ss in 1:nrow(test_sum))
{ test_sum[ss]<-sum(neuralarray_test[,,ss]*mask)/2
} #; write.csv(test_sum, file = "test_sum.csv")

# # Mean across edges
# test_mean <-matrix(0,nrow=(no_sub_test),ncol=1)
# for(ss in 1:nrow(test_sum))
# { test_mean[ss]<-mean(test_mats[,,ss]*mask)/2
# } #; write.csv(test_mean, file = "test_mean.csv")

# Create vectors for test 2 dataset (20% of sample)
no_sub_test2<-length(neuralarray_test2)/nrow(neuralarray_test2)/ncol(neuralarray_test2)

# Sum all relevant edges
test2_sum <-matrix(0,nrow=(no_sub_test2),ncol=1)
for(ss in 1:nrow(test_sum))
{ test2_sum[ss]<-sum(neuralarray_test2[,,ss]*mask)/2
} #; write.csv(test_sum, file = "test2_sum.csv")



# -------------------------------------------------------- SVM with LOOCV --------------------------------------------------------

#---------------------------------------------------------------
# ------------- Build SVM with 80% of Sample -------------------
#---------------------------------------------------------------
#behavior<-read.csv(("state.csv"),header=FALSE)
#FC<-read.csv(("train_sum_movie_rest.csv"),header=FALSE); colnames(FC) = c("FC")
data_rest=data.frame(FC=train_sum[1:125], behavior=as.factor(df.full$state_rest[1:125]), subjects=as.factor(df.full$subjects[1:125]))
data_movie=data.frame(FC=train_sum[126:250], behavior=df.full$state_movie[1:125], subjects=as.factor(df.full$subjects[1:125]))
dat=rbind(data_rest, data_movie); colnames(dat) <- c("FC", "behavior", "subjects")

# initialize vectors
#no_sub <-nrow(dat)/2
no_sub <- 125
predmovie<-vector(mode="numeric",length=no_sub)
predrest<-vector(mode="numeric",length=no_sub)
fittedmovie<-vector(mode="numeric",length=no_sub)
fittedrest<-vector(mode="numeric",length=no_sub)


print("SVM with LOOCV")
pb <- txtProgressBar(1, no_sub, style = 3) #create progress bar
for(leftout in 1:no_sub)
{
  train_dat <- dat[dat$subjects != leftout, ]
  test_dat <- dat[dat$subjects == leftout, ]
  tuned.out <- tune(svm, behavior ~ ., data = train_dat, kernel="linear", ranges=list(cost=c(0.001, 0.01, 0.1, 1,5,10,100)))
  bestmod=tuned.out$best.model
  ypred <- predict(bestmod, test_dat, type = "response")
  # store results
  fitted <- attributes(predict(bestmod, test_dat, decision.values=TRUE))$decision.values
  predrest[leftout] <- as.numeric(ypred[1])
  predmovie[leftout] <- as.numeric(ypred[2])
  fittedrest[leftout] <- fitted[1,]
  fittedmovie[leftout] <- fitted[2,]
  setTxtProgressBar(pb, leftout)
}
close(pb)

# SVM Results
predictions = c(predrest, predmovie) # rest=2, movie=1
ConfusionTable = table(predictions,dat$behavior)
ROC <- evalmod(scores = predictions, labels = dat$behavior)
ACC <- evalmod(scores = predictions, labels = dat$behavior, mode="basic")
AUC <- auc(ROC)
#fitted = c(fittedrest, fittedmovie)
#rocplot(fitted, dat$behavior, main="Training Data") # create plot

# Save Results
predictions.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__train_predictions.csv", sep = ""); write.csv(predictions, file= predictions.name)
fittedValues.name = paste("term2_N125_80perc_all_CV--", value, "-LOOCV-157__train_fittedValues.csv", sep = ""); write.csv(fitted, file= fittedValues.name)
ConfusionTable.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__train_ConfusionTable.csv", sep = ""); write.csv(ConfusionTable, file= ConfusionTable.name)
AUC.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__train_AUC.csv", sep = ""); write.csv(AUC, file= AUC.name)
ROC.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__ROC_train.png", sep = ""); png(ROC.name, width = 7, height = 4, units = 'in', res = 800); autoplot(ROC); dev.off()
#ACC.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__ACC_train.png", sep = ""); png(ACC.name, width = 14, height = 8, units = 'in', res = 800); autoplot(ACC); dev.off()
#png("term2_N125_80perc_all_CV-0.001-LOOCV-157__ROC_train2.png", width = 5, height = 4, units = 'in', res = 800); rocplot(fitted, dat$behavior, main="Training Data"); dev.off()

# ---------------------------------------Prediction: SVM with left-out sample ----------------------------------------------------

#---------------------------------------------------------------
# ------------- Run SVM model with 20% of Sample ---------------
#---------------------------------------------------------------
#FC<-read.csv(("test_sum_movie_rest.csv"),header=FALSE); colnames(FC) <- c("FC")
dat_rest=data.frame(FC=test_sum[1:32,], behavior=factor(state_rest[126:157,]), subjects=factor(subjects[126:157,], levels = c(1:157)))
dat_movie=data.frame(FC=test_sum[33:64,], behavior=factor(state_movie[126:157,]), subjects=factor(subjects[126:157,], levels = c(1:157)))

data_test <- rbind(dat_rest, dat_movie)

# data_rest=data.frame(FC=train_sum[1:125], behavior=as.factor(df.full$state_rest[1:125]), subjects=as.factor(df.full$subjects[1:125]))
# data_movie=data.frame(FC=train_sum[126:250], behavior=df.full$state_movie[1:125], subjects=as.factor(df.full$subjects[1:125]))
# dat=rbind(data_rest, data_movie); colnames(dat) <- c("FC", "behavior", "subjects")


print("Run SVM model on test dataset (20%)")
tuned.out <- tune(svm, behavior ~ ., data = dat, kernel="linear", ranges=list(cost=c(0.001, 0.01, 0.1, 1,5,10,100)))
bestmod=tuned.out$best.model

# SVM Results
ypred <- predict(bestmod, data_test, type = "response")
ypredictions = as.numeric(ypred)
yfitted <- attributes(predict(bestmod, data_test, decision.values=TRUE))$decision.values # negative values belong to 2, positive to 1
yConfusionTable <- table(ypred, data_test$behavior)
yROC <- evalmod(scores = ypredictions, labels = data_test$behavior)
yACC <- evalmod(scores = ypredictions, labels = data_test$behavior, mode="basic")
yAUC <- auc(yROC)

# Save Results
ypredictions.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__test_predictions.csv", sep = ""); write.csv(ypredictions, file= ypredictions.name)
yfittedValues.name = paste("term2_N125_80perc_all_CV--", value, "-LOOCV-157__test_fittedValues.csv", sep = ""); write.csv(yfitted, file= yfittedValues.name)
yConfusionTable.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__test_ConfusionTable.csv", sep = ""); write.csv(yConfusionTable, file= yConfusionTable.name)
yAUC.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__test_AUC.csv", sep = ""); write.csv(AUC, file= yAUC.name)
yROC.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__ROC_test.png", sep = ""); png(yROC.name, width = 7, height = 4, units = 'in', res = 800); autoplot(ROC); dev.off()
#yACC.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__ACC_test.png", sep = ""); png(yACC.name, width = 14, height = 8, units = 'in', res = 800); autoplot(ACC); dev.off()
#png("term2_N125_80perc_all_CV-0.001-LOOCV-157__ROC_test2.png", width = 5, height = 4, units = 'in', res = 800); rocplot(yfitted, data_test$behavior, main="testing Data"); dev.off()


#---------------------------------------------------------------
# -------- Run SVM model with 20% of Sample & Movie 2 ----------
#---------------------------------------------------------------
#FC<-read.csv(("test_sum_movie_rest.csv"),header=FALSE); colnames(FC) <- c("FC")
dat_rest2=data.frame(FC=test2_sum[1:32,], behavior=factor(state_rest2[105:136,]), subjects=factor(subjects2[105:136,], levels = c(1:157)))
dat_movie2=data.frame(FC=test2_sum[33:64,], behavior=factor(state_movie2[105:136,]), subjects=factor(subjects2[105:136,], levels = c(1:157)))
data_test2 <- rbind(dat_rest2, dat_movie2)

# data_rest=data.frame(FC=train_sum[1:125], behavior=as.factor(df.full$state_rest[1:125]), subjects=as.factor(df.full$subjects[1:125]))
# data_movie=data.frame(FC=train_sum[126:250], behavior=df.full$state_movie[1:125], subjects=as.factor(df.full$subjects[1:125]))
# dat=rbind(data_rest, data_movie); colnames(dat) <- c("FC", "behavior", "subjects")

print("Run SVM model on test dataset (20%)")
tuned.out <- tune(svm, behavior ~ ., data = dat, kernel="linear", ranges=list(cost=c(0.001, 0.01, 0.1, 1,5,10,100)))
bestmod=tuned.out$best.model

# SVM Results
ypred2 <- predict(bestmod, data_test2, type = "response")
ypredictions2 = as.numeric(ypred2)
yfitted2 <- attributes(predict(bestmod, data_test2, decision.values=TRUE))$decision.values # negative values belong to 2, positive to 1
yConfusionTable2 <- table(ypred2, data_test$behavior)
yROC2 <- evalmod(scores = ypredictions2, labels = data_test$behavior)
yACC2 <- evalmod(scores = ypredictions2, labels = data_test$behavior, mode="basic")
yAUC2 <- auc(yROC2)

# Save Results
ypredictions2.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__test_predictions.csv", sep = ""); write.csv(ypredictions2, file= ypredictions.name)
yfittedValues2.name = paste("term2_N125_80perc_all_CV--", value, "-LOOCV-157__test_fittedValues.csv", sep = ""); write.csv(yfitted2, file= yfittedValues.name)
yConfusionTable2.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__test_ConfusionTable.csv", sep = ""); write.csv(yConfusionTable2, file= yConfusionTable2.name)
yAUC2.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__test_AUC.csv", sep = ""); write.csv(yAUC2, file= yAUC.name)
yROC2.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__ROC_test.png", sep = ""); png(yROC2.name, width = 7, height = 4, units = 'in', res = 800); autoplot(ROC); dev.off()
#yACC.name = paste("term2_N125_80perc_all_CV-", value, "-LOOCV-157__ACC_test.png", sep = ""); png(yACC.name, width = 14, height = 8, units = 'in', res = 800); autoplot(ACC); dev.off()
#png("term2_N125_80perc_all_CV-0.001-LOOCV-157__ROC_test2.png", width = 5, height = 4, units = 'in', res = 800); rocplot(yfitted, data_test$behavior, main="testing Data"); dev.off()

}

