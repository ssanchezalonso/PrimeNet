#!/usr/bin/env Rscript
args <- commandArgs()
# print(args)
IterFolder <- args[6]

print("")
print("Starting PRIMENET...")
print("---------------------")
FolderName = paste(" --> Iteration folder name: ", IterFolder,  "...", sep = "")
print(FolderName)
print("")

#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
suppressWarnings(library(hypergeo))
suppressWarnings(library(R.matlab))
suppressWarnings(library(stats))
suppressWarnings(library(traitr))
suppressWarnings(library(aod))
suppressWarnings(library(ggplot2))
suppressWarnings(library(glm2))
suppressWarnings(library(nlme))
suppressWarnings(library(gdata))
suppressWarnings(library(e1071))
suppressWarnings(library(kernlab))
suppressWarnings(library(e1071))
suppressWarnings(library(ISLR))
suppressWarnings(library(RColorBrewer))
suppressWarnings(library(caTools))
suppressWarnings(library(GGally))
suppressWarnings(library(kernlab))
suppressWarnings(library(ISLR))
suppressWarnings(library(ROCR))
suppressWarnings(library(abind))
suppressWarnings(library(precrec))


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
print("Running Permutations baseCode FD=0.25 with null fit tests")

subjects <-read.csv(("subjects.csv"),header=FALSE)
age <-read.csv(("age.csv"),header=FALSE)
sex <-read.csv(("sex.csv"),header=FALSE)
diagnosis <-read.csv(("diagnosis.csv"),header=FALSE)

state_rest <-read.csv(("state_rest.csv"),header=FALSE)
fd_rest <-read.csv(("fd_rest.csv"),header=FALSE, fileEncoding="latin1")
dvarsme_rest <-read.csv(("dvarsme_rest.csv"),header=FALSE, fileEncoding="latin1")

state_movie <-read.csv(("state_movie.csv"),header=FALSE)
fd_movie <-read.csv(("fd_movie.csv"),header=FALSE, fileEncoding="latin1")
dvarsme_movie <-read.csv(("dvarsme_movie.csv"),header=FALSE, fileEncoding="latin1")
df <-read.csv(("rest1_movie1_selection_MatchedDemographics.csv"),header=TRUE)


df.full = data.frame(subjects = subjects, age = age, sex = sex, diagnosis = diagnosis, state_rest = state_rest, 
                     fd_rest = fd_rest, dvarsme_rest = dvarsme_rest, state_movie = state_movie, fd_movie = fd_movie, dvarsme_movie = dvarsme_movie); 
                     colnames(df.full) <- c("subjects", "age", "sex", "diagnosis", "state_rest", "fd_rest", "dvarsme_rest","state_movie", "fd_movie", "dvarsme_movie")

print("Loading FC matrixes for movie scans, please wait...")
neuralarray_movie <-readMat(("fcmatrices_movie.mat"))
neuralarray_movie<-neuralarray_movie[[1]] # dim(neuralarray_movie)
print("Loading FC matrixes for rest scans, please wait...")
neuralarray_rest <-readMat(("fcmatrices_rest.mat"))
neuralarray_rest<-neuralarray_rest[[1]] # dim(neuralarray_rest)

## 80% of the sample size
setwd(file.path(IterFolder))
smp_size <- floor(0.80 * nrow(df))

# Run PRIMENET iteratively
iterations = c(1:1)

for (iter in iterations){
 number.iter = paste("Running PRIMENET iteration ", iter,  "...", sep = "")
 print(number.iter)
 train_ind <- sample(seq_len(nrow(df)), size = smp_size) 
 train <- df[train_ind, ]
 test <- df[-train_ind, ]
 train.id = rownames(train)
 train.id = as.numeric(train.id)
 test.id = rownames(test)
 test.id = as.numeric(test.id)
 
 write.table(train.id, paste0("iter",iter, "___train.id.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 write.table(test.id, paste0("iter",iter, "___test.id.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 
 # select test and train subsets
 neuralarray_movie_train <- neuralarray_movie[,,train.id] 
 neuralarray_movie_test <- neuralarray_movie[,,test.id] 
 neuralarray_rest_train <- neuralarray_rest[,,train.id]
 neuralarray_rest_test <- neuralarray_rest[,,test.id]
 
 neuralarray_train <- abind(neuralarray_rest_train, neuralarray_movie_train) #dim(neuralarray_train)
 neuralarray_test <- abind(neuralarray_rest_test, neuralarray_movie_test) #dim(neuralarray_test)
 train_mats<-neuralarray_train
 test_mats<-neuralarray_test

 #---------------------------------------------------------------
 #------------------------ Load files ---------------------------
 #---------------------------------------------------------------
 rest_data <- data.frame(subjects = factor(subjects[train.id,]), age = age[train.id,], sex = factor(sex[train.id,]), diagnosis = factor(diagnosis[train.id,]),
                         behavior = factor(state_rest[train.id,]), fd = fd_rest[train.id,], dvarsme = dvarsme_rest[train.id,])
 colnames(rest_data) <- c("subjects", "age", "sex", "diagnosis", "task", "fd", "dvarsme")
 
 movie_data <- data.frame(subjects = factor(subjects[train.id,]), age = age[train.id,], sex = factor(sex[train.id,]), diagnosis = factor(diagnosis[train.id,]),
                          behavior = factor(state_movie[train.id,]), fd = fd_movie[train.id,], dvarsme = dvarsme_movie[train.id,]) 
 colnames(movie_data) <- c("subjects", "age", "sex", "diagnosis", "task", "fd", "dvarsme")
 
 train_data <- rbind(rest_data, movie_data)
 write.table(train_data, paste0("iter", iter, "train_data.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 
 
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
 #define data structure
 df.temp = data.frame(FC = vector(mode="numeric", length=nrow(train_vcts)), task = factor(train_data$task), diagnosis = factor(train_data$diagnosis),
                      subjects = factor(train_data$subjects), age = train_data$age, fd = scale(train_data$fd, scale = TRUE),
                      dvarsme = scale(train_data$dvarsme, scale = TRUE)); colnames(df.temp) <- c("FC", "task", "diagnosis", "subjects", "age", "fd", "dvarsme")
 
 write.table(df.temp, paste0("iter", iter, "df.temp.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 
 # -- Original fit model: Initialize vectors to save output, 32 is the number of terms in model
 pmats = matrix(0, nrow=ncol(train_vcts), ncol=32)
 fmats = matrix(0, nrow=ncol(train_vcts), ncol=32)
 pb <- txtProgressBar(1, ncol(train_vcts), style = 3)
 
 print("Running Multi-Level Predictive Model per edge with FD and DVARSme as covariates...")
 for (i in 1:ncol(train_vcts))
 {
   setTxtProgressBar(pb, i)
   df.temp$FC <- train_vcts[,i] # # run GLM
   fit <- lme(FC~task*diagnosis*age*fd*dvarsme, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000))
   result = anova(fit)
   for (k in 1:nrow(result))
   {
     fmats[i,k] <- result[k,3]
     pmats[i,k] <- result[k,4]
   }
 }
 close(pb)
 
 
 # NULLS
 #    fit1 <- lme(FC~1, random=~1|task, data=df.temp, control=(msMaxIter=1000)) ==> WORKS!
 #    fit <- lme(FC~1, random=~1|subjects, data=df.temp, control=(msMaxIter=1000)) ==> DOES NOT CONVERGE
 #    fit2 <- lme(FC~1, random=~1|age, data=df.temp, control=(msMaxIter=1000)) ==> WORKS!
 
 #    fit3 <- lme(FC~1, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000))  ==> WORKS!
 #    fit <- lme(FC~1, random=~1+task|subjects + age, data=df.temp, control=(msMaxIter=1000)) ==> lme cannot handle two crossed random effects, lmer does
 
 # ---> FITS --> RANDOM VS NOT and ORDER OF ENTRY
 #    fit <- lme(FC~task, random=~1|task, data=df.temp, control=(msMaxIter=1000)) ==> DOES NOT CONVERGE
 #    fit4 <- lme(FC~task, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000)) ==> WORKS!
 #    fit5 <- lme(FC~task*age, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000)) ==> WORKS!
 #    fit6 <- lme(FC~age*task, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000)) ==> WORKS!
 #    fit <- lme(FC~task, random=~1+task+age|subjects, data=df.temp, control=(msMaxIter=1000)) ==> DOES NOT CONVERGE

 
 # -- Fit1 : Initialize vectors to save output, 32 is the number of terms in model
 pmats_fit1 = matrix(0, nrow=ncol(train_vcts), ncol=32)
 fmats_fit1 = matrix(0, nrow=ncol(train_vcts), ncol=32)
 result = NULL
 pb <- txtProgressBar(1, ncol(train_vcts), style = 3)
 
 print("Running Multi-Level Predictive Model with fit1 <- lme(FC~1, random=~1|task, data=df.temp, control=(msMaxIter=1000))...")
 for (i in 1:ncol(train_vcts))
 { 
   setTxtProgressBar(pb, i)
   df.temp$FC <- train_vcts[,i] 
   fit1 <- lme(FC~1, random=~1|task, data=df.temp, control=(msMaxIter=1000))
   result = anova(fit1)
   for (k in 1:nrow(result))
   {
     fmats_fit1[i,k] <- result[k,3]
     pmats_fit1[i,k] <- result[k,4]
   }
 }
 close(pb)
 
 
 # -- Fit2 : Initialize vectors to save output, 32 is the number of terms in model
 pmats_fit2 = matrix(0, nrow=ncol(train_vcts), ncol=32)
 fmats_fit2 = matrix(0, nrow=ncol(train_vcts), ncol=32)
 pb <- txtProgressBar(1, ncol(train_vcts), style = 3)
 
 print("Running Multi-Level Predictive Model with fit2 <- lme(FC~1, random=~1|age, data=df.temp, control=(msMaxIter=1000))")
 for (i in 1:ncol(train_vcts))
 { 
   setTxtProgressBar(pb, i)
   df.temp$FC <- train_vcts[,i] 
   fit2 <- lme(FC~1, random=~1|age, data=df.temp, control=(msMaxIter=1000))
   result = anova(fit2)
   for (k in 1:nrow(result))
   {
     fmats_fit2[i,k] <- result[k,3]
     pmats_fit2[i,k] <- result[k,4]
   }
 }
 close(pb)
 
 
 # -- Fit3 : Initialize vectors to save output, 32 is the number of terms in model
 pmats_fit3 = matrix(0, nrow=ncol(train_vcts), ncol=32)
 fmats_fit3 = matrix(0, nrow=ncol(train_vcts), ncol=32)
 result = NULL
 pb <- txtProgressBar(1, ncol(train_vcts), style = 3)
 
 print("Running Multi-Level Predictive Model with fit3 <- lme(FC~1, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000))...")
 for (i in 1:ncol(train_vcts))
 { 
   setTxtProgressBar(pb, i)
   df.temp$FC <- train_vcts[,i] 
   fit3 <- lme(FC~1, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000))
   result = anova(fit3)
   for (k in 1:nrow(result))
   {
     fmats_fit3[i,k] <- result[k,3]
     pmats_fit3[i,k] <- result[k,4]
   }
 }
 close(pb)
 
 # -- Fit4 : Initialize vectors to save output, 32 is the number of terms in model
 pmats_fit4 = matrix(0, nrow=ncol(train_vcts), ncol=32)
 fmats_fit4 = matrix(0, nrow=ncol(train_vcts), ncol=32)
 result = NULL
 pb <- txtProgressBar(1, ncol(train_vcts), style = 3)
 
 print("Running Multi-Level Predictive Model with fit4 -> lme(FC~task, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000))...")
 for (i in 1:ncol(train_vcts))
 { 
   setTxtProgressBar(pb, i)
   df.temp$FC <- train_vcts[,i] 
   fit4 <- lme(FC~task, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000))
   result = anova(fit4)
   for (k in 1:nrow(result))
   {
     fmats_fit4[i,k] <- result[k,3]
     pmats_fit4[i,k] <- result[k,4]
   }
 }
 close(pb)
 

 
 # -- Fit5 : Initialize vectors to save output, 32 is the number of terms in model
 pmats_fit5 = matrix(0, nrow=ncol(train_vcts), ncol=32)
 fmats_fit5 = matrix(0, nrow=ncol(train_vcts), ncol=32)
 result = NULL
 pb <- txtProgressBar(1, ncol(train_vcts), style = 3)
 
 print("Running Multi-Level Predictive Model with fit5 <- lme(FC~task*age, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000))...")
 for (i in 1:ncol(train_vcts))
 { 
   setTxtProgressBar(pb, i)
   df.temp$FC <- train_vcts[,i] 
   fit5 <- lme(FC~task*age, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000))
   result = anova(fit5)
   for (k in 1:nrow(result))
   {
     fmats_fit5[i,k] <- result[k,3]
     pmats_fit5[i,k] <- result[k,4]
   }
 }
 close(pb)
 
 
 # -- Fit6 : Initialize vectors to save output, 32 is the number of terms in model
 pmats_fit6 = matrix(0, nrow=ncol(train_vcts), ncol=32)
 fmats_fit6 = matrix(0, nrow=ncol(train_vcts), ncol=32)
 result = NULL
 pb <- txtProgressBar(1, ncol(train_vcts), style = 3)
 
 print("Running Multi-Level Predictive Model with fit6 <- lme(FC~age*task, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000))...")
 for (i in 1:ncol(train_vcts))
 { 
   setTxtProgressBar(pb, i)
   df.temp$FC <- train_vcts[,i] 
   fit6 <- lme(FC~age*task, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000))
   result = anova(fit6)
   for (k in 1:nrow(result))
   {
     fmats_fit6[i,k] <- result[k,3]
     pmats_fit6[i,k] <- result[k,4]
   }
 }
 close(pb)
 
 #---------------------------------------------------------------
 # ------------ Convert Vectors into Full Matrixes --------------
 #---------------------------------------------------------------
 # Final 718*718 matrices per term with p-values
 p_mat<-matrix(0, nrow=no_node,ncol=no_node)
 for (i in 1:ncol(pmats))
 {
   p_mat[lower.tri(p_mat, diag=FALSE)] <- unlist(pmats[,i])
   p_mat <- t(p_mat)
   diag(p_mat) <- 1
   p_mat[lower.tri(p_mat, diag=FALSE)] <- unlist(pmats[,i])
   p_mat
   write.table(p_mat, paste0("iter", iter, "__full_pmat_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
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
   write.table(f_mat, paste0("iter", iter, "__full_fmat_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 }
 
 
 # --- Fit 1
 p_mat_fit1<-matrix(0, nrow=no_node,ncol=no_node)
 for (i in 1:ncol(pmats))
 {
   p_mat_fit1[lower.tri(p_mat_fit1, diag=FALSE)] <- unlist(pmats_fit1[,i])
   p_mat_fit1 <- t(p_mat_fit1)
   diag(p_mat_fit1) <- 1
   p_mat_fit1[lower.tri(p_mat_fit1, diag=FALSE)] <- unlist(pmats_fit1[,i])
   p_mat_fit1
   write.table(p_mat_fit1, paste0("iter", iter, "__full_pmat_fit1_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 }
 
 # Final 718*718 matrixes  per term with f-values
 f_mat_fit1<-matrix(0, nrow=no_node,ncol=no_node)
 for (i in 1:ncol(fmats_fit1))
 {
   f_mat_fit1[lower.tri(f_mat_fit1, diag=FALSE)] <- unlist(fmats_fit1[,i])
   f_mat_fit1 <- t(f_mat_fit1)
   diag(f_mat_fit1) <- 1
   f_mat_fit1[lower.tri(f_mat_fit1, diag=FALSE)] <- unlist(fmats_fit1[,i])
   f_mat_fit1
   write.table(f_mat_fit1, paste0("iter", iter, "__full_fmat_fit1_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 }
 
 
 # --- Fit 2
 p_mat_fit2<-matrix(0, nrow=no_node,ncol=no_node)
 for (i in 1:ncol(pmats))
 {
   p_mat_fit2[lower.tri(p_mat_fit2, diag=FALSE)] <- unlist(pmats_fit2[,i])
   p_mat_fit2 <- t(p_mat_fit2)
   diag(p_mat_fit2) <- 1
   p_mat_fit2[lower.tri(p_mat_fit2, diag=FALSE)] <- unlist(pmats_fit2[,i])
   p_mat_fit2
   write.table(p_mat_fit2, paste0("iter", iter, "__full_pmat_fit2_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 }
 
 # Final 718*718 matrixes  per term with f-values
 f_mat_fit2<-matrix(0, nrow=no_node,ncol=no_node)
 for (i in 1:ncol(fmats_fit2))
 {
   f_mat_fit2[lower.tri(f_mat_fit2, diag=FALSE)] <- unlist(fmats_fit2[,i])
   f_mat_fit2 <- t(f_mat_fit2)
   diag(f_mat_fit2) <- 1
   f_mat_fit2[lower.tri(f_mat_fit2, diag=FALSE)] <- unlist(fmats_fit2[,i])
   f_mat_fit2
   write.table(f_mat_fit2, paste0("iter", iter, "__full_fmat_fit2_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 }
 
 
 # --- Fit 3
 p_mat_fit3<-matrix(0, nrow=no_node,ncol=no_node)
 for (i in 1:ncol(pmats))
 {
   p_mat_fit3[lower.tri(p_mat_fit3, diag=FALSE)] <- unlist(pmats_fit3[,i])
   p_mat_fit3 <- t(p_mat_fit3)
   diag(p_mat_fit3) <- 1
   p_mat_fit3[lower.tri(p_mat_fit3, diag=FALSE)] <- unlist(pmats_fit3[,i])
   p_mat_fit3
   write.table(p_mat_fit3, paste0("iter", iter, "__full_pmat_fit3_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 }
 
 # Final 718*718 matrixes  per term with f-values
 f_mat_fit3<-matrix(0, nrow=no_node,ncol=no_node)
 for (i in 1:ncol(fmats_fit3))
 {
   f_mat_fit3[lower.tri(f_mat_fit3, diag=FALSE)] <- unlist(fmats_fit3[,i])
   f_mat_fit3 <- t(f_mat_fit3)
   diag(f_mat_fit3) <- 1
   f_mat_fit3[lower.tri(f_mat_fit3, diag=FALSE)] <- unlist(fmats_fit3[,i])
   f_mat_fit3
   write.table(f_mat_fit3, paste0("iter", iter, "__full_fmat_fit3_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 }
 
 
 # --- Fit 4
 p_mat_fit4<-matrix(0, nrow=no_node,ncol=no_node)
 for (i in 1:ncol(pmats))
 {
   p_mat_fit4[lower.tri(p_mat_fit4, diag=FALSE)] <- unlist(pmats_fit4[,i])
   p_mat_fit4 <- t(p_mat_fit4)
   diag(p_mat_fit4) <- 1
   p_mat_fit4[lower.tri(p_mat_fit4, diag=FALSE)] <- unlist(pmats_fit4[,i])
   p_mat_fit4
   write.table(p_mat_fit4, paste0("iter", iter, "__full_pmat_fit4_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 }
 
 # Final 718*718 matrixes  per term with f-values
 f_mat_fit4<-matrix(0, nrow=no_node,ncol=no_node)
 for (i in 1:ncol(fmats_fit4))
 {
   f_mat_fit4[lower.tri(f_mat_fit4, diag=FALSE)] <- unlist(fmats_fit4[,i])
   f_mat_fit4 <- t(f_mat_fit4)
   diag(f_mat_fit4) <- 1
   f_mat_fit4[lower.tri(f_mat_fit4, diag=FALSE)] <- unlist(fmats_fit4[,i])
   f_mat_fit4
   write.table(f_mat_fit4, paste0("iter", iter, "__full_fmat_fit4_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 }
 
 
 
 # --- Fit 5
 p_mat_fit5<-matrix(0, nrow=no_node,ncol=no_node)
 for (i in 1:ncol(pmats))
 {
   p_mat_fit5[lower.tri(p_mat_fit5, diag=FALSE)] <- unlist(pmats_fit5[,i])
   p_mat_fit5 <- t(p_mat_fit5)
   diag(p_mat_fit5) <- 1
   p_mat_fit5[lower.tri(p_mat_fit5, diag=FALSE)] <- unlist(pmats_fit5[,i])
   p_mat_fit5
   write.table(p_mat_fit5, paste0("iter", iter, "__full_pmat_fit5_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 }
 
 # Final 718*718 matrixes  per term with f-values
 f_mat_fit5<-matrix(0, nrow=no_node,ncol=no_node)
 for (i in 1:ncol(fmats_fit5))
 {
   f_mat_fit5[lower.tri(f_mat_fit5, diag=FALSE)] <- unlist(fmats_fit5[,i])
   f_mat_fit5 <- t(f_mat_fit5)
   diag(f_mat_fit5) <- 1
   f_mat_fit5[lower.tri(f_mat_fit5, diag=FALSE)] <- unlist(fmats_fit5[,i])
   f_mat_fit5
   write.table(f_mat_fit5, paste0("iter", iter, "__full_fmat_fit5_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 }
 
 
 # --- Fit 6
 p_mat_fit6<-matrix(0, nrow=no_node,ncol=no_node)
 for (i in 1:ncol(pmats))
 {
   p_mat_fit6[lower.tri(p_mat_fit6, diag=FALSE)] <- unlist(pmats_fit6[,i])
   p_mat_fit6 <- t(p_mat_fit6)
   diag(p_mat_fit6) <- 1
   p_mat_fit6[lower.tri(p_mat_fit6, diag=FALSE)] <- unlist(pmats_fit6[,i])
   p_mat_fit6
   write.table(p_mat_fit6, paste0("iter", iter, "__full_pmat_fit6_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 }
 
 # Final 718*718 matrixes  per term with f-values
 f_mat_fit6<-matrix(0, nrow=no_node,ncol=no_node)
 for (i in 1:ncol(fmats_fit6))
 {
   f_mat_fit6[lower.tri(f_mat_fit6, diag=FALSE)] <- unlist(fmats_fit6[,i])
   f_mat_fit6 <- t(f_mat_fit6)
   diag(f_mat_fit6) <- 1
   f_mat_fit6[lower.tri(f_mat_fit6, diag=FALSE)] <- unlist(fmats_fit6[,i])
   f_mat_fit6
   write.table(f_mat_fit6, paste0("iter", iter, "__full_fmat_fit6_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 }
 
 
 # --- To generate specific matrixes
 # # # Final 718*718 matrices per term with p-values
 #  p_mat2<-matrix(0, nrow=no_node,ncol=no_node)
 #  p_mat2[lower.tri(p_mat2, diag=FALSE)] <- unlist(pmats[,2])
 #  p_mat2 <- t(p_mat2)
 #  diag(p_mat2) <- 1
 #  p_mat2[lower.tri(p_mat2, diag=FALSE)] <- unlist(pmats[,2])
 #  p_mat2
 #  write.table(p_mat2, paste0("full_pmat_term2_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 #  
 #  
 #  # Final 718*718 matrixes  per term with f-values
 #  f_mat2<-matrix(0, nrow=no_node,ncol=no_node)
 #  f_mat2[lower.tri(f_mat2, diag=FALSE)] <- unlist(fmats[,2])
 #  f_mat2 <- t(f_mat2)
 #  diag(f_mat2) <- 1
 #  f_mat2[lower.tri(f_mat2, diag=FALSE)] <- unlist(fmats[,2])
 #  f_mat2
 #  write.table(f_mat2, paste0("full_fmat_term", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 # 
  
  # --- Fit 1: To generate specific matrixes
  # # Final 718*718 matrices per term with p-values
  p_mat2_fit1<-matrix(0, nrow=no_node,ncol=no_node)
  p_mat2_fit1[lower.tri(p_mat2_fit1, diag=FALSE)] <- unlist(pmats_fit1[,2])
  p_mat2_fit1 <- t(p_mat2_fit1)
  diag(p_mat2_fit1) <- 1
  p_mat2_fit1[lower.tri(p_mat2_fit1, diag=FALSE)] <- unlist(pmats_fit1[,2])
  p_mat2_fit1
  write.table(p_mat2_fit1, paste0("full_pmat_term2_fit1_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  
  # Final 718*718 matrixes  per term with f-values
  f_mat2_fit1<-matrix(0, nrow=no_node,ncol=no_node)
  f_mat2_fit1[lower.tri(f_mat2_fit1, diag=FALSE)] <- unlist(fmats_fit1[,2])
  f_mat2_fit1 <- t(f_mat2_fit1)
  diag(f_mat2_fit1) <- 1
  f_mat2_fit1[lower.tri(f_mat2_fit1, diag=FALSE)] <- unlist(fmats_fit1[,2])
  f_mat2_fit1
  write.table(f_mat2_fit1, paste0("full_fmat_term_fit1", i, "_untresholded___N112_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")


 # #---------------------------------------------------------------
 # #------ Select p Value Threshold and Select Final Edges --------
 # #---------------------------------------------------------------
 # 
 # # 0.05, 0.01, 0.001, 0.0001, 0.00001
 # thresh = c(1.90e-07)
 # sigf<-matrix(0,nrow=718,ncol=718)
 # 
 # for (value in thresh){
 #   pb <- txtProgressBar(1, 32, style = 3) 
 #   number.thresh = paste("Running Feature Selection with threshold ", value,  sep = "")
 #   print(number.thresh)
 #   for (i in 1:32){
 #     setTxtProgressBar(pb, i)
 #     pmat = paste("iter", iter, "__full_pmat_term", i, "_untresholded___N112_80perc_all.csv", sep = "")
 #     fmat = paste("iter", iter, "__full_fmat_term", i, "_untresholded___N112_80perc_all.csv", sep = "")
 #     p_mat <- read.csv(pmat, header=FALSE)
 #     f_mat <- read.csv(fmat, header=FALSE); f_mat <- as.matrix(f_mat)
 #     sig<-ifelse(p_mat<=value,1,0)
 #     sigf<-ifelse(p_mat<=value,f_mat,0)
 #     edges<-which(sig==1)
 #     sigf[edges] <- f_mat[edges]
 #     write.table(sig, paste0("iter", iter, "__CVresults_pmat_term",i, "___N112_80perc_all_CV-" ,value, "-LOOCV-141.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 #     write.table(sigf, paste0("iter", iter, "__CVresults_fmat_term",i, "___N112_80perc_all_CV-", value, "-LOOCV-141.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 #   }
 #   close(pb)
 #   
 #   
 #   #---------------------------------------------------------------
 #   #----- Sum/Average FC value across relevant edges per subject --
 #   #---------------------------------------------------------------
 #   fixed.effects = c(2)
 #   for (term in fixed.effects ){
 #     number.task = paste("Calculating FC Summary Feature for term ", term,  sep = "")
 #     print(number.task)
 #     CVresults = paste("iter", iter, "__CVresults_pmat_term", term, "___N112_80perc_all_CV-", value, "-LOOCV-141.csv", sep = "")
 #     sig <- read.csv(CVresults, header=FALSE)
 #     
 #     # Mask with relevant edges
 #     edges<-which(sig==1)
 #     mask<-matrix(0,nrow=no_node,ncol=no_node)
 #     mask[edges]<-1
 # 
 #     #  Create vectors for training dataset (80% of sample)
 #     # Sum all relevant edges for REST scans
 #     no_sub<-length(neuralarray_rest_train)/nrow(neuralarray_rest_train)/ncol(neuralarray_rest_train)
 #     train_sum_rest <-matrix(0,nrow=(no_sub),ncol=1)
 #     for(ss in 1:nrow(train_sum_rest))
 #     { train_sum_rest[ss]<-sum(neuralarray_rest_train[,,ss]*mask)/2
 #     }; write.csv(train_sum_rest, file = "train_sum_rest.csv")
 #     
 #     
 #     # Sum all relevant edges for MOVIE scans
 #     no_sub<-length(neuralarray_movie_train)/nrow(neuralarray_movie_train)/ncol(neuralarray_movie_train)
 #     train_sum_movie <-matrix(0,nrow=(no_sub),ncol=1)
 #     for(ss in 1:nrow(train_sum_movie))
 #     { train_sum_movie[ss]<-sum(neuralarray_movie_train[,,ss]*mask)/2
 #     }; write.csv(train_sum_movie, file = "train_sum_movie.csv")
 #     
 #     
 #     # Create vectors for test dataset (20% of sample)
 #     no_sub_test<-length(neuralarray_rest_test)/nrow(neuralarray_rest_test)/ncol(neuralarray_rest_test)
 #     test_sum_rest <-matrix(0,nrow=(no_sub_test),ncol=1)
 #     for(ss in 1:nrow(test_sum_rest))
 #     { test_sum_rest[ss]<-sum(neuralarray_rest_test[,,ss]*mask)/2
 #     }; write.csv(test_sum_rest, file = "test_sum_rest.csv")
 #     
 #     
 #     # Sum all relevant edges for MOVIE scans
 #     no_sub_test<-length(neuralarray_movie_test)/nrow(neuralarray_movie_test)/ncol(neuralarray_movie_test)
 #     test_sum_movie <-matrix(0,nrow=(no_sub_test),ncol=1)
 #     for(ss in 1:nrow(test_sum_movie))
 #     { test_sum_movie[ss]<-sum(neuralarray_movie_test[,,ss]*mask)/2
 #     }; write.csv(test_sum_movie, file = "test_sum_movie.csv")
 # 
 #     
 #     
 #     # -------------------------------------------------------- SVM with LOOCV --------------------------------------------------------
 #     
 #     #---------------------------------------------------------------
 #     # ------------- Build SVM with 80% of Sample -------------------
 #     #---------------------------------------------------------------
 #     data_rest=data.frame(FC=train_sum_rest, behavior=as.factor(df.full$state_rest[train.id]), subjects=factor(df.full$subjects[train.id], levels = c(1:141)))
 #     data_movie=data.frame(FC=train_sum_movie, behavior=as.factor(df.full$state_movie[train.id]), subjects=factor(df.full$subjects[train.id], levels = c(1:141)))
 #     dat=rbind(data_rest, data_movie); colnames(dat) <- c("FC", "behavior", "subjects")
 #     write.table(dat, paste0("iter", iter, "__SVM_data_train.csv"), row.names=FALSE, col.names=TRUE, sep=",")
 #     
 #  
 #     # initialize vectors
 #     #no_sub <-nrow(dat)/2
 #     no_sub = length(train.id)
 #     predmovie<-vector(mode="numeric",length=no_sub)
 #     predrest<-vector(mode="numeric",length=no_sub)
 #     fittedmovie<-vector(mode="numeric",length=no_sub)
 #     fittedrest<-vector(mode="numeric",length=no_sub)
 #     
 #     
 #     print("Running LOOCV SVM with Training data")
 #     pb <- txtProgressBar(1, no_sub, style = 3) #create progress bar
 # 
 #     for(sub in 1:no_sub)
 #     {
 #       leftout = dat$subjects[sub]
 #       train_dat <- dat[dat$subjects != leftout, ]
 #       test_dat <- dat[dat$subjects == leftout, ]
 #       tuned.out <- tune(svm, behavior ~ ., data = train_dat, kernel="linear", ranges=list(cost=c(0.001, 0.01, 0.1, 1,5,10,100)))
 #       bestmod=tuned.out$best.model
 #       ypred <- predict(bestmod, test_dat, type = "response")
 #       # store results
 #       fitted <- attributes(predict(bestmod, test_dat, decision.values=TRUE))$decision.values
 #       predrest[sub] <- as.numeric(ypred[1])
 #       predmovie[sub] <- as.numeric(ypred[2])
 #       fittedrest[sub] <- fitted[1,]
 #       fittedmovie[sub] <- fitted[2,]
 #       setTxtProgressBar(pb, sub)
 #     }
 #    close(pb)
 #     
 #     # SVM Results
 #     predictions = c(predrest, predmovie) # rest=2, movie=1
 #     ConfusionTable = table(predictions,dat$behavior)
 #     ROC <- evalmod(scores = predictions, labels = dat$behavior)
 #     ACC <- evalmod(scores = predictions, labels = dat$behavior, mode="basic")
 #     AUC <- auc(ROC)
 #     fitted = c(fittedrest, fittedmovie)
 #     #rocplot(fitted, dat$behavior, main="Training Data") # create plot
 #     
 #     # Save Results
 #     predictions.name = paste("iter", iter, "__term", term, "_N112_80perc_all_CV-", value, "-LOOCV-141__train_predictions.csv", sep = ""); write.csv(predictions, file= predictions.name)
 #     fittedValues.name = paste("iter", iter, "__term", term, "_N112_80perc_all_CV--", value, "-LOOCV-141__train_fittedValues.csv", sep = ""); write.csv(fitted, file= fittedValues.name)
 #     ConfusionTable.name = paste("iter", iter, "__term", term, "N112_80perc_all_CV-", value, "-LOOCV-141__train_ConfusionTable.csv", sep = ""); write.csv(ConfusionTable, file= ConfusionTable.name)
 #     AUC.name = paste("iter", iter, "__term", term, "N112_80perc_all_CV-", value, "-LOOCV-141__train_AUC.csv", sep = ""); write.csv(AUC, file= AUC.name)
 #     # ROC.name = paste("iter", iter, "__term", term, "N112_80perc_all_CV-", value, "-LOOCV-141__ROC_train.png", sep = ""); png(ROC.name, width = 7, height = 4, units = 'in', res = 800); autoplot(ROC); dev.off()
 #     # ROC.name = paste("iter", iter, "__term", term, "N112_80perc_all_CV-", value, "-LOOCV-141__ROC_train.pdf", sep = ""); pdf(ROC.name, width = 8, height = 3); autoplot(ROC); dev.off()
 #     # ACC.name = paste("iter", iter, "__term", term, "N112_80perc_all_CV-", value, "-LOOCV-141__ACC_train.png", sep = ""); png(ACC.name, width = 14, height = 8, units = 'in', res = 800); autoplot(ACC); dev.off()
 #     # ACC.name = paste("iter", iter, "__term", term, "N112_80perc_all_CV-", value, "-LOOCV-141__ACC_train.pdf", sep = ""); pdf(ACC.name, width = 16, height = 8); autoplot(ACC); dev.off()
 #     # png("term2_N112_80perc_all_CV-0.001-LOOCV-141__ROC_train2.png", width = 5, height = 4, units = 'in', res = 800); rocplot(fitted, dat$behavior, main="Training Data"); dev.off()
 #     
 # 
 #          
 #     # ---------------------------------------Prediction: SVM with left-out sample ----------------------------------------------------
 #     
 #     #---------------------------------------------------------------
 #     # ------------- Run SVM model with 20% of Sample ---------------
 #     #---------------------------------------------------------------
 #     #FC<-read.csv(("test_sum_movie_rest.csv"),header=FALSE); colnames(FC) <- c("FC")
 #     dat_rest=data.frame(FC=test_sum_rest, behavior=as.factor(df.full$state_rest[test.id]), subjects=factor(df.full$subjects[test.id], levels = c(1:141)))
 #     dat_movie=data.frame(FC=test_sum_movie, behavior=df.full$state_movie[test.id], subjects=factor(df.full$subjects[test.id], levels = c(1:141)))
 #     data_test <- rbind(dat_rest, dat_movie); colnames(dat) <- c("FC", "behavior", "subjects")
 #     
 #     write.table(data_test, paste0("iter", iter, "__SVM_data_test.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 #     
 #    
 #     # data_rest=data.frame(FC=train_sum[train.id], behavior=as.factor(df.full$state_rest[train.id]), subjects=as.factor(df.full$subjects[train.id]))
 #     # data_movie=data.frame(FC=train_sum[test.id], behavior=df.full$state_movie[train.id], subjects=as.factor(df.full$subjects[train.id]))
 #     # dat=rbind(data_rest, data_movie); colnames(dat) <- c("FC", "behavior", "subjects")
 #     
 #     print("Running SVM Model on Test data...")
 #     tuned.out <- tune(svm, behavior ~ ., data = dat, kernel="linear", ranges=list(cost=c(0.001, 0.01, 0.1, 1,5,10,100)))
 #     bestmod=tuned.out$best.model
 #     
 #     # SVM Results
 #     ypred <- predict(bestmod, data_test, type = "response")
 #     ypredictions = as.numeric(ypred)
 #     yfitted <- attributes(predict(bestmod, data_test, decision.values=TRUE))$decision.values # negative values belong to 2, positive to 1
 #     yConfusionTable <- table(ypred, data_test$behavior)
 #     yROC <- evalmod(scores = ypredictions, labels = data_test$behavior)
 #     yACC <- evalmod(scores = ypredictions, labels = data_test$behavior, mode="basic")
 #     yAUC <- auc(yROC)
 #     
 #     # Save Results
 #     ypredictions.name = paste("iter", iter, "__term", term, "N112_80perc_all_CV-", value, "-LOOCV-141__test_predictions.csv", sep = ""); write.csv(ypredictions, file= ypredictions.name)
 #     yfittedValues.name = paste("iter", iter, "__term", term, "N112_80perc_all_CV--", value, "-LOOCV-141__test_fittedValues.csv", sep = ""); write.csv(yfitted, file= yfittedValues.name)
 #     yConfusionTable.name = paste("iter", iter, "__term", term, "N112_80perc_all_CV-", value, "-LOOCV-141__test_ConfusionTable.csv", sep = ""); write.csv(yConfusionTable, file= yConfusionTable.name)
 #     yAUC.name = paste("iter", iter, "__term", term, "N112_80perc_all_CV-", value, "-LOOCV-141__test_AUC.csv", sep = ""); write.csv(yAUC, file= yAUC.name)
 #     # yROC.name = paste("iter", iter, "__term", term, "N112_80perc_all_CV-", value, "-LOOCV-141__ROC_test.png", sep = ""); png(yROC.name, width = 7, height = 4, units = 'in', res = 800); autoplot(yROC); dev.off()
 #     # yROC.name = paste("iter", iter, "__term", term, "N112_80perc_all_CV-", value, "-LOOCV-141__ROC_test.pdf", sep = ""); pdf(yROC.name, width = 8, height = 3); autoplot(yROC); dev.off()
 #     # yACC.name = paste("iter", iter, "__term", term, "N112_80perc_all_CV-", value, "-LOOCV-141__ACC_test.png", sep = ""); png(yACC.name, width = 14, height = 8, units = 'in', res = 800); autoplot(yACC); dev.off()
 #     # yACC.name = paste("iter", iter, "__term", term, "N112_80perc_all_CV-", value, "-LOOCV-141__ACC_test.pdf", sep = ""); pdf(yACC.name, width = 16, height = 8); autoplot(yACC); dev.off()
 #     #png("term2_N112_80perc_all_CV-0.001-LOOCV-141__ROC_test2.png", width = 5, height = 4, units = 'in', res = 800); rocplot(yfitted, data_test$behavior, main="testing Data"); dev.off()
 #    }
 #   iteration.completed = paste("PRIMENET iteration ", iter, " finished",  sep = "")
 #   print(iteration.completed)
 #   print("------------------------------------------------------------------------")
 # }
 print("PRIMENET successfully completed")
}
 
