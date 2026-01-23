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
print("Running Permutations baseCode FD=0.20")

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
 
 
 #initialize vectors to save output, 32 is the number of terms in model
 pmats = matrix(0, nrow=ncol(train_vcts), ncol=32)
 fmats = matrix(0, nrow=ncol(train_vcts), ncol=32)
 # set progress bar
 pb <- txtProgressBar(1, ncol(train_vcts), style = 3)
 
 #print("Running Multi-Level Predictive Model per edge...")
 # for (i in 1:ncol(train_vcts))
 # { 
 #   setTxtProgressBar(pb, i)
 #   df.temp$FC <- train_vcts[,i] # # run GLM
 #   fit <- lme(FC~task*diagnosis*age*fd*dvarsme, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000))
 #   result = anova(fit)
 #   for (k in 1:nrow(result))
 #   {
 #     fmats[i,k] <- result[k,3]
 #     pmats[i,k] <- result[k,4]
 #   }
 # }
 # close(pb)
 
 print("Running Multi-Level Predictive Model per edge with FD and DVARSme as...")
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
   write.table(p_mat, paste0("iter", iter, "__full_pmat_term", i, "_untresholded___N100_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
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
   write.table(f_mat, paste0("iter", iter, "__full_fmat_term", i, "_untresholded___N100_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 }
 
 # # To generate specific matrixes
 # # Final 718*718 matrices per term with p-values
 # p_mat2<-matrix(0, nrow=no_node,ncol=no_node)
 # p_mat2[lower.tri(p_ma2t, diag=FALSE)] <- unlist(pmats[,2])
 # p_mat2 <- t(p_mat2)
 # diag(p_mat2) <- 1
 # p_mat2[lower.tri(p_mat2, diag=FALSE)] <- unlist(pmats[,2])
 # p_mat2
 # write.table(p_mat2, paste0("full_pmat_term2_untresholded___N100_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 # 
 # 
 # # Final 718*718 matrixes  per term with f-values
 # f_mat2<-matrix(0, nrow=no_node,ncol=no_node)
 # f_mat2[lower.tri(f_mat, diag=FALSE)] <- unlist(fmats[,2])
 # f_mat2 <- t(f_mat2)
 # diag(f_mat2) <- 1
 # f_mat2[lower.tri(f_mat2, diag=FALSE)] <- unlist(fmats[,2])
 # f_mat2
 # write.table(f_mat2, paste0("full_fmat_term", i, "_untresholded___N100_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 
 
 #---------------------------------------------------------------
 #------ Select p Value Threshold and Select Final Edges --------
 #---------------------------------------------------------------
 
# 1.90e-07, 0.05, 0.01, 0.001, 0.0000003
 thresh = c(1.90e-07, 1.91e-07, 1.92e-07, 1.93e-07, 1.94e-07, 1.95e-07, 1.96e-07, 1.97e-07, 1.98e-07, 1.99e-07, 2.00e-07, 2.01e-07, 2.02e-07, 2.03e-07, 2.04e-07, 2.05e-07, 2.06e-07, 2.07e-07, 2.08e-07, 2.09e-07, 2.10e-07,
             2.11e-07, 2.12e-07, 2.13e-07, 2.14e-07, 2.15e-07, 2.16e-07, 2.17e-07, 2.18e-07, 2.19e-07, 2.20e-07, 2.21e-07, 2.22e-07, 2.23e-07, 2.24e-07, 2.25e-07, 2.26e-07, 2.27e-07, 2.28e-07, 2.29e-07, 2.30e-07, 2.31e-07,
             2.32e-07, 2.33e-07, 2.34e-07, 2.35e-07, 2.36e-07, 2.37e-07, 2.38e-07, 2.39e-07, 2.40e-07, 2.41e-07, 2.42e-07, 2.43e-07, 2.44e-07, 2.45e-07, 2.46e-07, 2.47e-07, 2.48e-07, 2.49e-07, 2.50e-07, 2.51e-07, 2.52e-07,
             2.53e-07, 2.54e-07, 2.55e-07, 2.56e-07, 2.57e-07, 2.58e-07, 2.59e-07, 2.60e-07, 2.61e-07, 2.62e-07, 2.63e-07, 2.64e-07, 2.65e-07, 2.66e-07, 2.67e-07, 2.68e-07, 2.69e-07, 2.70e-07, 2.71e-07, 2.72e-07, 2.73e-07,
             2.74e-07, 2.75e-07, 2.76e-07, 2.77e-07, 2.78e-07, 2.79e-07, 2.80e-07, 2.81e-07, 2.82e-07, 2.83e-07, 2.84e-07, 2.85e-07, 2.86e-07, 2.87e-07, 2.88e-07, 2.89e-07, 2.90e-07, 2.91e-07, 2.92e-07, 2.93e-07, 2.94e-07,
             2.95e-07, 2.96e-07, 2.97e-07, 2.98e-07, 2.99e-07, 3.00e-07, 4.00e-07, 5.00e-07, 6.00e-07, 7.00e-07, 8.00e-07, 9.00e-07, 1.00e-06, 1.10e-06, 1.20e-06, 1.30e-06, 1.40e-06, 1.50e-06, 1.60e-06, 1.70e-06, 1.80e-06, 1.90e-06, 2.00e-06, 2.10e-06, 2.20e-06, 2.30e-06,
             2.40e-06, 2.50e-06, 2.60e-06, 2.70e-06, 2.80e-06, 2.90e-06, 3.00e-06, 3.10e-06, 3.20e-06, 3.30e-06, 3.40e-06, 3.50e-06, 3.60e-06, 3.70e-06, 3.80e-06, 3.90e-06, 4.00e-06, 4.10e-06, 4.20e-06, 4.30e-06, 4.40e-06,
             4.50e-06, 4.60e-06, 4.70e-06, 4.80e-06, 4.90e-06, 5.00e-06, 5.10e-06, 5.20e-06, 5.30e-06, 5.40e-06, 5.50e-06, 5.60e-06, 5.70e-06, 5.80e-06, 5.90e-06, 6.00e-06, 6.10e-06, 6.20e-06, 6.30e-06, 6.40e-06, 6.50e-06,
             6.60e-06, 6.70e-06, 6.80e-06, 6.90e-06, 7.00e-06, 7.10e-06, 7.20e-06, 7.30e-06, 7.40e-06, 7.50e-06, 7.60e-06, 7.70e-06, 7.80e-06, 7.90e-06, 8.00e-06, 8.10e-06, 8.20e-06, 8.30e-06, 8.40e-06, 8.50e-06, 8.60e-06,
             8.70e-06, 8.80e-06, 8.90e-06, 9.00e-06, 9.10e-06, 9.20e-06, 9.30e-06, 9.40e-06, 9.50e-06, 9.60e-06, 9.70e-06, 9.80e-06, 9.90e-06, 1.00e-05, 1.01e-05, 1.02e-05, 1.03e-05, 1.04e-05, 1.05e-05, 1.06e-05, 1.07e-05,
             1.08e-05, 1.09e-05, 1.10e-05, 1.11e-05, 1.12e-05, 1.13e-05, 1.14e-05, 1.15e-05, 1.16e-05, 1.17e-05, 1.18e-05, 1.19e-05, 1.20e-05, 1.21e-05, 1.22e-05, 1.23e-05, 1.24e-05, 1.25e-05, 1.26e-05, 1.27e-05, 1.28e-05,
             1.29e-05, 1.30e-05, 1.31e-05, 1.32e-05, 1.33e-05, 1.34e-05, 1.35e-05, 1.36e-05, 1.37e-05, 1.38e-05, 1.39e-05, 1.40e-05, 1.41e-05, 1.42e-05, 1.43e-05, 1.44e-05, 1.45e-05, 1.46e-05, 1.47e-05, 1.48e-05, 1.49e-05,
             1.50e-05, 1.51e-05, 1.52e-05, 1.53e-05, 1.54e-05, 1.55e-05, 1.56e-05, 1.57e-05, 1.58e-05, 1.59e-05, 1.60e-05, 1.61e-05, 1.62e-05, 1.63e-05, 1.64e-05, 1.65e-05, 1.66e-05, 1.67e-05, 1.68e-05, 1.69e-05, 1.70e-05,
             1.71e-05, 1.72e-05, 1.73e-05, 1.74e-05, 1.75e-05, 1.76e-05, 1.77e-05, 1.78e-05, 1.79e-05, 1.80e-05, 1.81e-05, 1.82e-05, 1.83e-05, 1.84e-05, 1.85e-05, 1.86e-05, 1.87e-05, 1.88e-05, 1.89e-05, 1.90e-05, 1.91e-05,
             1.92e-05, 1.93e-05, 1.94e-05, 1.95e-05, 1.96e-05, 1.97e-05, 1.98e-05, 1.99e-05, 2.00e-05, 2.01e-05, 2.02e-05, 2.03e-05, 2.04e-05, 2.05e-05, 2.06e-05, 2.07e-05, 2.08e-05, 2.09e-05, 2.10e-05, 2.11e-05, 2.12e-05,
             2.13e-05, 2.14e-05, 2.15e-05, 2.16e-05, 2.17e-05, 2.18e-05, 2.19e-05, 2.20e-05, 2.21e-05, 2.22e-05, 2.23e-05, 2.24e-05, 2.25e-05, 2.26e-05, 2.27e-05, 2.28e-05, 2.29e-05, 2.30e-05, 2.31e-05, 2.32e-05, 2.33e-05,
             2.34e-05, 2.35e-05, 2.36e-05, 2.37e-05, 2.38e-05, 2.39e-05, 2.40e-05, 2.41e-05, 2.42e-05, 2.43e-05, 2.44e-05, 2.45e-05, 2.46e-05, 2.47e-05, 2.48e-05, 2.49e-05, 2.50e-05, 2.51e-05, 2.52e-05, 2.53e-05, 2.54e-05,
             2.55e-05, 2.56e-05, 2.57e-05, 2.58e-05, 2.59e-05, 2.60e-05, 2.61e-05, 2.62e-05, 2.63e-05, 2.64e-05, 2.65e-05, 2.66e-05, 2.67e-05, 2.68e-05, 2.69e-05, 2.70e-05, 2.71e-05, 2.72e-05, 2.73e-05, 2.74e-05, 2.75e-05,
             2.76e-05, 2.77e-05, 2.78e-05, 2.79e-05, 2.80e-05, 2.81e-05, 2.82e-05, 2.83e-05, 2.84e-05, 2.85e-05, 2.86e-05, 2.87e-05, 2.88e-05, 2.89e-05, 2.90e-05, 2.91e-05, 2.92e-05, 2.93e-05, 2.94e-05, 2.95e-05, 2.96e-05,
             2.97e-05, 2.98e-05, 2.99e-05, 3.00e-05, 3.01e-05, 3.02e-05, 3.03e-05, 3.04e-05, 3.05e-05, 3.06e-05, 3.07e-05, 3.08e-05, 3.09e-05, 3.10e-05, 3.11e-05, 3.12e-05, 3.13e-05, 3.14e-05, 3.15e-05, 3.16e-05, 3.17e-05,
             3.18e-05, 3.19e-05, 3.20e-05, 3.21e-05, 3.22e-05, 3.23e-05, 3.24e-05, 3.25e-05, 3.26e-05, 3.27e-05, 3.28e-05, 3.29e-05, 3.30e-05, 3.31e-05, 3.32e-05, 3.33e-05, 3.34e-05, 3.35e-05, 3.36e-05, 3.37e-05, 3.38e-05,
             3.39e-05, 3.40e-05, 3.41e-05, 3.42e-05, 3.43e-05, 3.44e-05, 3.45e-05, 3.46e-05, 3.47e-05, 3.48e-05, 3.49e-05, 3.50e-05, 3.51e-05, 3.52e-05, 3.53e-05, 3.54e-05, 3.55e-05, 3.56e-05, 3.57e-05, 3.58e-05, 3.59e-05,
             3.60e-05, 3.61e-05, 3.62e-05, 3.63e-05, 3.64e-05, 3.65e-05, 3.66e-05, 3.67e-05, 3.68e-05, 3.69e-05, 3.70e-05, 3.71e-05, 3.72e-05, 3.73e-05, 3.74e-05, 3.75e-05, 3.76e-05, 3.77e-05, 3.78e-05, 3.79e-05, 3.80e-05,
             3.81e-05, 3.82e-05, 3.83e-05, 3.84e-05, 3.85e-05, 3.86e-05, 3.87e-05, 3.88e-05, 3.89e-05, 3.90e-05, 3.91e-05, 3.92e-05, 3.93e-05, 3.94e-05, 3.95e-05, 3.96e-05, 3.97e-05, 3.98e-05, 3.99e-05, 4.00e-05, 4.01e-05,
             4.02e-05, 4.03e-05, 4.04e-05, 4.05e-05, 4.06e-05, 4.07e-05, 4.08e-05, 4.09e-05, 4.10e-05, 4.11e-05, 4.12e-05, 4.13e-05, 4.14e-05, 4.15e-05, 4.16e-05, 4.17e-05, 4.18e-05, 4.19e-05, 4.20e-05, 4.21e-05, 4.22e-05,
             4.23e-05, 4.24e-05, 4.25e-05, 4.26e-05, 4.27e-05, 4.28e-05, 4.29e-05, 4.30e-05, 4.31e-05, 4.32e-05, 4.33e-05, 4.34e-05, 4.35e-05, 4.36e-05, 4.37e-05, 4.38e-05, 4.39e-05, 4.40e-05, 4.41e-05, 4.42e-05, 4.43e-05,
             4.44e-05, 4.45e-05, 4.46e-05, 4.47e-05, 4.48e-05, 4.49e-05, 4.50e-05, 4.51e-05, 4.52e-05, 4.53e-05, 4.54e-05, 4.55e-05, 4.56e-05, 4.57e-05, 4.58e-05, 4.59e-05, 4.60e-05, 4.61e-05, 4.62e-05, 4.63e-05, 4.64e-05,
             4.65e-05, 4.66e-05, 4.67e-05, 4.68e-05, 4.69e-05, 4.70e-05, 4.71e-05, 4.72e-05, 4.73e-05, 4.74e-05, 4.75e-05, 4.76e-05, 4.77e-05, 4.78e-05, 4.79e-05, 4.80e-05, 4.81e-05, 4.82e-05, 4.83e-05, 4.84e-05, 4.85e-05,
             4.86e-05, 4.87e-05, 4.88e-05, 4.89e-05, 4.90e-05, 4.91e-05, 4.92e-05, 4.93e-05, 4.94e-05, 4.95e-05, 4.96e-05, 4.97e-05, 4.98e-05, 4.99e-05, 5.00e-05, 5.01e-05, 5.02e-05, 5.03e-05, 5.04e-05, 5.05e-05, 5.06e-05,
             5.07e-05, 5.08e-05, 5.09e-05, 5.10e-05, 5.11e-05, 5.12e-05, 5.13e-05, 5.14e-05, 5.15e-05, 5.16e-05, 5.17e-05, 5.18e-05, 5.19e-05, 5.20e-05, 5.21e-05, 5.22e-05, 5.23e-05, 5.24e-05, 5.25e-05, 5.26e-05, 5.27e-05,
             5.28e-05, 5.29e-05, 5.30e-05, 5.31e-05, 5.32e-05, 5.33e-05, 5.34e-05, 5.35e-05, 5.36e-05, 5.37e-05, 5.38e-05, 5.39e-05, 5.40e-05, 5.41e-05, 5.42e-05, 5.43e-05, 5.44e-05, 5.45e-05, 5.46e-05, 5.47e-05, 5.48e-05,
             5.49e-05, 5.50e-05, 5.51e-05, 5.52e-05, 5.53e-05, 5.54e-05, 5.55e-05, 5.56e-05, 5.57e-05, 5.58e-05, 5.59e-05, 5.60e-05, 5.61e-05, 5.62e-05, 5.63e-05, 5.64e-05, 5.65e-05, 5.66e-05, 5.67e-05, 5.68e-05, 5.69e-05,
             5.70e-05, 5.71e-05, 5.72e-05, 5.73e-05, 5.74e-05, 5.75e-05, 5.76e-05, 5.77e-05, 5.78e-05, 5.79e-05, 5.80e-05, 5.81e-05, 5.82e-05, 5.83e-05, 5.84e-05, 5.85e-05, 5.86e-05, 5.87e-05, 5.88e-05, 5.89e-05, 5.90e-05,
             5.91e-05, 5.92e-05, 5.93e-05, 5.94e-05, 5.95e-05, 5.96e-05, 5.97e-05, 5.98e-05, 5.99e-05, 6.00e-05, 6.01e-05, 6.02e-05, 6.03e-05, 6.04e-05, 6.05e-05, 6.06e-05, 6.07e-05, 6.08e-05, 6.09e-05, 6.10e-05, 6.11e-05,
             6.12e-05, 6.13e-05, 6.14e-05, 6.15e-05, 6.16e-05, 6.17e-05, 6.18e-05, 6.19e-05, 6.20e-05, 6.21e-05, 6.22e-05, 6.23e-05, 6.24e-05, 6.25e-05, 6.26e-05, 6.27e-05, 6.28e-05, 6.29e-05, 6.30e-05, 6.31e-05, 6.32e-05,
             6.33e-05, 6.34e-05, 6.35e-05, 6.36e-05, 6.37e-05, 6.38e-05, 6.39e-05, 6.40e-05, 6.41e-05, 6.42e-05, 6.43e-05, 6.44e-05, 6.45e-05, 6.46e-05, 6.47e-05, 6.48e-05, 6.49e-05, 6.50e-05, 6.51e-05, 6.52e-05, 6.53e-05,
             6.54e-05, 6.55e-05, 6.56e-05, 6.57e-05, 6.58e-05, 6.59e-05, 6.60e-05, 6.61e-05, 6.62e-05, 6.63e-05, 6.64e-05, 6.65e-05, 6.66e-05, 6.67e-05, 6.68e-05, 6.69e-05, 6.70e-05, 6.71e-05, 6.72e-05, 6.73e-05, 6.74e-05,
             6.75e-05, 6.76e-05, 6.77e-05, 6.78e-05, 6.79e-05, 6.80e-05, 6.81e-05, 6.82e-05, 6.83e-05, 6.84e-05, 6.85e-05, 6.86e-05, 6.87e-05, 6.88e-05, 6.89e-05, 6.90e-05, 6.91e-05, 6.92e-05, 6.93e-05, 6.94e-05, 6.95e-05,
             6.96e-05, 6.97e-05, 6.98e-05, 6.99e-05, 7.00e-05, 7.01e-05, 7.02e-05, 7.03e-05, 7.04e-05, 7.05e-05, 7.06e-05, 7.07e-05, 7.08e-05, 7.09e-05, 7.10e-05, 7.11e-05, 7.12e-05, 7.13e-05, 7.14e-05, 7.15e-05, 7.16e-05,
             7.17e-05, 7.18e-05, 7.19e-05, 7.20e-05, 7.21e-05, 7.22e-05, 7.23e-05, 7.24e-05, 7.25e-05, 7.26e-05, 7.27e-05, 7.28e-05, 7.29e-05, 7.30e-05, 7.31e-05, 7.32e-05, 7.33e-05, 7.34e-05, 7.35e-05, 7.36e-05, 7.37e-05,
             7.38e-05, 7.39e-05, 7.40e-05, 7.41e-05, 7.42e-05, 7.43e-05, 7.44e-05, 7.45e-05, 7.46e-05, 7.47e-05, 7.48e-05, 7.49e-05, 7.50e-05, 7.51e-05, 7.52e-05, 7.53e-05, 7.54e-05, 7.55e-05, 7.56e-05, 7.57e-05, 7.58e-05,
             7.59e-05, 7.60e-05, 7.61e-05, 7.62e-05, 7.63e-05, 7.64e-05, 7.65e-05, 7.66e-05, 7.67e-05, 7.68e-05, 7.69e-05, 7.70e-05, 7.71e-05, 7.72e-05, 7.73e-05, 7.74e-05, 7.75e-05, 7.76e-05, 7.77e-05, 7.78e-05, 7.79e-05,
             7.80e-05, 7.81e-05, 7.82e-05, 7.83e-05, 7.84e-05, 7.85e-05, 7.86e-05, 7.87e-05, 7.88e-05, 7.89e-05, 7.90e-05, 7.91e-05, 7.92e-05, 7.93e-05, 7.94e-05, 7.95e-05, 7.96e-05, 7.97e-05, 7.98e-05, 7.99e-05, 8.00e-05,
             8.01e-05, 8.02e-05, 8.03e-05, 8.04e-05, 8.05e-05, 8.06e-05, 8.07e-05, 8.08e-05, 8.09e-05, 8.10e-05, 8.11e-05, 8.12e-05, 8.13e-05, 8.14e-05, 8.15e-05, 8.16e-05, 8.17e-05, 8.18e-05, 8.19e-05, 8.20e-05, 8.21e-05,
             8.22e-05, 8.23e-05, 8.24e-05, 8.25e-05, 8.26e-05, 8.27e-05, 8.28e-05, 8.29e-05, 8.30e-05, 8.31e-05, 8.32e-05, 8.33e-05, 8.34e-05, 8.35e-05, 8.36e-05, 8.37e-05, 8.38e-05, 8.39e-05, 8.40e-05, 8.41e-05, 8.42e-05,
             8.43e-05, 8.44e-05, 8.45e-05, 8.46e-05, 8.47e-05, 8.48e-05, 8.49e-05, 8.50e-05, 8.51e-05, 8.52e-05, 8.53e-05, 8.54e-05, 8.55e-05, 8.56e-05, 8.57e-05, 8.58e-05, 8.59e-05, 8.60e-05, 8.61e-05, 8.62e-05, 8.63e-05,
             8.64e-05, 8.65e-05, 8.66e-05, 8.67e-05, 8.68e-05, 8.69e-05, 8.70e-05, 8.71e-05, 8.72e-05, 8.73e-05, 8.74e-05, 8.75e-05, 8.76e-05, 8.77e-05, 8.78e-05, 8.79e-05, 8.80e-05, 8.81e-05, 8.82e-05, 8.83e-05, 8.84e-05,
             8.85e-05, 8.86e-05, 8.87e-05, 8.88e-05, 8.89e-05, 8.90e-05, 8.91e-05, 8.92e-05, 8.93e-05, 8.94e-05, 8.95e-05, 8.96e-05, 8.97e-05, 8.98e-05, 8.99e-05, 9.00e-05, 9.01e-05, 9.02e-05, 9.03e-05, 9.04e-05, 9.05e-05,
             9.06e-05, 9.07e-05, 9.08e-05, 9.09e-05, 9.10e-05, 9.11e-05, 9.12e-05, 9.13e-05, 9.14e-05, 9.15e-05, 9.16e-05, 9.17e-05, 9.18e-05, 9.19e-05, 9.20e-05, 9.21e-05, 9.22e-05, 9.23e-05, 9.24e-05, 9.25e-05, 9.26e-05,
             9.27e-05, 9.28e-05, 9.29e-05, 9.30e-05, 9.31e-05, 9.32e-05, 9.33e-05, 9.34e-05, 9.35e-05, 9.36e-05, 9.37e-05, 9.38e-05, 9.39e-05, 9.40e-05, 9.41e-05, 9.42e-05, 9.43e-05, 9.44e-05, 9.45e-05, 9.46e-05, 9.47e-05,
             9.48e-05, 9.49e-05, 9.50e-05, 9.51e-05, 9.52e-05, 9.53e-05, 9.54e-05, 9.55e-05, 9.56e-05, 9.57e-05, 9.58e-05, 9.59e-05, 9.60e-05, 9.61e-05, 9.62e-05, 9.63e-05, 9.64e-05, 9.65e-05, 9.66e-05, 9.67e-05, 9.68e-05,
             9.69e-05, 9.70e-05, 9.71e-05, 9.72e-05, 9.73e-05, 9.74e-05, 9.75e-05, 9.76e-05, 9.77e-05, 9.78e-05, 9.79e-05, 9.80e-05, 9.81e-05, 9.82e-05, 9.83e-05, 9.84e-05, 9.85e-05, 9.86e-05, 9.87e-05, 9.88e-05, 9.89e-05,
             9.90e-05, 9.91e-05, 9.92e-05, 9.93e-05, 9.94e-05, 9.95e-05, 9.96e-05, 9.97e-05, 9.98e-05, 9.99e-05, 1.00e-04, 0.0001, 0.0002, 0.0003, 0.0004, 0.0005, 0.0006, 0.0007, 0.0008, 0.0009, 0.0010, 0.0011, 0.0012, 0.0013, 
             0.0014, 0.0015, 0.0016, 0.0017, 0.0018, 0.0019, 0.0020, 0.0021, 0.0022, 0.0023, 0.0024, 0.0025, 0.0026, 0.0027,
             0.0028, 0.0029, 0.0030, 0.0031, 0.0032, 0.0033, 0.0034, 0.0035, 0.0036, 0.0037, 0.0038, 0.0039, 0.0040, 0.0041, 0.0042, 0.0043, 0.0044, 0.0045, 0.0046, 0.0047, 0.0048, 0.0049, 0.0050, 0.0051, 0.0052, 0.0053, 0.0054,
             0.0055, 0.0056, 0.0057, 0.0058, 0.0059, 0.0060, 0.0061, 0.0062, 0.0063, 0.0064, 0.0065, 0.0066, 0.0067, 0.0068, 0.0069, 0.0070, 0.0071, 0.0072, 0.0073, 0.0074, 0.0075, 0.0076, 0.0077, 0.0078, 0.0079, 0.0080, 0.0081,
             0.0082, 0.0083, 0.0084, 0.0085, 0.0086, 0.0087, 0.0088, 0.0089, 0.0090, 0.0091, 0.0092, 0.0093, 0.0094, 0.0095, 0.0096, 0.0097, 0.0098, 0.0099, 0.0100, 0.0101, 0.0102, 0.0103, 0.0104, 0.0105, 0.0106, 0.0107, 0.0108,
             0.0109, 0.0110, 0.0111, 0.0112, 0.0113, 0.0114, 0.0115, 0.0116, 0.0117, 0.0118, 0.0119, 0.0120, 0.0121, 0.0122, 0.0123, 0.0124, 0.0125, 0.0126, 0.0127, 0.0128, 0.0129, 0.0130, 0.0131, 0.0132, 0.0133, 0.0134, 0.0135,
             0.0136, 0.0137, 0.0138, 0.0139, 0.0140, 0.0141, 0.0142, 0.0143, 0.0144, 0.0145, 0.0146, 0.0147, 0.0148, 0.0149, 0.0150, 0.0151, 0.0152, 0.0153, 0.0154, 0.0155, 0.0156, 0.0157, 0.0158, 0.0159, 0.0160, 0.0161, 0.0162,
             0.0163, 0.0164, 0.0165, 0.0166, 0.0167, 0.0168, 0.0169, 0.0170, 0.0171, 0.0172, 0.0173, 0.0174, 0.0175, 0.0176, 0.0177, 0.0178, 0.0179, 0.0180, 0.0181, 0.0182, 0.0183, 0.0184, 0.0185, 0.0186, 0.0187, 0.0188, 0.0189,
             0.0190, 0.0191, 0.0192, 0.0193, 0.0194, 0.0195, 0.0196, 0.0197, 0.0198, 0.0199, 0.0200, 0.0201, 0.0202, 0.0203, 0.0204, 0.0205, 0.0206, 0.0207, 0.0208, 0.0209, 0.0210, 0.0211, 0.0212, 0.0213, 0.0214, 0.0215, 0.0216,
             0.0217, 0.0218, 0.0219, 0.0220, 0.0221, 0.0222, 0.0223, 0.0224, 0.0225, 0.0226, 0.0227, 0.0228, 0.0229, 0.0230, 0.0231, 0.0232, 0.0233, 0.0234, 0.0235, 0.0236, 0.0237, 0.0238, 0.0239, 0.0240, 0.0241, 0.0242, 0.0243,
             0.0244, 0.0245, 0.0246, 0.0247, 0.0248, 0.0249, 0.0250, 0.0251, 0.0252, 0.0253, 0.0254, 0.0255, 0.0256, 0.0257, 0.0258, 0.0259, 0.0260, 0.0261, 0.0262, 0.0263, 0.0264, 0.0265, 0.0266, 0.0267, 0.0268, 0.0269, 0.0270,
             0.0271, 0.0272, 0.0273, 0.0274, 0.0275, 0.0276, 0.0277, 0.0278, 0.0279, 0.0280, 0.0281, 0.0282, 0.0283, 0.0284, 0.0285, 0.0286, 0.0287, 0.0288, 0.0289, 0.0290, 0.0291, 0.0292, 0.0293, 0.0294, 0.0295, 0.0296, 0.0297,
             0.0298, 0.0299, 0.0300, 0.0301, 0.0302, 0.0303, 0.0304, 0.0305, 0.0306, 0.0307, 0.0308, 0.0309, 0.0310, 0.0311, 0.0312, 0.0313, 0.0314, 0.0315, 0.0316, 0.0317, 0.0318, 0.0319, 0.0320, 0.0321, 0.0322, 0.0323, 0.0324,
             0.0325, 0.0326, 0.0327, 0.0328, 0.0329, 0.0330, 0.0331, 0.0332, 0.0333, 0.0334, 0.0335, 0.0336, 0.0337, 0.0338, 0.0339, 0.0340, 0.0341, 0.0342, 0.0343, 0.0344, 0.0345, 0.0346, 0.0347, 0.0348, 0.0349, 0.0350, 0.0351,
             0.0352, 0.0353, 0.0354, 0.0355, 0.0356, 0.0357, 0.0358, 0.0359, 0.0360, 0.0361, 0.0362, 0.0363, 0.0364, 0.0365, 0.0366, 0.0367, 0.0368, 0.0369, 0.0370, 0.0371, 0.0372, 0.0373, 0.0374, 0.0375, 0.0376, 0.0377, 0.0378,
             0.0379, 0.0380, 0.0381, 0.0382, 0.0383, 0.0384, 0.0385, 0.0386, 0.0387, 0.0388, 0.0389, 0.0390, 0.0391, 0.0392, 0.0393, 0.0394, 0.0395, 0.0396, 0.0397, 0.0398, 0.0399, 0.0400, 0.0401, 0.0402, 0.0403, 0.0404, 0.0405,
             0.0406, 0.0407, 0.0408, 0.0409, 0.0410, 0.0411, 0.0412, 0.0413, 0.0414, 0.0415, 0.0416, 0.0417, 0.0418, 0.0419, 0.0420, 0.0421, 0.0422, 0.0423, 0.0424, 0.0425, 0.0426, 0.0427, 0.0428, 0.0429, 0.0430, 0.0431, 0.0432,
             0.0433, 0.0434, 0.0435, 0.0436, 0.0437, 0.0438, 0.0439, 0.0440, 0.0441, 0.0442, 0.0443, 0.0444, 0.0445, 0.0446, 0.0447, 0.0448, 0.0449, 0.0450, 0.0451, 0.0452, 0.0453, 0.0454, 0.0455, 0.0456, 0.0457, 0.0458, 0.0459,
             0.0460, 0.0461, 0.0462, 0.0463, 0.0464, 0.0465, 0.0466, 0.0467, 0.0468, 0.0469, 0.0470, 0.0471, 0.0472, 0.0473, 0.0474, 0.0475, 0.0476, 0.0477, 0.0478, 0.0479, 0.0480, 0.0481, 0.0482, 0.0483, 0.0484, 0.0485, 0.0486,
             0.0487, 0.0488, 0.0489, 0.0490, 0.0491, 0.0492, 0.0493, 0.0494, 0.0495, 0.0496, 0.0497, 0.0498, 0.0499, 0.0500)
 
 sigf<-matrix(0,nrow=718,ncol=718)
 for (value in thresh){
   pb <- txtProgressBar(1, 32, style = 3) 
   number.thresh = paste("Running Feature Selection with threshold ", value,  sep = "")
   print(number.thresh)
   for (i in 1:32){
     setTxtProgressBar(pb, i)
     pmat = paste("iter", iter, "__full_pmat_term", i, "_untresholded___N100_80perc_all.csv", sep = "")
     fmat = paste("iter", iter, "__full_fmat_term", i, "_untresholded___N100_80perc_all.csv", sep = "")
     p_mat <- read.csv(pmat, header=FALSE)
     f_mat <- read.csv(fmat, header=FALSE); f_mat <- as.matrix(f_mat)
     sig<-ifelse(p_mat<=value,1,0)
     sigf<-ifelse(p_mat<=value,f_mat,0)
     edges<-which(sig==1)
     sigf[edges] <- f_mat[edges]
     write.table(sig, paste0("iter", iter, "__CVresults_pmat_term",i, "___N100_80perc_all_CV-" ,value, "-LOOCV-126.csv"), row.names=FALSE, col.names=FALSE, sep=",")
     write.table(sigf, paste0("iter", iter, "__CVresults_fmat_term",i, "___N100_80perc_all_CV-", value, "-LOOCV-126.csv"), row.names=FALSE, col.names=FALSE, sep=",")
   }
   close(pb)
   
   
   #---------------------------------------------------------------
   #----- Sum/Average FC value across relevant edges per subject --
   #---------------------------------------------------------------
   fixed.effects = c(2)
   for (term in fixed.effects ){
     number.task = paste("Calculating FC Summary Feature for term ", term,  sep = "")
     print(number.task)
     CVresults = paste("iter", iter, "__CVresults_pmat_term", term, "___N100_80perc_all_CV-", value, "-LOOCV-126.csv", sep = "")
     sig <- read.csv(CVresults, header=FALSE)
     
     # Mask with relevant edges
     edges<-which(sig==1)
     mask<-matrix(0,nrow=no_node,ncol=no_node)
     mask[edges]<-1

     #  Create vectors for training dataset (80% of sample)
     # Sum all relevant edges for REST scans
     no_sub<-length(neuralarray_rest_train)/nrow(neuralarray_rest_train)/ncol(neuralarray_rest_train)
     train_sum_rest <-matrix(0,nrow=(no_sub),ncol=1)
     for(ss in 1:nrow(train_sum_rest))
     { train_sum_rest[ss]<-sum(neuralarray_rest_train[,,ss]*mask)/2
     }; write.csv(train_sum_rest, file = "train_sum_rest.csv")
     
     
     # Sum all relevant edges for MOVIE scans
     no_sub<-length(neuralarray_movie_train)/nrow(neuralarray_movie_train)/ncol(neuralarray_movie_train)
     train_sum_movie <-matrix(0,nrow=(no_sub),ncol=1)
     for(ss in 1:nrow(train_sum_movie))
     { train_sum_movie[ss]<-sum(neuralarray_movie_train[,,ss]*mask)/2
     }; write.csv(train_sum_movie, file = "train_sum_movie.csv")
     
     
     # Create vectors for test dataset (20% of sample)
     no_sub_test<-length(neuralarray_rest_test)/nrow(neuralarray_rest_test)/ncol(neuralarray_rest_test)
     test_sum_rest <-matrix(0,nrow=(no_sub_test),ncol=1)
     for(ss in 1:nrow(test_sum_rest))
     { test_sum_rest[ss]<-sum(neuralarray_rest_test[,,ss]*mask)/2
     }; write.csv(test_sum_rest, file = "test_sum_rest.csv")
     
     
     # Sum all relevant edges for MOVIE scans
     no_sub_test<-length(neuralarray_movie_test)/nrow(neuralarray_movie_test)/ncol(neuralarray_movie_test)
     test_sum_movie <-matrix(0,nrow=(no_sub_test),ncol=1)
     for(ss in 1:nrow(test_sum_movie))
     { test_sum_movie[ss]<-sum(neuralarray_movie_test[,,ss]*mask)/2
     }; write.csv(test_sum_movie, file = "test_sum_movie.csv")

     
     
     # -------------------------------------------------------- SVM with LOOCV --------------------------------------------------------
     
     #---------------------------------------------------------------
     # ------------- Build SVM with 80% of Sample -------------------
     #---------------------------------------------------------------
     data_rest=data.frame(FC=train_sum_rest, behavior=as.factor(df.full$state_rest[train.id]), subjects=factor(df.full$subjects[train.id], levels = c(1:126)))
     data_movie=data.frame(FC=train_sum_movie, behavior=as.factor(df.full$state_movie[train.id]), subjects=factor(df.full$subjects[train.id], levels = c(1:126)))
     dat=rbind(data_rest, data_movie); colnames(dat) <- c("FC", "behavior", "subjects")
     write.table(dat, paste0("iter", iter, "__SVM_data_train.csv"), row.names=FALSE, col.names=TRUE, sep=",")
  
     # initialize vectors
     #no_sub <-nrow(dat)/2
     no_sub = length(train.id)
     predmovie<-vector(mode="numeric",length=no_sub)
     predrest<-vector(mode="numeric",length=no_sub)
     fittedmovie<-vector(mode="numeric",length=no_sub)
     fittedrest<-vector(mode="numeric",length=no_sub)
     
     
     print("Running LOOCV SVM with Training data")
     pb <- txtProgressBar(1, no_sub, style = 3) #create progress bar

     for(sub in 1:no_sub)
     {
       leftout = dat$subjects[sub]
       train_dat <- dat[dat$subjects != leftout, ]
       test_dat <- dat[dat$subjects == leftout, ]
       tuned.out <- tune(svm, behavior ~ ., data = train_dat, kernel="linear", ranges=list(cost=c(0.001, 0.01, 0.1, 1,5,10,100)))
       bestmod=tuned.out$best.model
       ypred <- predict(bestmod, test_dat, type = "response")
       # store results
       fitted <- attributes(predict(bestmod, test_dat, decision.values=TRUE))$decision.values
       predrest[sub] <- as.numeric(ypred[1])
       predmovie[sub] <- as.numeric(ypred[2])
       fittedrest[sub] <- fitted[1,]
       fittedmovie[sub] <- fitted[2,]
       setTxtProgressBar(pb, sub)
     }
    close(pb)
     
     # SVM Results
     predictions = c(predrest, predmovie) # rest=2, movie=1
     ConfusionTable = table(predictions,dat$behavior)
     ROC <- evalmod(scores = predictions, labels = dat$behavior)
     ACC <- evalmod(scores = predictions, labels = dat$behavior, mode="basic")
     AUC <- auc(ROC)
     fitted = c(fittedrest, fittedmovie)
     #rocplot(fitted, dat$behavior, main="Training Data") # create plot
     
     # Save Results
     predictions.name = paste("iter", iter, "__term", term, "_N100_80perc_all_CV-", value, "-LOOCV-126__train_predictions.csv", sep = ""); write.csv(predictions, file= predictions.name)
     fittedValues.name = paste("iter", iter, "__term", term, "_N100_80perc_all_CV--", value, "-LOOCV-126__train_fittedValues.csv", sep = ""); write.csv(fitted, file= fittedValues.name)
     ConfusionTable.name = paste("iter", iter, "__term", term, "N100_80perc_all_CV-", value, "-LOOCV-126__train_ConfusionTable.csv", sep = ""); write.csv(ConfusionTable, file= ConfusionTable.name)
     AUC.name = paste("iter", iter, "__term", term, "N100_80perc_all_CV-", value, "-LOOCV-126__train_AUC.csv", sep = ""); write.csv(AUC, file= AUC.name)
     # ROC.name = paste("iter", iter, "__term", term, "N100_80perc_all_CV-", value, "-LOOCV-126__ROC_train.png", sep = ""); png(ROC.name, width = 7, height = 4, units = 'in', res = 800); autoplot(ROC); dev.off()
     # ROC.name = paste("iter", iter, "__term", term, "N100_80perc_all_CV-", value, "-LOOCV-126__ROC_train.pdf", sep = ""); pdf(ROC.name, width = 8, height = 3); autoplot(ROC); dev.off()
     # ACC.name = paste("iter", iter, "__term", term, "N100_80perc_all_CV-", value, "-LOOCV-126__ACC_train.png", sep = ""); png(ACC.name, width = 14, height = 8, units = 'in', res = 800); autoplot(ACC); dev.off()
     # ACC.name = paste("iter", iter, "__term", term, "N100_80perc_all_CV-", value, "-LOOCV-126__ACC_train.pdf", sep = ""); pdf(ACC.name, width = 16, height = 8); autoplot(ACC); dev.off()
     #png("term2_N100_80perc_all_CV-0.001-LOOCV-126__ROC_train2.png", width = 5, height = 4, units = 'in', res = 800); rocplot(fitted, dat$behavior, main="Training Data"); dev.off()
     

          
     # ---------------------------------------Prediction: SVM with left-out sample ----------------------------------------------------
     
     #---------------------------------------------------------------
     # ------------- Run SVM model with 20% of Sample ---------------
     #---------------------------------------------------------------
     #FC<-read.csv(("test_sum_movie_rest.csv"),header=FALSE); colnames(FC) <- c("FC")
     dat_rest=data.frame(FC=test_sum_rest, behavior=as.factor(df.full$state_rest[test.id]), subjects=factor(df.full$subjects[test.id], levels = c(1:126)))
     dat_movie=data.frame(FC=test_sum_movie, behavior=df.full$state_movie[test.id], subjects=factor(df.full$subjects[test.id], levels = c(1:126)))
     data_test <- rbind(dat_rest, dat_movie); colnames(dat) <- c("FC", "behavior", "subjects")
     
     write.table(data_test, paste0("iter", iter, "__SVM_data_test.csv"), row.names=FALSE, col.names=FALSE, sep=",")
     
    
     # data_rest=data.frame(FC=train_sum[train.id], behavior=as.factor(df.full$state_rest[train.id]), subjects=as.factor(df.full$subjects[train.id]))
     # data_movie=data.frame(FC=train_sum[test.id], behavior=df.full$state_movie[train.id], subjects=as.factor(df.full$subjects[train.id]))
     # dat=rbind(data_rest, data_movie); colnames(dat) <- c("FC", "behavior", "subjects")
     
     print("Running SVM Model on Test data...")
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
     ypredictions.name = paste("iter", iter, "__term", term, "N100_80perc_all_CV-", value, "-LOOCV-126__test_predictions.csv", sep = ""); write.csv(ypredictions, file= ypredictions.name)
     yfittedValues.name = paste("iter", iter, "__term", term, "N100_80perc_all_CV--", value, "-LOOCV-126__test_fittedValues.csv", sep = ""); write.csv(yfitted, file= yfittedValues.name)
     yConfusionTable.name = paste("iter", iter, "__term", term, "N100_80perc_all_CV-", value, "-LOOCV-126__test_ConfusionTable.csv", sep = ""); write.csv(yConfusionTable, file= yConfusionTable.name)
     yAUC.name = paste("iter", iter, "__term", term, "N100_80perc_all_CV-", value, "-LOOCV-126__test_AUC.csv", sep = ""); write.csv(yAUC, file= yAUC.name)
     # yROC.name = paste("iter", iter, "__term", term, "N100_80perc_all_CV-", value, "-LOOCV-126__ROC_test.png", sep = ""); png(yROC.name, width = 7, height = 4, units = 'in', res = 800); autoplot(yROC); dev.off()
     # yROC.name = paste("iter", iter, "__term", term, "N100_80perc_all_CV-", value, "-LOOCV-126__ROC_test.pdf", sep = ""); pdf(yROC.name, width = 8, height = 3); autoplot(yROC); dev.off()
     # yACC.name = paste("iter", iter, "__term", term, "N100_80perc_all_CV-", value, "-LOOCV-126__ACC_test.png", sep = ""); png(yACC.name, width = 14, height = 8, units = 'in', res = 800); autoplot(yACC); dev.off()
     # yACC.name = paste("iter", iter, "__term", term, "N100_80perc_all_CV-", value, "-LOOCV-126__ACC_test.pdf", sep = ""); pdf(yACC.name, width = 16, height = 8); autoplot(yACC); dev.off()
     #png("term2_N100_80perc_all_CV-0.001-LOOCV-126__ROC_test2.png", width = 5, height = 4, units = 'in', res = 800); rocplot(yfitted, data_test$behavior, main="testing Data"); dev.off()
     }
   iteration.completed = paste("PRIMENET iteration ", iter, " finished",  sep = "")
   print(iteration.completed)
   print("------------------------------------------------------------------------")
 }
 print("PRIMENET successfully completed")
}
 
