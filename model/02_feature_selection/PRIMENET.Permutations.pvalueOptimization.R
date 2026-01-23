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
print("Running script 'Permutations model 1'...")

# --- Dataset 1
# setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/demographics")
# df <-read.csv(("rest1_movie1_selection_n157_MatchedDemographics.csv"),header=TRUE)

subjects_train <-read.csv(("subjects.csv"),header=FALSE)
age_train <-read.csv(("age.csv"),header=FALSE)
sex_train <-read.csv(("sex.csv"),header=FALSE)
diagnosis_train <-read.csv(("diagnosis.csv"),header=FALSE)

state_rest_train <-read.csv(("rest_state.csv"),header=FALSE)
tsnr_rest_train <-read.csv(("rest_tsnr.csv"),header=FALSE, fileEncoding="latin1")
mov_rest_train <-read.csv(("rest_mov.csv"),header=FALSE, fileEncoding="latin1")

state_movie1_train <-read.csv(("movie_state.csv"),header=FALSE)
tsnr_movie1_train <-read.csv(("movie_tsnr.csv"),header=FALSE, fileEncoding="latin1")
mov_movie1_train <-read.csv(("movie_mov.csv"),header=FALSE, fileEncoding="latin1")

df.training = data.frame(subjects = subjects_train, age = age_train, sex = sex_train, diagnosis = diagnosis_train, state_rest = state_rest_train, 
                         tsnr_rest = tsnr_rest_train, mov_rest = mov_rest_train, state_movie = state_movie1_train, tsnr_movie = tsnr_movie1_train, mov_movie = mov_movie1_train)
colnames(df.training) <- c("subjects", "age", "sex", "diagnosis", "state_rest", "tsnr_rest", "mov_rest","state_movie1","tsnr_movie1", "mov_movie1")

print("Loading FC matrixes for dataset 1 (movie scans), please wait...")
neuralarray_movie1 <-readMat(("fcmatrices_movie_n157.mat"))
neuralarray_movie1<-neuralarray_movie1[[1]] # dim(neuralarray_movie)
print("Loading FC matrixes for dataset 1 (rest scans), please wait...")
neuralarray_rest <-readMat(("fcmatrices_rest_n157.mat"))
neuralarray_rest<-neuralarray_rest[[1]] # dim(neuralarray_rest)

# --- Dataset 2
#df.test <-read.csv(("rest2_movie2_selection_n136_MatchedDemographics.csv"),header=TRUE)
subjects_test <-read.csv(("subjects_n136.csv"),header=FALSE)
age_test <-read.csv(("age_n136.csv"),header=FALSE)
sex_test <-read.csv(("sex_n136.csv"),header=FALSE)
diagnosis_test <-read.csv(("diagnosis_n136.csv"),header=FALSE)

state_rest_test <-read.csv(("rest_state_n136.csv"),header=FALSE)
tsnr_rest_test <-read.csv(("rest_tsnr_n136.csv"),header=FALSE, fileEncoding="latin1")
mov_rest_test <-read.csv(("rest_mov_n136.csv"),header=FALSE, fileEncoding="latin1")

state_movie2_test <-read.csv(("movie2_state_n136.csv"),header=FALSE)
tsnr_movie2_test <-read.csv(("movie2_tsnr_n136.csv"),header=FALSE, fileEncoding="latin1")
mov_movie2_test <-read.csv(("movie2_mov_n136.csv"),header=FALSE, fileEncoding="latin1")

df.testing = data.frame(subjects = subjects_test, age = age_test, sex = sex_test, diagnosis = diagnosis_test, state_rest_test = state_rest_test, 
                        tsnr_rest = tsnr_rest_test, mov_rest = mov_rest_test, state_movie = state_movie2_test, tsnr_movie = tsnr_movie2_test, mov_movie = mov_movie2_test)
colnames(df.testing) <- c("subjects", "age", "sex", "diagnosis", "state_rest", "tsnr_rest", "mov_rest","state_movie2", "tsnr_movie2", "mov_movie2")

print("Loading FC matrixes for dataset 2 (movie scans), please wait...")
neuralarray_movie2 <-readMat(("fcmatrices_movie2_n136.mat"))
neuralarray_movie2<-neuralarray_movie2[[1]] # dim(neuralarray_movie2)
print("Loading FC matrixes for dataset 2 (rest), please wait...")
neuralarray_rest2 <-readMat(("fcmatrices_rest_n136.mat"))
neuralarray_rest2<-neuralarray_rest2[[1]] # dim(neuralarray_rest2)


## 80% of the sample size
setwd(file.path(IterFolder))
write.table(df.training, paste0("dataset_full_training.csv"), row.names=FALSE, col.names=FALSE, sep=",")
write.table(df.testing, paste0("dataset_full_testing.csv"), row.names=FALSE, col.names=FALSE, sep=",")

smp_size <- floor(0.80 * nrow(df.training))
#smp_size_test <- floor(0.20 * nrow(df.test))


# --- Run PRIMENET iteratively
#---------------------------------------------------------------
#------------ Divide Training and Test Dataset -----------------
#---------------------------------------------------------------
iterations = c(1:1)

for (iter in iterations){
  number.iter = paste("Running PRIMENET iteration ", iter,  "...", sep = "")
  print(number.iter)
  train_ind <- sample(seq_len(nrow(df.training)), size = smp_size) 
  train <- df.training[train_ind, ]
  test <- df.training[-train_ind, ]
  train.id = rownames(train)
  train.id = as.numeric(train.id)
  test.id = rownames(test)
  test.id = as.numeric(test.id)
  
  # test_ind <- sample(seq_len(nrow(df.test)), size = smp_size_test) 
  # test2 <- df.test[test_ind, ]
  # test2.id = rownames(test2)
  # test2.id = as.numeric(test2.id)
  
  test2 <- df.testing[-train_ind, ]
  test2.id = rownames(test2)
  test2.id = as.numeric(test2.id)
  
  write.table(train.id, paste0("iter",iter, "___train.id.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  write.table(test.id, paste0("iter",iter, "___test.id.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  write.table(test2.id, paste0("iter",iter, "___test2.id.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  
  
  # FC matrices
  neuralarray_movie_train <- neuralarray_movie1[,,train.id] 
  neuralarray_movie_test <- neuralarray_movie1[,,test.id] 
  neuralarray_rest_train <- neuralarray_rest[,,train.id]
  neuralarray_rest_test <- neuralarray_rest[,,test.id]
  
  neuralarray_train <- abind(neuralarray_rest_train, neuralarray_movie_train);  train_mats<-neuralarray_train #dim(neuralarray_train) 
  neuralarray_test <- abind(neuralarray_rest_test, neuralarray_movie_test)
  
  
  # Second held-out dataset
  neuralarray_movie2_test <- neuralarray_movie2[,,test2.id] 
  neuralarray_rest2_test <- neuralarray_rest2[,,test2.id] 
  neuralarray_test2 <- abind(neuralarray_rest2_test, neuralarray_movie2_test)
  
  # Create training data for input into GLM
  rest_data <- data.frame(subjects = factor(subjects_train[train.id,]), age = age_train[train.id,], sex = factor(sex_train[train.id,]), diagnosis = factor(diagnosis_train[train.id,]),
                          behavior = factor(state_rest_train[train.id,]), tsnr = tsnr_rest_train[train.id,], mov = mov_rest_train[train.id,])
  colnames(rest_data) <- c("subjects", "age", "sex", "diagnosis", "task", "tsnr", "mov")
  
  movie_data <- data.frame(subjects = factor(subjects_train[train.id,]), age = age_train[train.id,], sex = factor(sex_train[train.id,]), diagnosis = factor(diagnosis_train[train.id,]),
                           behavior = factor(state_movie1_train[train.id,]), tsnr = tsnr_movie1_train[train.id,], mov = mov_movie1_train[train.id,]) 
  colnames(movie_data) <- c("subjects", "age", "sex", "diagnosis", "task", "tsnr", "mov")
  
  train_data <- rbind(rest_data, movie_data)
  write.table(train_data, paste0("train_data.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  
  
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
                       subjects = factor(train_data$subjects), age = train_data$age, tsnr = scale(train_data$tsnr, scale = TRUE),
                       mov = scale(train_data$mov, scale = TRUE)); colnames(df.temp) <- c("FC", "task", "diagnosis", "subjects", "age", "tsnr", "mov")
  
  write.table(df.temp, paste0("iter", iter, "__GLM_temp_dataset.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  
  
  #initialize vectors to save output, 32 is the number of terms in model
  pmats = matrix(0, nrow=ncol(train_vcts), ncol=32)
  fmats = matrix(0, nrow=ncol(train_vcts), ncol=32)
  # set progress bar
  pb <- txtProgressBar(1, ncol(train_vcts), style = 3)
  print("Running Multi-Level Predictive Model per edge...")
  
  for (i in 1:ncol(train_vcts))
  { 
    setTxtProgressBar(pb, i)
    df.temp$FC <- train_vcts[,i] # # run GLM
    fit <- lme(FC~task*diagnosis*age*tsnr*mov, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000))
    result = anova(fit)
    for (k in 1:nrow(result))
    {
      fmats[i,k] <- result[k,3]
      pmats[i,k] <- result[k,4]
    }
  }
  close(pb)
  
  # for (i in 1:1)
  # { 
  #   setTxtProgressBar(pb, i)
  #   df.temp$FC <- train_vcts[,i] # # run GLM
  #   fit <- lme(FC~task*diagnosis*age*tsnr*mov, random=~1+task|subjects, data=df.temp, control=(msMaxIter=1000))
  #   result = anova(fit)
  #   for (k in 1:nrow(result))
  #   {
  #     fmats[i,k] <- result[k,3]
  #     pmats[i,k] <- result[k,4]
  #   }
  # }
  # close(pb)
  
  # --------------------------------------------------------------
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
    write.table(p_mat, paste0("iter", iter, "__full_pmat_term", i, "_untresholded___N125_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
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
    write.table(f_mat, paste0("iter", iter, "__full_fmat_term", i, "_untresholded___N125_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  }
  
  # # To generate specific matrixes
  # # Final 718*718 matrices per term with p-values
  # p_mat2<-matrix(0, nrow=no_node,ncol=no_node)
  # p_mat2[lower.tri(p_ma2t, diag=FALSE)] <- unlist(pmats[,2])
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
  fixed.effects = c(2) # 8 for task*age
  
  for (term in fixed.effects){
    pb <- txtProgressBar(1, length(fixed.effects), style = 3) 
    setTxtProgressBar(pb, term)
    pmat = paste("iter", iter, "__full_pmat_term", term, "_untresholded___N125_80perc_all.csv", sep = "")
    min_pvalue = min(pmat)
    thresh = seq(from = 0.05, to = min_pvalue,  by =0.0000003) 
    #thresh = c(0.05, min_pvalue) # , 0.05, 0.01, 0.001, 0.0000003
    
    for (value in thresh){
      number.thresh = paste("Running Feature Selection with threshold ", value,  sep = "")
      print(number.thresh)
      sigf<-matrix(0,nrow=718,ncol=718)
      pmat = paste("iter", iter, "__full_pmat_term", term, "_untresholded___N125_80perc_all.csv", sep = "")
      fmat = paste("iter", iter, "__full_fmat_term", term, "_untresholded___N125_80perc_all.csv", sep = "")
      p_mat <- read.csv(pmat, header=FALSE)
      f_mat <- read.csv(fmat, header=FALSE); f_mat <- as.matrix(f_mat)
      sig<-ifelse(p_mat<=value,1,0)
      sigf<-ifelse(p_mat<=value,f_mat,0)
      edges<-which(sig==1)
      sigf[edges] <- f_mat[edges]
      write.table(sig, paste0("iter", iter, "__CVresults_pmat_term",term, "___N125_80perc_all_CV-" ,value, "-LOOCV-157.csv"), row.names=FALSE, col.names=FALSE, sep=",")
      write.table(sigf, paste0("iter", iter, "__CVresults_fmat_term",term, "___N125_80perc_all_CV-", value, "-LOOCV-157.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  
  
    #---------------------------------------------------------------
    #----- Sum/Average FC value across relevant edges per subject --
    #---------------------------------------------------------------
      number.task = paste("Calculating FC Summary Feature for term ", term,  sep = "")
      print(number.task)
      CVresults = paste("iter", iter, "__CVresults_pmat_term", term, "___N125_80perc_all_CV-", value, "-LOOCV-157.csv", sep = "")
      sig <- read.csv(CVresults, header=FALSE)
      
      # Mask with relevant edges
      edges<-which(sig==1)
      mask<-matrix(0,nrow=no_node,ncol=no_node)
      mask[edges]<-1
      write.table(mask, paste0("iter", iter, "__Mask__CVresults_fmat_term",term, "___N125_80perc_all_CV-", value, "-LOOCV-157.csv"), row.names=FALSE, col.names=FALSE, sep=",")
      
      # Create vectors for training dataset (80% of sample)
      # Sum all relevant edges for REST scans - training
      no_sub<-length(neuralarray_rest_train)/nrow(neuralarray_rest_train)/ncol(neuralarray_rest_train)
      train_sum_rest <-matrix(0,nrow=(no_sub),ncol=1)
      for(ss in 1:nrow(train_sum_rest))
      { train_sum_rest[ss]<-sum(neuralarray_rest_train[,,ss]*mask)/2
      }; write.csv(train_sum_rest, file = "train_sum_rest.csv")
      
      
      # Sum all relevant edges for MOVIE scans - training
      no_sub<-length(neuralarray_movie_train)/nrow(neuralarray_movie_train)/ncol(neuralarray_movie_train)
      train_sum_movie <-matrix(0,nrow=(no_sub),ncol=1)
      for(ss in 1:nrow(train_sum_movie))
      { train_sum_movie[ss]<-sum(neuralarray_movie_train[,,ss]*mask)/2
      }; write.csv(train_sum_movie, file = "train_sum_movie.csv")
      
      
      # Create vectors for test dataset (20% of sample)
      # Sum all relevant edges for REST scans - test
      no_sub_test<-length(neuralarray_rest_test)/nrow(neuralarray_rest_test)/ncol(neuralarray_rest_test)
      test_sum_rest <-matrix(0,nrow=(no_sub_test),ncol=1)
      for(ss in 1:nrow(test_sum_rest))
      { test_sum_rest[ss]<-sum(neuralarray_rest_test[,,ss]*mask)/2
      }; write.csv(test_sum_rest, file = "test_sum_rest.csv")
      
      
      # Sum all relevant edges for MOVIE scans - test
      no_sub_test<-length(neuralarray_movie_test)/nrow(neuralarray_movie_test)/ncol(neuralarray_movie_test)
      test_sum_movie <-matrix(0,nrow=(no_sub_test),ncol=1)
      for(ss in 1:nrow(test_sum_movie))
      { test_sum_movie[ss]<-sum(neuralarray_movie_test[,,ss]*mask)/2
      }; write.csv(test_sum_movie, file = "test_sum_movie.csv")
      
      
      # Create vectors for test dataset 2 (20% of sample)
      # Sum all relevant edges for REST 2 scans - test2
      no_sub_test2<-length(neuralarray_rest2_test)/nrow(neuralarray_rest2_test)/ncol(neuralarray_rest2_test)
      test_sum_rest2 <-matrix(0,nrow=(no_sub_test2),ncol=1)
      for(ss in 1:nrow(test_sum_rest2))
      { test_sum_rest2[ss]<-sum(neuralarray_rest2_test[,,ss]*mask)/2
      }; write.csv(test_sum_rest2, file = "test_sum_rest2.csv")
      
      
      # Sum all relevant edges for MOVIE2 scans - test2
      no_sub_test2<-length(neuralarray_movie2_test)/nrow(neuralarray_movie2_test)/ncol(neuralarray_movie2_test)
      test_sum_movie2 <-matrix(0,nrow=(no_sub_test2),ncol=1)
      for(ss in 1:nrow(test_sum_movie2))
      { test_sum_movie2[ss]<-sum(neuralarray_movie2_test[,,ss]*mask)/2
      }; write.csv(test_sum_movie2, file = "test_sum_movie2.csv")
      
      
      # -------------------------------------------------------- SVM with LOOCV --------------------------------------------------------
      
      #---------------------------------------------------------------
      # ------------- Build SVM with 80% of Sample -------------------
      #---------------------------------------------------------------
      data_rest=data.frame(FC=train_sum_rest, behavior=as.factor(df.training$state_rest[train.id]), subjects=factor(df.training$subjects[train.id], levels = c(1:157)))
      data_movie=data.frame(FC=train_sum_movie, behavior=as.factor(df.training$state_movie[train.id]), subjects=factor(df.training$subjects[train.id], levels = c(1:157)))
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
      predictions.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV-", value, "-LOOCV-157__train_predictions.csv", sep = ""); write.csv(predictions, file= predictions.name)
      fittedValues.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV--", value, "-LOOCV-157__train_fittedValues.csv", sep = ""); write.csv(fitted, file= fittedValues.name)
      ConfusionTable.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__train_ConfusionTable.csv", sep = ""); write.csv(ConfusionTable, file= ConfusionTable.name)
      AUC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__train_AUC.csv", sep = ""); write.csv(AUC, file= AUC.name)
      #ROC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ROC_train.pdf", sep = ""); pdf(ROC.name, width = 8, height = 3); autoplot(ROC); dev.off()
      #ACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ACC_train.pdf", sep = ""); pdf(ACC.name, width = 16, height = 8); autoplot(ACC); dev.off()
      #png("term2_N125_80perc_all_CV-0.001-LOOCV-157__ROC_train2.png", width = 5, height = 4, units = 'in', res = 800); rocplot(fitted, dat$behavior, main="Training Data"); dev.off()
      #ACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ACC_train.png", sep = ""); png(ACC.name, width = 14, height = 8, units = 'in', res = 800); autoplot(ACC); dev.off()
      #ROC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ROC_train.png", sep = ""); png(ROC.name, width = 7, height = 4, units = 'in', res = 800); autoplot(ROC); dev.off()
      
      if (last_AUC > AUC){
      best_pvalue = last_pvalue
      best_AUC = last_AUC
        } else {
          last_AUC = AUC[1,4]
          last_pvalue = term
          next
      }
      
      AUC_best = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__train_best_AUC.csv", sep = ""); write.csv(best_AUC, file= AUC_best)
      pvalue_best = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__train_best_pvalue.csv", sep = ""); write.csv(best_AUC, file= pvalue_best)
      
      
      # ---------------------------------------Prediction: SVM with left-out sample ----------------------------------------------------
      
      #---------------------------------------------------------------
      # ------------ Run SVM model with 20% of Sample & Movie 1 ------
      #---------------------------------------------------------------
      #FC<-read.csv(("test_sum_movie_rest.csv"),header=FALSE); colnames(FC) <- c("FC")
      dat_rest=data.frame(FC=test_sum_rest, behavior=as.factor(df.training$state_rest[test.id]), subjects=factor(df.training$subjects[test.id], levels = c(1:157)))
      dat_movie=data.frame(FC=test_sum_movie, behavior=as.factor(df.training$state_movie[test.id]), subjects=factor(df.training$subjects[test.id], levels = c(1:157)))
      data_test <- rbind(dat_rest, dat_movie); colnames(data_test) <- c("FC", "behavior", "subjects")
      write.table(data_test, paste0("iter", iter, "__SVM_data_test_movie1.csv"), row.names=FALSE, col.names=FALSE, sep=",")
      
      print("Running SVM Model on Test data...")
      tuned.out <- tune(svm, behavior ~ ., data = dat, kernel="linear", ranges=list(cost=c(0.001, 0.01, 0.1, 1,5,10,100)))
      bestmod=tuned.out$best.model
      
      # SVM Results
      print("Saving SVM Results...")
      ypred <- predict(bestmod, data_test, type = "response")
      ypredictions = as.numeric(ypred)
      yfitted <- attributes(predict(bestmod, data_test, decision.values=TRUE))$decision.values # negative values belong to 2, positive to 1
      yConfusionTable <- table(ypred, data_test$behavior)
      yROC <- evalmod(scores = ypredictions, labels = data_test$behavior)
      yACC <- evalmod(scores = ypredictions, labels = data_test$behavior, mode="basic")
      yAUC <- auc(yROC)
      
      # Save Results
      ypredictions.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__test_predictions.csv", sep = ""); write.csv(ypredictions, file= ypredictions.name)
      yfittedValues.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV--", value, "-LOOCV-157__test_fittedValues.csv", sep = ""); write.csv(yfitted, file= yfittedValues.name)
      yConfusionTable.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__test_ConfusionTable.csv", sep = ""); write.csv(yConfusionTable, file= yConfusionTable.name)
      yAUC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__test_AUC.csv", sep = ""); write.csv(yAUC, file= yAUC.name)
      #yROC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ROC_test.pdf", sep = ""); pdf(yROC.name, width = 8, height = 3); autoplot(yROC); dev.off()
      #yACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ACC_test.pdf", sep = ""); pdf(yACC.name, width = 16, height = 8); autoplot(yACC); dev.off()
      #png("term2_N125_80perc_all_CV-0.001-LOOCV-157__ROC_test2.png", width = 5, height = 4, units = 'in', res = 800); rocplot(yfitted, data_test$behavior, main="testing Data"); dev.off()
      #yROC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ROC_test.png", sep = ""); png(yROC.name, width = 7, height = 4, units = 'in', res = 800); autoplot(yROC); dev.off()
      #yACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ACC_test.png", sep = ""); png(yACC.name, width = 14, height = 8, units = 'in', res = 800); autoplot(yACC); dev.off()
      
      
      #---------------------------------------------------------------
      # ----- Run SVM model with 20% of Sample & Movie 2--------------
      #---------------------------------------------------------------
      #FC<-read.csv(("test_sum_movie_rest.csv"),header=FALSE); colnames(FC) <- c("FC")
      dat_rest2=data.frame(FC=test_sum_rest2, behavior=as.factor(df.testing$state_rest[test2.id]), subjects=factor(df.testing$subjects[test2.id], levels = c(1:157)))
      dat_movie2=data.frame(FC=test_sum_movie2, behavior=as.factor(df.testing$state_movie2[test2.id]), subjects=factor(df.testing$subjects[test2.id], levels = c(1:157)))
      data_test2 <- rbind(dat_rest2, dat_movie2); colnames(data_test2) <- c("FC", "behavior", "subjects")
      write.table(data_test2, paste0("iter", iter, "__SVM_data_test_movie2.csv"), row.names=FALSE, col.names=FALSE, sep=",")
      
      print("Running SVM Model on Test data...")
      tuned.out <- tune(svm, behavior ~ ., data = dat, kernel="linear", ranges=list(cost=c(0.001, 0.01, 0.1, 1,5,10,100)))
      bestmod=tuned.out$best.model
      
      # SVM Results
      print("Saving SVM Results...")
      ypred2 <- predict(bestmod, data_test2, type = "response")
      ypredictions2 = as.numeric(ypred2)
      yfitted2 <- attributes(predict(bestmod, data_test2, decision.values=TRUE))$decision.values # negative values belong to 2, positive to 1
      yConfusionTable2 <- table(ypred2, data_test2$behavior)
      yROC2 <- evalmod(scores = ypredictions2, labels = data_test2$behavior)
      yACC2 <- evalmod(scores = ypredictions2, labels = data_test2$behavior, mode="basic")
      yAUC2 <- auc(yROC2)
      
      # Save Results
      ypredictions.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__test2_predictions.csv", sep = ""); write.csv(ypredictions2, file= ypredictions.name)
      yfittedValues.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV--", value, "-LOOCV-157__test2_fittedValues.csv", sep = ""); write.csv(yfitted2, file= yfittedValues.name)
      yConfusionTable.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__test2_ConfusionTable.csv", sep = ""); write.csv(yConfusionTable2, file= yConfusionTable.name)
      yAUC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__test2_AUC.csv", sep = ""); write.csv(yAUC2, file= yAUC.name)
      #yROC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ROC_test2.pdf", sep = ""); pdf(yROC.name, width = 8, height = 3); autoplot(yROC2); dev.off()
      #yACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ACC_test2.pdf", sep = ""); pdf(yACC.name, width = 16, height = 8); autoplot(yACC2); dev.off()
      #png("term2_N125_80perc_all_CV-0.001-LOOCV-157__ROC_test2.png", width = 5, height = 4, units = 'in', res = 800); rocplot(yfitted, data_test$behavior, main="testing Data"); dev.off()
      #yACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ACC_test2.png", sep = ""); png(yACC.name, width = 14, height = 8, units = 'in', res = 800); autoplot(yACC2); dev.off()
      #yROC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ROC_test2.png", sep = ""); png(yROC.name, width = 7, height = 4, units = 'in', res = 800); autoplot(yROC2); dev.off()
    }
    iteration.completed = paste("PRIMENET iteration ", iter, " finished",  sep = "")
    print(iteration.completed)
    print("------------------------------------------------------------------------")
  }
  print("PRIMENET successfully completed")
}

