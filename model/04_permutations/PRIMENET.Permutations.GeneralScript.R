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

#- Note: all datasets must have the same number of subjects
#---------------------------------------------------------------
#------------------ Load Behavioral Data -----------------------
#---------------------------------------------------------------  
print("Running script 'Permutations model 2'...")
# --- Behavioral files: subjects, age, sex, diagnosis
subjects <-read.csv(("subjects_n136.csv"),header=FALSE)
age <-read.csv(("age_n136.csv"),header=FALSE)
sex <-read.csv(("sex_n136.csv"),header=FALSE)
diagnosis <-read.csv(("diagnosis_n136.csv"),header=FALSE)

# IV Dataset 1: state, tsnr & movement data
beh_IV_state1 <-read.csv(("rest_state_n136.csv"),header=FALSE)
tsnr_IV_state1 <-read.csv(("rest_tsnr_n136.csv"),header=FALSE, fileEncoding="latin1")
mov_IV_state1 <-read.csv(("rest_mov_n136.csv"),header=FALSE, fileEncoding="latin1")

# IV Dataset 2: state, tsnr & movement data
beh_IV_state2 <-read.csv(("movie2_state_n136.csv"),header=FALSE)
tsnr_IV_state2 <-read.csv(("movie2_tsnr_n136.csv"),header=FALSE, fileEncoding="latin1")
mov_IV_state2 <-read.csv(("movie2_mov_n136.csv"),header=FALSE, fileEncoding="latin1")

# EV Dataset: state, tsnr & movement data
beh_EV_state1 <-read.csv(("movie2_state_n136.csv"),header=FALSE)
tsnr_EV_state1 <-read.csv(("movie2_tsnr_n136.csv"),header=FALSE, fileEncoding="latin1")
mov_EV_state1 <-read.csv(("movie2_mov_n136.csv"),header=FALSE, fileEncoding="latin1")

# EV Dataset: state, tsnr & movement data
beh_EV_state2 <-read.csv(("movie2_state_n136.csv"),header=FALSE)
tsnr_EV_state2 <-read.csv(("movie2_tsnr_n136.csv"),header=FALSE, fileEncoding="latin1")
mov_EV_state2 <-read.csv(("movie2_mov_n136.csv"),header=FALSE, fileEncoding="latin1")

# Merge demographics from all datasets into single data frame
demo_df = data.frame(subjects = subjects, age = age, sex = sex, diagnosis = diagnosis, 
                    beh_IV_state1 = beh_IV_state1, tsnr_IV_state1 = tsnr_IV_state1, mov_IV_state1 = mov_IV_state1, 
                    beh_IV_state2 = beh_IV_state2, tsnr_IV_state2 = tsnr_IV_state2, mov_IV_state2 = mov_IV_state2,
                    beh_EV_state1 = beh_EV_state1, tsnr_EV_state1 = tsnr_EV_state1, mov_EV_state1 = mov_EV_state1,
                    beh_EV_state2 = beh_EV_state2, tsnr_EV_state2 = tsnr_EV_state2, mov_EV_state2 = mov_EV_state2)
colnames(demo_df) <- c("subjects", "age", "sex", "diagnosis", "beh_IV_state1", "tsnr_IV_state1", "mov_IV_state1",
                      "beh_IV_state2", "tsnr_IV_state2", "mov_IV_state2", "beh_EV_state1", "tsnr_EV_state1", "mov_EV_state1",
                      "beh_EV_state2", "tsnr_EV_state2", "mov_EV_state2")

write.table(demo_df, paste0("demographics_df.csv"), row.names=FALSE, col.names=FALSE, sep=",")

#---------------------------------------------------------------
#------------------------ Load FC Matrixes ---------------------
#--------------------------------------------------------------- 
# --- Functional connectivity matrixes
print("Loading FC matrixes for IV state 1, please wait...")
neuralarray_IV_state1 <-readMat(("fcmatrices_movie2_n136.mat"))
neuralarray_IV_state1<-neuralarray_IV_state1[[1]] # dim(neuralarray_data1_train)

print("Loading FC matrixes for IV state 2, please wait...")
neuralarray_IV_state2 <-readMat(("fcmatrices_rest_n136.mat"))
neuralarray_IV_state2<-neuralarray_IV_state2[[1]] # dim(neuralarray_data2_train)

print("Loading FC matrixes for EV state 1, please wait...")
neuralarray_EV_state1 <-readMat(("fcmatrices_movie_n157.mat"))
neuralarray_EV_state1<-neuralarray_EV_state1[[1]] # dim(neuralarray_data3_test)

print("Loading FC matrixes for EV state 2, please wait...")
neuralarray_EV_state2 <-readMat(("fcmatrices_movie_n157.mat"))
neuralarray_EV_state2<-neuralarray_EV_state2[[1]] # dim(neuralarray_data3_test)

#---------------------------------------------------------------
#------------ Divide Data into Training & Testing --------------
#--------------------------------------------------------------- 

#--- Select sample size to be used for training
setwd(file.path(IterFolder))
no_sub<-length(neuralarray_IV_state1)/nrow(neuralarray_IV_state1)/ncol(neuralarray_IV_state1)
smp_size <- floor(0.80 * no.sub)


# --- Set number of iterations to run PRIMENET iteratively
iterations = c(1:1)

for (iter in iterations){
  number.iter = paste("Running PRIMENET iteration ", iter,  "...", sep = "")
  print(number.iter)
  train_ind <- sample(seq_len(nrow(demo_df)), size = smp_size) 
  train <- demo_df[train_ind, ]
  test <- demo_df[-train_ind, ]
  train.id = rownames(train)
  train.id = as.numeric(train.id)
  test.id = rownames(test)
  test.id = as.numeric(test.id)

  write.table(train.id, paste0("iter",iter, "___train.id.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  write.table(test.id, paste0("iter",iter, "___test.id.csv"), row.names=FALSE, col.names=FALSE, sep=",")

  
  # Select FC matrices for training and testing
  neuralarray_IV_state1_training <- neuralarray_IV_state1[,,train.id] 
  neuralarray_IV_state1_test <- neuralarray_IV_state1[,,test.id] 
  neuralarray_IV_state2_training <- neuralarray_IV_state2[,,train.id]
  neuralarray_IV_state2_test <- neuralarray_IV_state2[,,test.id]
  neuralarray_EV_state1_test <- neuralarray_EV_state1[,,test.id]
  neuralarray_EV_state2_test <- neuralarray_EV_state2[,,test.id]
  
  
  neuralarray_training <- abind(neuralarray_IV_state1_training, neuralarray_IV_state2_training)
  neuralarray_IV_test <- abind(neuralarray_IV_state1_test, neuralarray_IV_state2_test)
  neuralarray_EV_test <- abind(neuralarray_EV_state1_test, neuralarray_EV_state2_test)
  

  demo_df = data.frame(subjects = subjects, age = age, sex = sex, diagnosis = diagnosis, 
                       beh_IV_state1 = beh_IV_state1, tsnr_IV_state1 = tsnr_IV_state1, mov_IV_state1 = mov_IV_state1, 
                       beh_IV_state2 = beh_IV_state2, tsnr_IV_state2 = tsnr_IV_state2, mov_IV_state2 = mov_IV_state2,
                       beh_EV_state1 = beh_EV_state1, tsnr_EV_state1 = tsnr_EV_state1, mov_EV_state1 = mov_EV_state1,
                       beh_EV_state2 = beh_EV_state2, tsnr_EV_state2 = tsnr_EV_state2, mov_EV_state2 = mov_EV_state2)
  colnames(demo_df) <- c("subjects", "age", "sex", "diagnosis", "beh_IV_state1", "tsnr_IV_state1", "mov_IV_state1",
                         "beh_IV_state2", "tsnr_IV_state2", "mov_IV_state2", "beh_EV_state1", "tsnr_EV_state1", "mov_EV_state1",
                         "beh_EV_state2", "tsnr_EV_state2", "mov_EV_state2")
  
  
  # Select subset of demographics data for training
  state1_subset <- data.frame(subjects = factor(demo_df$subjects[train.id,]), age = demo_df$age[train.id,], sex = factor(demo_df$sex[train.id,]), diagnosis = factor(demo_df$diagnosis[train.id,]),
                          behavior = factor(demo_df$beh_IV_state1[train.id,]), tsnr = demo_df$tsnr_IV_state1[train.id,], mov = demo_df$mov_IV_state1[train.id,])
  colnames(state1_subset) <- c("subjects", "age", "sex", "diagnosis", "task", "tsnr", "mov")
  
  state2_subset <- data.frame(subjects = factor(demo_df$subjects[train.id,]), age = demo_df$age[train.id,], sex = factor(demo_df$sex[train.id,]), diagnosis = factor(demo_df$diagnosis[train.id,]),
                          behavior = factor(demo_df$beh_IV_state2[train.id,]), tsnr = demo_df$tsnr_IV_state2[train.id,], mov = demo_df$mov_IV_state2[train.id,])
  colnames(state2_subset) <- c("subjects", "age", "sex", "diagnosis", "task", "tsnr", "mov")
  
  training_data <- rbind(state1_subset, state2_subset)
  write.table(training_data, paste0("training_data.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  
  
  # -------------------------------------------------------- FEATURE SELECTION --------------------------------------------------------
  
  #---------------------------------------------------------------
  #--------------------- Extract Lower Matrix --------------------
  #---------------------------------------------------------------
  #number of subjects    
  no_sub<-length(neuralarray_training)/nrow(neuralarray_training)/ncol(neuralarray_training)
  #number of nodes
  no_node<-ncol(neuralarray_training)
  
  #extract lower triangle of the matrix (no diagonal); ncol reflects number of scans
  train_vcts <- matrix(0,nrow=257403,ncol=no_sub)
  for(ss in 1:no_sub)
  { train_vcts[,ss]<-lowerTriangle(neuralarray_training[,,ss], byrow=FALSE)
  }
  
  #transpose train vectors
  if(nrow(train_vcts)!=(no_sub))
  {train_vcts<-t(train_vcts)}

  #behavioral task
  train_behav<-training_data$task

  #---------------------------------------------------------------
  #--- Run edge-based GLM with repeated measures and covariates --
  #---------------------------------------------------------------
  # define data structure
  df.temp = data.frame(FC = vector(mode="numeric", length=nrow(train_vcts)), task = factor(training_data$task), diagnosis = factor(training_data$diagnosis),
                       subjects = factor(training_data$subjects), age = training_data$age, tsnr = scale(training_data$tsnr, scale = TRUE),
                       mov = scale(training_data$mov, scale = TRUE)); colnames(df.temp) <- c("FC", "task", "diagnosis", "subjects", "age", "tsnr", "mov")
  
  write.table(df.temp, paste0("iter", iter, "__GLM_temp_dataset.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  
  # initialize vectors to save output, 32 is the number of terms in model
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
  thresh = c(1.90e-07, 0.05, 0.01, 0.001, 0.0000003)
  sigf<-matrix(0,nrow=718,ncol=718)
  
  for (value in thresh){
    pb <- txtProgressBar(1, 32, style = 3) 
    number.thresh = paste("Running Feature Selection with threshold ", value,  sep = "")
    print(number.thresh)
    for (i in 1:32){
      setTxtProgressBar(pb, i)
      pmat = paste("iter", iter, "__full_pmat_term", i, "_untresholded___N125_80perc_all.csv", sep = "")
      fmat = paste("iter", iter, "__full_fmat_term", i, "_untresholded___N125_80perc_all.csv", sep = "")
      p_mat <- read.csv(pmat, header=FALSE)
      f_mat <- read.csv(fmat, header=FALSE); f_mat <- as.matrix(f_mat)
      sig<-ifelse(p_mat<=value,1,0)
      sigf<-ifelse(p_mat<=value,f_mat,0)
      edges<-which(sig==1)
      sigf[edges] <- f_mat[edges]
      write.table(sig, paste0("iter", iter, "__CVresults_pmat_term",i, "___N125_80perc_all_CV-" ,value, "-LOOCV-157.csv"), row.names=FALSE, col.names=FALSE, sep=",")
      write.table(sigf, paste0("iter", iter, "__CVresults_fmat_term",i, "___N125_80perc_all_CV-", value, "-LOOCV-157.csv"), row.names=FALSE, col.names=FALSE, sep=",")
    }
    close(pb)
    
    
    #---------------------------------------------------------------
    #----- Sum/Average FC value across relevant edges per subject --
    #---------------------------------------------------------------
    fixed.effects = c(2) # 8 for task*age
    for (term in fixed.effects ){
      number.task = paste("Calculating FC Summary Feature for term ", term,  sep = "")
      print(number.task)
      CVresults = paste("iter", iter, "__CVresults_pmat_term", term, "___N125_80perc_all_CV-", value, "-LOOCV-157.csv", sep = "")
      sig <- read.csv(CVresults, header=FALSE)
      
      # Mask with relevant edges
      edges<-which(sig==1)
      mask<-matrix(0,nrow=no_node,ncol=no_node)
      mask[edges]<-1
      write.table(mask, paste0("iter", iter, "__Mask__CVresults_fmat_term",term, "___N125_80perc_all_CV-", value, "-LOOCV-157.csv"), row.names=FALSE, col.names=FALSE, sep=",")

      
      # Sum all relevant edges for IV state 1 training dataset
      no_sub<-length(neuralarray_IV_state1_training)/nrow(neuralarray_IV_state1_training)/ncol(neuralarray_IV_state1_training)
      train_sum_IV_state1 <-matrix(0,nrow=(no_sub),ncol=1)
      for(ss in 1:nrow(train_sum_IV_state1))
      { train_sum_IV_state1[ss]<-sum(neuralarray_IV_state1_training[,,ss]*mask)/2
      }; write.csv(train_sum_IV_state1, file = "train_sum_IV_state1.csv")
      
      
      # Sum all relevant edges for IV state 2 training dataset
      no_sub<-length(neuralarray_IV_state2_training)/nrow(neuralarray_IV_state2_training)/ncol(neuralarray_IV_state2_training)
      train_sum_IV_state2 <-matrix(0,nrow=(no_sub),ncol=1)
      for(ss in 1:nrow(train_sum_IV_state2))
      { train_sum_IV_state2[ss]<-sum(neuralarray_IV_state2_training[,,ss]*mask)/2
      }; write.csv(train_sum_IV_state2, file = "train_sum_IV_state2.csv")
      
      
      # Sum all relevant edges for IV state 1 test dataset
      no_sub_test<-length(neuralarray_IV_state1_test)/nrow(neuralarray_IV_state1_test)/ncol(neuralarray_IV_state1_test)
      test_sum_IV_state1 <-matrix(0,nrow=(no_sub_test),ncol=1)
      for(ss in 1:nrow(test_sum_IV_state1))
      { test_sum_IV_state1[ss]<-sum(neuralarray_IV_state1_test[,,ss]*mask)/2
      }; write.csv(test_sum_IV_state1, file = "test_sum_IV_state1.csv")
      
      
      # Sum all relevant edges for IV state 2 test dataset
      no_sub_test<-length(neuralarray_IV_state2_test)/nrow(neuralarray_IV_state2_test)/ncol(neuralarray_IV_state2_test)
      test_sum_IV_state2<-matrix(0,nrow=(no_sub_test),ncol=1)
      for(ss in 1:nrow(test_sum_IV_state2))
      { test_sum_IV_state2[ss]<-sum(neuralarray_IV_state2_test[,,ss]*mask)/2
      }; write.csv(test_sum_IV_state2, file = "test_sum_IV_state2.csv")
      
      
      # Sum all relevant edges for EV state 1 test dataset
      no_sub_test2<-length(neuralarray_EV_state1_test)/nrow(neuralarray_EV_state1_test)/ncol(neuralarray_EV_state1_test)
      test_sum_EV_state1 <-matrix(0,nrow=(no_sub_test2),ncol=1)
      for(ss in 1:nrow(test_sum_EV_state1))
      { test_sum_EV_state1[ss]<-sum(neuralarray_EV_state1_test)/2
      }; write.csv(test_sum_EV_state1, file = "test_sum_EV_state1.csv")
      
      
      # Sum all relevant edges for EV state 2 test dataset
      no_sub_test2<-length(neuralarray_EV_state2_test)/nrow(neuralarray_EV_state2_test)/ncol(neuralarray_EV_state2_test)
      test_sum_EV_state2 <-matrix(0,nrow=(no_sub_test2),ncol=1)
      for(ss in 1:nrow(test_sum_EV_state2))
      { test_sum_EV_state2[ss]<-sum(neuralarray_EV_state2_test)/2
      }; write.csv(test_sum_EV_state2, file = "test_sum_EV_state2.csv")
      

    # -------------------------------------------------------- SVM with LOOCV --------------------------------------------------------
    
    #---------------------------------------------------------------
    # ------------- Build SVM with 80% of Sample -------------------
    #---------------------------------------------------------------
    IV_state1_train =data.frame(FC=train_sum_IV_state1, behavior=as.factor(demo_df$beh_IV_state1[train.id]), subjects=factor(demo_df$subjects[train.id], levels = c(1:157)))
    IV_state2_train =data.frame(FC=train_sum_IV_state2, behavior=as.factor(demo_df$beh_IV_state2[train.id]), subjects=factor(demo_df$subjects[train.id], levels = c(1:157)))
    training_dataset =rbind(IV_state1_train, IV_state2_train); colnames(training_dataset) <- c("FC", "behavior", "subjects")
    write.table(training_dataset, paste0("iter", iter, "__SVM_training_dataset.csv"), row.names=FALSE, col.names=TRUE, sep=",")

    # initialize vectors
    #no_sub <-nrow(dat)/2
    no_sub = length(train.id)
    predstate1<-vector(mode="numeric",length=no_sub)
    predstate2<-vector(mode="numeric",length=no_sub)
    fittedstate1<-vector(mode="numeric",length=no_sub)
    fittedstate2<-vector(mode="numeric",length=no_sub)
    
    print("Running LOOCV SVM with Training data")
    pb <- txtProgressBar(1, no_sub, style = 3) #create progress bar
    
    for(sub in 1:no_sub)
    {
      leftout = training_dataset$subjects[sub]
      train_dat <- training_dataset[training_dataset$subjects != leftout, ]
      test_dat <- training_dataset[training_dataset$subjects == leftout, ]
      tuned.out <- tune(svm, behavior ~ ., data = train_dat, kernel="linear", ranges=list(cost=c(0.001, 0.01, 0.1, 1,5,10,100)))
      bestmod=tuned.out$best.model
      ypred <- predict(bestmod, test_dat, type = "response")
      # store results
      fitted <- attributes(predict(bestmod, test_dat, decision.values=TRUE))$decision.values
      predstate1[sub] <- as.numeric(ypred[1])
      predstate2[sub] <- as.numeric(ypred[2])
      fittedstate1[sub] <- fitted[1,]
      fittedstate2[sub] <- fitted[2,]
      setTxtProgressBar(pb, sub)
    }
    close(pb)
    
    # SVM Results: Predictions, Confusion table, ACC, AUC, fitted values
    print("Storing SVM results for training data...")
    predictions = c(predstate1, predstate2) # states are assigned 1 or 2 depending on the name, they are ordered alphabetically (use 1 or 2 to avoid mistakes)
    ConfusionTable = table(predictions,training_dataset$behavior)
    ROC <- evalmod(scores = predictions, labels = training_dataset$behavior)
    ACC <- evalmod(scores = predictions, labels = training_dataset$behavior, mode="basic")
    AUC <- auc(ROC)
    fitted = c(fittedstate1, fittedstate2)

    # Save Results: Predictions, Confusion table, ACC, AUC, fitted values
    print("Saving SVM results for training data... ")
    predictions.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV-", value, "-LOOCV-157__training_predictions.csv", sep = ""); write.csv(predictions, file= predictions.name)
    ConfusionTable.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__training_ConfusionTable.csv", sep = ""); write.csv(ConfusionTable, file= ConfusionTable.name)
    ACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__training_ACC.csv", sep = ""); write.csv(ACC, file= ACC.name)
    AUC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__training_AUC.csv", sep = ""); write.csv(AUC, file= AUC.name)
    fittedValues.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV--", value, "-LOOCV-157__train_fittedValues.csv", sep = ""); write.csv(fitted, file= fittedValues.name)

    
    #---------------------------------------------------------------
    # ------------ Run SVM model with 20% of IV Dataset ------------
    #---------------------------------------------------------------
    IV_state1_test=data.frame(FC=test_sum_IV_state1, behavior=as.factor(demo_df$beh_IV_state1[test.id]), subjects=factor(demo_df$subjects[test.id], levels = c(1:136)))
    IV_state2_test=data.frame(FC=test_sum_IV_state2, behavior=as.factor(demo_df$beh_IV_state2[test.id]), subjects=factor(demo_df$subjects[test.id], levels = c(1:136)))
    IV_testing_dataset <- rbind(IV_state1_test, IV_state2_test); colnames(IV_testing_dataset) <- c("FC", "behavior", "subjects")
    write.table(IV_testing_dataset, paste0("iter", iter, "__SVM_IV_testing_dataset.csv"), row.names=FALSE, col.names=FALSE, sep=",")
    
    print("Running SVM Model on Test data...")
    tuned.out <- tune(svm, behavior ~ ., data = training_dataset, kernel="linear", ranges=list(cost=c(0.001, 0.01, 0.1, 1,5,10,100)))
    bestmod=tuned.out$best.model
    
    # SVM Results: Predictions, Confusion table, ACC, AUC, fitted values
    print("Saving SVM Results...")
    ypred <- predict(bestmod, IV_testing_dataset, type = "response")
    ypredictions = as.numeric(ypred)
    yfitted <- attributes(predict(bestmod, IV_testing_dataset, decision.values=TRUE))$decision.values # negative values belong to 2, positive to 1
    yConfusionTable <- table(ypred, IV_testing_dataset$behavior)
    yROC <- evalmod(scores = ypredictions, labels = IV_testing_dataset$behavior)
    yACC <- evalmod(scores = ypredictions, labels = IV_testing_dataset$behavior, mode="basic")
    yAUC <- auc(yROC)
    
    # Save Results: Predictions, Confusion table, ACC, AUC, fitted values
    ypredictions.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__IV_testing_predictions.csv", sep = ""); write.csv(ypredictions, file= ypredictions.name)
    yfittedValues.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV--", value, "-LOOCV-157__IV_testing_fittedValues.csv", sep = ""); write.csv(yfitted, file= yfittedValues.name)
    yConfusionTable.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__IV_testing_ConfusionTable.csv", sep = ""); write.csv(yConfusionTable, file= yConfusionTable.name)
    yAUC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__IV_testing_AUC.csv", sep = ""); write.csv(yAUC, file= yAUC.name)

    
    #---------------------------------------------------------------
    # ----- Run SVM model with 20% of EV dataset -------------------
    #---------------------------------------------------------------
    EV_state1_test=data.frame(FC=test_sum_EV_state1, behavior=as.factor(demo_df$beh_EV_state1[test2.id]), subjects=factor(demo_df$subjects[test2.id], levels = c(1:136)))
    EV_state2_test=data.frame(FC=test_sum_EV_state2, behavior=as.factor(demo_df$beh_EV_state2[test2.id]), subjects=factor(demo_df$subjects[test2.id], levels = c(1:136)))
    EV_testing_dataset <- rbind(EV_state1_test, EV_state2_test); colnames(EV_testing_dataset) <- c("FC", "behavior", "subjects")
    write.table(EV_testing_dataset, paste0("iter", iter, "__SVM_EV_testing_dataset.csv"), row.names=FALSE, col.names=FALSE, sep=",")

    print("Running SVM Model on Test data...")
    tuned.out <- tune(svm, behavior ~ ., data = training_dataset, kernel="linear", ranges=list(cost=c(0.001, 0.01, 0.1, 1,5,10,100)))
    bestmod=tuned.out$best.model
    
    # SVM Results: Predictions, Confusion table, ACC, AUC, fitted values
    print("Saving SVM Results...")
    ypred2 <- predict(bestmod, EV_testing_dataset, type = "response")
    ypredictions2 = as.numeric(ypred2)
    yfitted2 <- attributes(predict(bestmod, EV_testing_dataset, decision.values=TRUE))$decision.values # negative values belong to 2, positive to 1
    yConfusionTable2 <- table(ypred2, EV_testing_dataset$behavior)
    yROC2 <- evalmod(scores = ypredictions2, labels = EV_testing_dataset$behavior)
    yACC2 <- evalmod(scores = ypredictions2, labels = EV_testing_dataset$behavior, mode="basic")
    yAUC2 <- auc(yROC2)
    
    # Save Results: Predictions, Confusion table, ACC, AUC, fitted values
    ypredictions.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__EV_testing_predictions.csv", sep = ""); write.csv(ypredictions2, file= ypredictions.name)
    yfittedValues.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV--", value, "-LOOCV-157__EV_testing_fittedValues.csv", sep = ""); write.csv(yfitted2, file= yfittedValues.name)
    yConfusionTable.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__EV_testing_ConfusionTable.csv", sep = ""); write.csv(yConfusionTable2, file= yConfusionTable.name)
    yAUC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__EV_testing_AUC.csv", sep = ""); write.csv(yAUC2, file= yAUC.name)
    }
  iteration.completed = paste("PRIMENET iteration ", iter, " finished",  sep = "")
  print(iteration.completed)
  print("------------------------------------------------------------------------")
}
print("PRIMENET successfully completed")
}









