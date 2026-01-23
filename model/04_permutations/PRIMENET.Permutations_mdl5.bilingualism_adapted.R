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

# movie 2 = MDM, movie 1 = MTP
#---------------------------------------------------------------
#--------------- Load necessary datasets -----------------------
#---------------------------------------------------------------  
print("Running script 'Permutations model 5 - with bilingual dataset'...")
#setwd("/Users/ss2569/Desktop/PRIMENET_Bilingual")
subjects <-read.csv(("subjects.csv"),header=FALSE)
age <-read.csv(("age.csv"),header=FALSE)
sex <-read.csv(("sex.csv"),header=FALSE)
diagnosis <-read.csv(("diagnosis.csv"),header=FALSE)
bilingual <-read.csv(("bilingual.csv"),header=FALSE)

state_movie1 <-read.csv(("movie1_state.csv"),header=FALSE)
tsnr_movie1 <-read.csv(("movie1_tsnr.csv"),header=FALSE, fileEncoding="latin1")
mov_movie1 <-read.csv(("movie1_mov.csv"),header=FALSE, fileEncoding="latin1")

state_movie2 <-read.csv(("movie2_state2.csv"),header=FALSE)
tsnr_movie2 <-read.csv(("movie2_tsnr.csv"),header=FALSE, fileEncoding="latin1")
mov_movie2 <-read.csv(("movie2_mov.csv"),header=FALSE, fileEncoding="latin1")

#df <-read.csv(("rest2_movie2_selection_n136_MatchedDemographics.csv"),header=TRUE)
df.full = data.frame(subjects = subjects, age = age, sex = sex, diagnosis = diagnosis, bilingual = bilingual, state_movie1 = state_movie1, tsnr_movie1 = tsnr_movie1, 
                     mov_movie1 = mov_movie1, state_movie2 = state_movie2, tsnr_movie2 = tsnr_movie2, mov_movie2 = mov_movie2); 
                     colnames(df.full) <- c("subjects", "age", "sex", "diagnosis", "bilingual", "state_movie1", "tsnr_movie1", "mov_movie1","state_movie2", "tsnr_movie2", "mov_movie2")

print("Loading FC matrixes for movie 1 scans, please wait...")
neuralarray_movie1 <-readMat(("fcmatrices_movie1_n58.mat"))
neuralarray_movie1 <-neuralarray_movie1[[1]] # dim(neuralarray_movie)
print("Loading FC matrixes for movie 2 scans, please wait...")
neuralarray_movie2 <-readMat(("fcmatrices_movie2_n58.mat"))
neuralarray_movie2<-neuralarray_movie2[[1]] # dim(neuralarray_movie2)


## 80% of the sample size
setwd(file.path(IterFolder))
write.table(df.full, paste0("dataset_full.csv"), row.names=FALSE, col.names=FALSE, sep=",")
#smp_size <- floor(0.80 * nrow(df.full))
smp_size <- floor(1 * nrow(df.full))

#iter="1"

# Run PRIMENET iteratively
iterations = c(1:1)

for (iter in iterations){
  number.iter = paste("Running PRIMENET iteration ", iter,  "...", sep = "")
  print(number.iter)
  #train_ind <- sample(seq_len(nrow(df.full)), size = smp_size) 
  train_ind <- sample(seq_len(nrow(df.full)), size = smp_size) 
  
  # bl.id = seq(from = 1, to = 29)
  # ml.id = seq(from = 30, to = 58)
  # train_bl <- sample(bl.id, size = 23) 
  # train_ml <- sample(ml.id, size = 23) 
  # train_ind = c(train_bl, train_ml)
  
  train <- df.full[train_ind, ]
  #test <- df.full[-train_ind, ]
  test <- df.full[train_ind, ]
  train.id = rownames(train)
  train.id = as.numeric(train.id)
  test.id = rownames(test)
  test.id = as.numeric(test.id)
  
  write.table(train.id, paste0("iter",iter, "___train.id.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  write.table(test.id, paste0("iter",iter, "___test.id.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  
  # select test and train subsets
  neuralarray_movie1_train <- neuralarray_movie1[,,train.id] 
  neuralarray_movie2_train <- neuralarray_movie2[,,train.id] 
  neuralarray_train <- abind(neuralarray_movie1_train, neuralarray_movie2_train) #dim(neuralarray_train)
  
  neuralarray_movie1_test <- neuralarray_movie1[,,test.id] 
  neuralarray_movie2_test <- neuralarray_movie2[,,test.id] 
  
  #---------------------------------------------------------------
  #------------------------ Load files ---------------------------
  #---------------------------------------------------------------
  movie1_data <- data.frame(subjects = factor(subjects[train.id,]), age = age[train.id,], sex = factor(sex[train.id,]), diagnosis = factor(diagnosis[train.id,]), 
                            bilingual = factor(bilingual[train.id,]), behavior = factor(state_movie1[train.id,]), tsnr = tsnr_movie1[train.id,], mov = mov_movie1[train.id,]) 
  colnames(movie1_data) <- c("subjects", "age", "sex", "diagnosis", "bilingual", "task", "tsnr", "mov")
  
  # movie2_data <- data.frame(subjects = factor(subjects[train.id,]), age = age[train.id,], sex = factor(sex[train.id,]), diagnosis = factor(diagnosis[train.id,]),
  #                           bilingual = factor(bilingual[train.id,]), behavior = factor(state_movie2[train.id,]), tsnr = tsnr_movie2[train.id,], mov = mov_movie2[train.id,]) 
  # colnames(movie2_data) <- c("subjects", "age", "sex", "diagnosis", "bilingual", "task", "tsnr", "mov")
  # 
  # -- Order of binding should follow that of neuralarrays
  train_data <- movie1_data
  write.table(train_data, paste0("iter", iter, "__GLM_train_data.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  
  # -------------------------------------------------------- FEATURE SELECTION --------------------------------------------------------
  
  #---------------------------------------------------------------
  #--------------------- Extract Lower Matrix --------------------
  #---------------------------------------------------------------
  #number of scans    
  no_sub<-length(neuralarray_train)/nrow(neuralarray_train)/ncol(neuralarray_train)
  #number of nodes
  no_node<-ncol(neuralarray_train)
  
  #extract lower triangle of the matrix (no diagonal); ncol reflects number of scans
  lower_mats <- matrix(0,nrow=257403,ncol=no_sub)
  for(ss in 1:no_sub)
  { lower_mats[,ss]<-lowerTriangle(neuralarray_train[,,ss], byrow=FALSE)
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
                       bilingual = factor(train_data$bilingual), subjects = factor(train_data$subjects), age = train_data$age, sex = train_data$sex, tsnr = scale(train_data$tsnr, scale = TRUE),
                       mov = scale(train_data$mov, scale = TRUE)); colnames(df.temp) <- c("FC", "task", "diagnosis", "bilingual", "subjects", "age", "sex", "tsnr", "mov")
  
  write.table(df.temp, paste0("iter", iter, "__GLM_temp_dataset.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  
  #initialize vectors to save output, 32 is the number of terms in model
   pmats = matrix(0, nrow=ncol(train_vcts), ncol=8) #ncol =32
 # fmats = matrix(0, nrow=ncol(train_vcts), ncol=3) # ncol = 32
  # set progress bar
  pb <- txtProgressBar(1, ncol(train_vcts), style = 3)
  print("Running Multi-Level Predictive Model per edge...")
  
  # for (i in 1:ncol(train_vcts))
  # { 
  #   setTxtProgressBar(pb, i)
  #   df.temp$FC <- train_vcts[,i] # # run GLM
  #   fit <- lme(FC~task*bilingual*diagnosis*tsnr*mov, random=~1+task|subjects, na.action=na.omit, data=df.temp, control=(msMaxIter=1000))
  #   result = anova(fit)
  #   for (k in 1:nrow(result))
  #   {
  #     fmats[i,k] <- result[k,3]
  #     pmats[i,k] <- result[k,4]
  #   }
  # }
  # close(pb)
  
  
  # --- Reverse order of task and bilingual
  for (i in 1:ncol(train_vcts))
  { 
    setTxtProgressBar(pb, i)
    df.temp$FC <- train_vcts[,i] # # run GLM
    fit <- lm(FC~bilingual*age*sex, data=df.temp)
    result = anova(fit)
    for (k in 1:nrow(result))
    {
      pmats[i,k] <- result[k,5]
    }
  }
  close(pb)
  

 # i=1
 #  for (i in 1:1)
 #  {
 #    setTxtProgressBar(pb, i)
 #    df.temp$FC <- train_vcts[,i] # # run GLM
 #    fit <- lm(FC~bilingual*age, data=df.temp)
 #    result = anova(fit)
 #    for (k in 1:nrow(result))
 #    {
 #      pmats[i,k] <- result[k,5]
 #    }
 #  }
 #  close(pb)
  
  # library(nlme)
  # library(ggplot2)
  # 
  # head(df.temp)
  # dev.new(width=6, height=3)
  # qplot(task, FC, data=df.temp) + facet_wrap(~subjects, nrow=2) + geom_smooth(method='lm')
  # https://stackoverflow.com/questions/7923387/error-with-nlme
  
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
    write.table(p_mat, paste0("iter", iter, "__full_pmat_term", i, "_untresholded___N125_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  }
  # 
  # # Final 718*718 matrixes  per term with f-values
  # f_mat<-matrix(0, nrow=no_node,ncol=no_node)
  # for (i in 1:ncol(fmats))
  # {
  #   f_mat[lower.tri(f_mat, diag=FALSE)] <- unlist(fmats[,i])
  #   f_mat <- t(f_mat)
  #   diag(f_mat) <- 1
  #   f_mat[lower.tri(f_mat, diag=FALSE)] <- unlist(fmats[,i])
  #   f_mat
  #   write.table(f_mat, paste0("iter", iter, "__full_fmat_term", i, "_untresholded___N125_80perc_all.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  # }
  # 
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
  
  thresh = c(0.05, 0.01, 0.001, 0.0000003, 1.90e-07) 
  #thresh = c(0.0001, 0.0003,0.0005, 0.0007) 
  sigf<-matrix(0,nrow=718,ncol=718)
  
  for (value in thresh){
    pb <- txtProgressBar(1, 4, style = 3) 
    number.thresh = paste("Running Feature Selection with threshold ", value,  sep = "")
    print(number.thresh)
    for (i in 1:4){
      setTxtProgressBar(pb, i)
      pmat = paste("iter", iter, "__full_pmat_term", i, "_untresholded___N125_80perc_all.csv", sep = "")
     # fmat = paste("iter", iter, "__full_fmat_term", i, "_untresholded___N125_80perc_all.csv", sep = "")
      p_mat <- read.csv(pmat, header=FALSE)
     # f_mat <- read.csv(fmat, header=FALSE); f_mat <- as.matrix(f_mat)
      sig<-ifelse(p_mat<=value,1,0)
    #  sigf<-ifelse(p_mat<=value,f_mat,0)
      edges<-which(sig==1)
     # sigf[edges] <- f_mat[edges]
      write.table(sig, paste0("iter", iter, "__CVresults_pmat_term",i, "___N125_80perc_all_CV-" ,value, "-LOOCV-157.csv"), row.names=FALSE, col.names=FALSE, sep=",")
    #  write.table(sigf, paste0("iter", iter, "__CVresults_fmat_term",i, "___N125_80perc_all_CV-", value, "-LOOCV-157.csv"), row.names=FALSE, col.names=FALSE, sep=",")
    }
    close(pb)
    
    
    #---------------------------------------------------------------
    #----- Sum/Average FC value across relevant edges per subject --
    #---------------------------------------------------------------
    fixed.effects = c(1) # 8 
    for (term in fixed.effects ){
      number.task = paste("Calculating FC Summary Feature for term ", term,  sep = "")
      print(number.task)
      CVresults = paste("iter", iter, "__CVresults_pmat_term", term, "___N125_80perc_all_CV-", value, "-LOOCV-157.csv", sep = "")
      sig <- read.csv(CVresults, header=FALSE)
      
      # Mask with relevant edges
      edges<-which(sig==1)
      mask<-matrix(0,nrow=no_node,ncol=no_node)
      mask[edges]<-1
      
      # --- Create vectors for training dataset (80% of sample)
      # Sum all relevant edges for MOVIE 1 scans
      no_sub<-length(neuralarray_movie1_train)/nrow(neuralarray_movie1_train)/ncol(neuralarray_movie1_train)
      train_sum_movie1 <-matrix(0,nrow=(no_sub),ncol=1)
      for(ss in 1:nrow(train_sum_movie1))
      { train_sum_movie1[ss]<-sum(neuralarray_movie1_train[,,ss]*mask)/2
      }; write.csv(train_sum_movie1, file = "train_sum_movie1.csv")
      
      # Sum all relevant edges for MOVIE 2 scans
      no_sub<-length(neuralarray_movie2_train)/nrow(neuralarray_movie2_train)/ncol(neuralarray_movie2_train)
      train_sum_movie2 <-matrix(0,nrow=(no_sub),ncol=1)
      for(ss in 1:nrow(train_sum_movie2))
      { train_sum_movie2[ss]<-sum(neuralarray_movie2_train[,,ss]*mask)/2
      }; write.csv(train_sum_movie2, file = "train_sum_movie2.csv")
      
      
      # --- Create vectors for test dataset (20% of sample)
      # Sum all relevant edges for MOVIE 1 scans
      no_sub_test<-length(neuralarray_movie1_test)/nrow(neuralarray_movie1_test)/ncol(neuralarray_movie1_test)
      test_sum_movie1 <-matrix(0,nrow=(no_sub_test),ncol=1)
      for(ss in 1:nrow(test_sum_movie1))
      { test_sum_movie1[ss]<-sum(neuralarray_movie1_test[,,ss]*mask)/2
      }; write.csv(test_sum_movie1, file = "test_sum_movie1.csv")
      
      # Sum all relevant edges for MOVIE 2 scans
      no_sub_test<-length(neuralarray_movie2_test)/nrow(neuralarray_movie2_test)/ncol(neuralarray_movie2_test)
      test_sum_movie2 <-matrix(0,nrow=(no_sub_test),ncol=1)
      for(ss in 1:nrow(test_sum_movie2))
      { test_sum_movie2[ss]<-sum(neuralarray_movie2_test[,,ss]*mask)/2
      }; write.csv(test_sum_movie2, file = "test_sum_movie2.csv")
      
      
      # -------------------------------------------------------- SVM with LOOCV --------------------------------------------------------
      
      #---------------------------------------------------------------
      # ------------- Build SVM with 80% of Sample -------------------
      #---------------------------------------------------------------
      #behavior<-read.csv(("state.csv"),header=FALSE)
      #FC<-read.csv(("train_sum_movie_rest.csv"),header=FALSE); colnames(FC) = c("FC")
      data_movie1=data.frame(FC=train_sum_movie1, behavior=as.factor(df.full$bilingual[train.id]), subjects=factor(df.full$subjects[train.id], levels = c(1:58)))
      #data_movie2=data.frame(FC=train_sum_movie2, behavior=as.factor(df.full$bilingual[train.id]), subjects=factor(df.full$subjects[train.id], levels = c(1:58)))
      dat=rbind(data_movie1); colnames(dat) <- c("FC", "behavior", "subjects")
      
      write.table(dat, paste0("iter", iter, "__SVM_data_train.csv"), row.names=FALSE, col.names=FALSE, sep=",")
      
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
        #predmovie[sub] <- as.numeric(ypred[2])
        fittedrest[sub] <- fitted[1,]
        # fittedmovie[sub] <- fitted[2,]
        setTxtProgressBar(pb, sub)
      }
      close(pb)
      
      # SVM Results
      print("Saving SVM Results...")
      #predictions = c(predrest, predmovie) # rest=2, movie=1; bilingual = 1, monolingual =2
      predictions = c(predrest)
      ConfusionTable = table(predictions,dat$behavior)
      ROC <- evalmod(scores = predictions, labels = dat$behavior)
      ACC <- evalmod(scores = predictions, labels = dat$behavior, mode="basic")
      AUC <- auc(ROC)
      #fitted = c(fittedrest, fittedmovie)
      fitted = c(fittedrest)
      #rocplot(fitted, dat$behavior, main="Training Data") # create plot
      
      # Save Results
      labels.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV-", value, "-LOOCV-157__train_labels.csv", sep = ""); write.csv(dat$behavior, file= labels.name)
      predictions.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV-", value, "-LOOCV-157__train_predictions.csv", sep = ""); write.csv(predictions, file= predictions.name)
      fittedValues.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV--", value, "-LOOCV-157__train_fittedValues.csv", sep = ""); write.csv(fitted, file= fittedValues.name)
      ConfusionTable.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV-", value, "-LOOCV-157__train_ConfusionTable.csv", sep = ""); write.csv(ConfusionTable, file= ConfusionTable.name)
      AUC.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV-", value, "-LOOCV-157__train_AUC.csv", sep = ""); write.csv(AUC, file= AUC.name)

      
      # ---------------------------------------Prediction: SVM with left-out sample ----------------------------------------------------
      
      #---------------------------------------------------------------
      # ------ Run SVM model with 20% of Sample - Movie 1 ------------
      #---------------------------------------------------------------
      #FC<-read.csv(("test_sum_movie_rest.csv"),header=FALSE); colnames(FC) <- c("FC")
      dat_movie1=data.frame(FC=test_sum_movie1, behavior=as.factor(df.full$bilingual[test.id]), subjects=factor(df.full$subjects[test.id], levels = c(1:58)))
      #dat_movie2=data.frame(FC=test_sum_movie2, behavior=as.factor(df.full$state_movie2[test.id]), subjects=factor(df.full$subjects[test.id], levels = c(1:138)))
      data_test <- dat_movie1; colnames(data_test) <- c("FC", "behavior", "subjects")
      
      write.table(data_test, paste0("iter", iter, "__SVM_data_test.csv"), row.names=FALSE, col.names=TRUE, sep=",")
      
      # data_rest=data.frame(FC=train_sum[train.id], behavior=as.factor(df.full$state_rest[train.id]), subjects=as.factor(df.full$subjects[train.id]))
      # data_movie=data.frame(FC=train_sum[test.id], behavior=df.full$state_movie[train.id], subjects=as.factor(df.full$subjects[train.id]))
      # dat=rbind(data_rest, data_movie); colnames(dat) <- c("FC", "behavior", "subjects")
      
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
      ylabels.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV-", value, "-LOOCV-157__test_labels.csv", sep = ""); write.csv(data_test$behavior, file= ylabels.name)
      ypredictions.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV-", value, "-LOOCV-157__test_predictions.csv", sep = ""); write.csv(ypredictions, file= ypredictions.name)
      yfittedValues.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV--", value, "-LOOCV-157__test_fittedValues.csv", sep = ""); write.csv(yfitted, file= yfittedValues.name)
      yConfusionTable.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV-", value, "-LOOCV-157__test_ConfusionTable.csv", sep = ""); write.csv(yConfusionTable, file= yConfusionTable.name)
      yAUC.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV-", value, "-LOOCV-157__test_AUC.csv", sep = ""); write.csv(yAUC, file= yAUC.name)
    }
    iteration.completed = paste("PRIMENET iteration ", iter, " finished",  sep = "")
    print(iteration.completed)
    print("------------------------------------------------------------------------")
  }
  print("PRIMENET successfully completed")
  warnings = warnings(); write.table(warnings, paste0("warnings.csv"), row.names=FALSE, col.names=TRUE, sep=",")
}

