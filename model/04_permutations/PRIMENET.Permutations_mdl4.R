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
print("Running script 'Permutations model 4'...")
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/demographics")
subjects <-read.csv(("subjects_n136.csv"),header=FALSE)
age <-read.csv(("age_n136.csv"),header=FALSE)
sex <-read.csv(("sex_n136.csv"),header=FALSE)
diagnosis <-read.csv(("diagnosis_n136.csv"),header=FALSE)

state_rest <-read.csv(("rest_state_n136.csv"),header=FALSE)
tsnr_rest <-read.csv(("rest_tsnr_n136.csv"),header=FALSE, fileEncoding="latin1")
mov_rest <-read.csv(("rest_mov_n136.csv"),header=FALSE, fileEncoding="latin1")

state_movie1 <-read.csv(("movie_level1_state_n136.csv"),header=FALSE)
tsnr_movie1 <-read.csv(("movie1_tsnr_n136.csv"),header=FALSE, fileEncoding="latin1")
mov_movie1 <-read.csv(("movie1_mov_n136.csv"),header=FALSE, fileEncoding="latin1")

state_movie2 <-read.csv(("movie_level2_state_n136.csv"),header=FALSE)
tsnr_movie2 <-read.csv(("movie2_tsnr_n136.csv"),header=FALSE, fileEncoding="latin1")
mov_movie2 <-read.csv(("movie2_mov_n136.csv"),header=FALSE, fileEncoding="latin1")

df.full = data.frame(subjects = subjects, age = age, sex = sex, diagnosis = diagnosis, state_rest = state_rest, 
                     tsnr_rest = tsnr_rest, mov_rest = mov_rest, state_movie1 = state_movie1, tsnr_movie1 = tsnr_movie1, mov_movie1 = mov_movie1,
                     state_movie2 = state_movie2, tsnr_movie2 = tsnr_movie2, mov_movie2 = mov_movie2); 
                     colnames(df.full) <- c("subjects", "age", "sex", "diagnosis", "state_rest", "tsnr_rest", "mov_rest","state_movie1", "tsnr_movie1", "mov_movie1",
                                            "state_movie2", "tsnr_movie2", "mov_movie2")

print("Loading FC matrixes for movie 1 scans, please wait...")
neuralarray_movie1 <-readMat(("fcmatrices_movie1_n136.mat"))
neuralarray_movie1<-neuralarray_movie1[[1]] # dim(neuralarray_movie)
print("Loading FC matrixes for movie 2 scans, please wait...")
neuralarray_movie2 <-readMat(("fcmatrices_movie2_n136.mat"))
neuralarray_movie2<-neuralarray_movie2[[1]] # dim(neuralarray_movie)
print("Loading FC matrixes for rest scans, please wait...")
neuralarray_rest <-readMat(("fcmatrices_rest_n136.mat"))
neuralarray_rest<-neuralarray_rest[[1]] # dim(neuralarray_rest)

## 80% of the sample size
setwd(file.path(IterFolder))
write.table(df.full, paste0("dataset_full.csv"), row.names=FALSE, col.names=FALSE, sep=",")
smp_size <- floor(0.80 * nrow(df.full))

# Run PRIMENET iteratively
iterations = c(1:1)

for (iter in iterations){
 number.iter = paste("Running PRIMENET iteration ", iter,  "...", sep = "")
 print(number.iter)
 train_ind <- sample(seq_len(nrow(df.full)), size = smp_size) 
 train <- df.full[train_ind, ]
 test <- df.full[-train_ind, ]
 train.id = rownames(train)
 train.id = as.numeric(train.id)
 test.id = rownames(test)
 test.id = as.numeric(test.id)
 
 write.table(train.id, paste0("iter",iter, "___train.id.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 write.table(test.id, paste0("iter",iter, "___test.id.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 
 # select test and train subsets
 neuralarray_movie1_train <- neuralarray_movie1[,,train.id] 
 neuralarray_movie2_train <- neuralarray_movie2[,,train.id] 
 neuralarray_rest_train <- neuralarray_rest[,,train.id]
 neuralarray_train <- abind(neuralarray_rest_train, neuralarray_movie1_train, neuralarray_movie2_train) #dim(neuralarray_train)
 
 neuralarray_movie1_test <- neuralarray_movie1[,,test.id] 
 neuralarray_movie2_test <- neuralarray_movie2[,,test.id] 
 neuralarray_rest_test <- neuralarray_rest[,,test.id]
 
 #---------------------------------------------------------------
 #------------------------ Load files ---------------------------
 #---------------------------------------------------------------
 rest_data <- data.frame(subjects = factor(subjects[train.id,]), age = age[train.id,], sex = factor(sex[train.id,]), diagnosis = factor(diagnosis[train.id,]),
                         behavior = factor(state_rest[train.id,]), tsnr = tsnr_rest[train.id,], mov = mov_rest[train.id,])
                         colnames(rest_data) <- c("subjects", "age", "sex", "diagnosis", "task", "tsnr", "mov")
 
 movie1_data <- data.frame(subjects = factor(subjects[train.id,]), age = age[train.id,], sex = factor(sex[train.id,]), diagnosis = factor(diagnosis[train.id,]),
                          behavior = factor(state_movie1[train.id,]), tsnr = tsnr_movie1[train.id,], mov = mov_movie1[train.id,]) 
                          colnames(movie1_data) <- c("subjects", "age", "sex", "diagnosis", "task", "tsnr", "mov")
                          
 movie2_data <- data.frame(subjects = factor(subjects[train.id,]), age = age[train.id,], sex = factor(sex[train.id,]), diagnosis = factor(diagnosis[train.id,]),
                          behavior = factor(state_movie2[train.id,]), tsnr = tsnr_movie2[train.id,], mov = mov_movie2[train.id,]) 
                          colnames(movie2_data) <- c("subjects", "age", "sex", "diagnosis", "task", "tsnr", "mov")
 
 # -- Order of binding should follow that of neuralarrays
 train_data <- rbind(rest_data, movie1_data, movie2_data)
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
                      subjects = factor(train_data$subjects), age = train_data$age, tsnr = scale(train_data$tsnr, scale = TRUE),
                      mov = scale(train_data$mov, scale = TRUE)); colnames(df.temp) <- c("FC", "task", "diagnosis", "subjects", "age", "tsnr", "mov")
 
 write.table(df.temp, paste0("iter", iter, "__GLM_temp_dataset.csv"), row.names=FALSE, col.names=FALSE, sep=",")
 
 
 #initialize vectors to save output, 32 is the number of terms in model
 pmats = matrix(0, nrow=ncol(train_vcts), ncol=32)
 fmats = matrix(0, nrow=ncol(train_vcts), ncol=32)
 # set progress bar
 pb <- txtProgressBar(1, ncol(train_vcts), style = 3)
 print("Running Multi-Level Predictive Model per edge...")

 # To clean warnings: assign("last.warning", NULL, envir = baseenv())
 # --- Option 1: Only random intercepts -- ID: 42193016
 # print("Option 1: Drop Random Slopes")
 # for (i in 1:ncol(train_vcts))
 # { 
 #   setTxtProgressBar(pb, i)
 #   df.temp$FC <- train_vcts[,i] # # run GLM
 #   fit <- lme(FC~task*diagnosis*age*tsnr*mov, random = ~1|subjects, data=df.temp, control=(msMaxIter=1000))
 #   result = anova(fit)
 #   for (k in 1:nrow(result))
 #   {
 #     fmats[i,k] <- result[k,3]
 #     pmats[i,k] <- result[k,4]
 #   }
 # }
 # close(pb)
  
  
  
  # THIS OPTION WORKS!!! Also on Grace
  # print("Option 1: Drop random intercepts")
  # ctrl <- lmeControl(opt='optim');
  # for (i in 1:ncol(train_vcts))
  # { 
  #   setTxtProgressBar(pb, i)
  #   df.temp$FC <- train_vcts[,i] # # run GLM
  #   fit <- lme(FC~task*age, random = ~0+task|subjects, control=ctrl, data=df.temp)
  #   result = anova(fit)
  #   for (k in 1:nrow(result))
  #   {
  #     fmats[i,k] <- result[k,3]
  #     pmats[i,k] <- result[k,4]
  #   }
  # }
  # close(pb)
 
  print("Option 1: Drop random intercepts,  lmeControl(opt='optim', complete fixed effects structure")
  ctrl <- lmeControl(opt='optim');
  for (i in 1:ncol(train_vcts))
  { 
    setTxtProgressBar(pb, i)
    df.temp$FC <- train_vcts[,i] # # run GLM
    fit <- lme(FC~task*diagnosis*age*tsnr*mov, random = ~0+task|subjects, control=ctrl, data=df.temp)
    result = anova(fit)
    for (k in 1:nrow(result))
    {
      fmats[i,k] <- result[k,3]
      pmats[i,k] <- result[k,4]
    }
  }
  close(pb)
 
  
  # TRY THIS OPTION TOO, IT MAY TAKE TOO LONG
  # --- Option 2: Random slopes & intercepts assuming covariance
  #print("Option 2: Random slopes & intercepts assuming covariance, control=ctrl")
  #ctrl <- lmeControl(opt='optim');
  #
  # for (i in 1:ncol(train_vcts))
  # { 
  #   setTxtProgressBar(pb, i)
  #   df.temp$FC <- train_vcts[,i] # # run GLM
  #   fit <- lme(FC~task*diagnosis*age*tsnr*mov, random=~1+task|subjects,  control=ctrl, data=df.temp)
  #   result = anova(fit)
  #   for (k in 1:nrow(result))
  #   {
  #     fmats[i,k] <- result[k,3]
  #     pmats[i,k] <- result[k,4]
  #   }
  # }
  # close(pb)
#
  
  # THIS OPTION DOES NOT CONVERGE
  # --- Option 3: Random slopes & intercepts NOT assuming covariance -- ID: 42192854
  # print("Option 3: Random slopes & intercepts NOT assuming covariance")
  #for (i in 1:ncol(train_vcts)) 
  #{ 
  #  setTxtProgressBar(pb, i)
  #  df.temp$FC <- train_vcts[,i] # # run GLM
  #  fit <- lme(FC~task*diagnosis*age*tsnr*mov, random = list(subjects = pdDiag(~ task)), data=df.temp, control=(msMaxIter=1000))
  #  result = anova(fit)
  #  for (k in 1:nrow(result))
  #  {
  #    fmats[i,k] <- result[k,3]
  #    pmats[i,k] <- result[k,4]
  #  }
  # }
  # close(pb)
 
  # THIS OPTION DOES NOT CONVERGE
  # --- Option 4: Random slopes & intercepts NOT assuming covariance with  SIMPLIFIED structure (no diagnosis term)
  # print("Option 4: Random slopes & intercepts NOT assuming covariance with  SIMPLIFIED structure (no diagnosis term)")
  # for (i in 1:ncol(train_vcts))
  # { 
  #   setTxtProgressBar(pb, i)
  #   df.temp$FC <- train_vcts[,i] # # run GLM
  #   fit <- lme(FC~task*age*tsnr*mov, random = list(subjects = pdDiag(~ task)), control=ctrl, data=df.temp)
  #   result = anova(fit)
  #   for (k in 1:nrow(result))
  #   {
  #     fmats[i,k] <- result[k,3]
  #     pmats[i,k] <- result[k,4]
  #   }
  # }
  # close(pb)
 
 
  #i=10
  # for (i in 1:1)
  # { 
  #   setTxtProgressBar(pb, i)
  #   df.temp$FC <- train_vcts[,i] # # run GLM
  #   fit <- lme(FC~task*diagnosis*age*tsnr*mov, random = list(subjects = pdDiag(~ task)), data=df.temp, control=(msMaxIter=1000))
  #   result = anova(fit)
  #   for (k in 1:nrow(result))
  #   {
  #     fmats[i,k] <- result[k,3]
  #     pmats[i,k] <- result[k,4]
  #   }
  # }
  # close(pb)
  
  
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
 
 # 0.05, 0.01, 0.001, 0.0001, 0.00001
 thresh = c(1.90e-07) # , 0.05, 0.01, 0.001, 0.0000003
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

     # --- Create vectors for training dataset (80% of sample)
     # Sum all relevant edges for REST scans
     no_sub<-length(neuralarray_rest_train)/nrow(neuralarray_rest_train)/ncol(neuralarray_rest_train)
     train_sum_rest <-matrix(0,nrow=(no_sub),ncol=1)
     for(ss in 1:nrow(train_sum_rest))
     { train_sum_rest[ss]<-sum(neuralarray_rest_train[,,ss]*mask)/2
     }; write.csv(train_sum_rest, file = "train_sum_rest.csv")
     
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
     # Sum all relevant edges for REST scans
     no_sub_test<-length(neuralarray_rest_test)/nrow(neuralarray_rest_test)/ncol(neuralarray_rest_test)
     test_sum_rest <-matrix(0,nrow=(no_sub_test),ncol=1)
     for(ss in 1:nrow(test_sum_rest))
     { test_sum_rest[ss]<-sum(neuralarray_rest_test[,,ss]*mask)/2
     }; write.csv(test_sum_rest, file = "test_sum_rest.csv")
     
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
     # ------------- Build SVM with 80% of Sample - Movie 1 ---------
     #---------------------------------------------------------------
     #behavior<-read.csv(("state.csv"),header=FALSE)
     #FC<-read.csv(("train_sum_movie_rest.csv"),header=FALSE); colnames(FC) = c("FC")
     data_rest=data.frame(FC=train_sum_rest, behavior=as.factor(df.full$state_rest[train.id]), subjects=factor(df.full$subjects[train.id], levels = c(1:136)))
     data_movie1=data.frame(FC=train_sum_movie1, behavior=df.full$state_movie1[train.id], subjects=factor(df.full$subjects[train.id], levels = c(1:136)))
     dat=rbind(data_rest, data_movie1); colnames(dat) <- c("FC", "behavior", "subjects")
     
     write.table(dat, paste0("iter", iter, "__SVM_data_train_movie1.csv"), row.names=FALSE, col.names=FALSE, sep=",")
     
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
     print("Saving SVM Results...")
     predictions_movie1_train = c(predrest, predmovie) # rest=2, movie=1
     ConfusionTable_movie1_train = table(predictions_movie1_train,dat$behavior)
     ROC_movie1_train <- evalmod(scores = predictions_movie1_train, labels = dat$behavior)
     ACC_movie1_train <- evalmod(scores = predictions_movie1_train, labels = dat$behavior, mode="basic")
     AUC_movie1_train <- auc(ROC_movie1_train)
     fitted_movie1_train = c(fittedrest, fittedmovie)
     #rocplot(fitted, dat$behavior, main="Training Data") # create plot
     
     # Save Results
     predictions.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV-", value, "-LOOCV-157__train_predictions.csv", sep = ""); write.csv(predictions_movie1_train, file= predictions.name)
     fittedValues.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV--", value, "-LOOCV-157__train_fittedValues.csv", sep = ""); write.csv(fitted_movie1_train, file= fittedValues.name)
     ConfusionTable.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__train_ConfusionTable.csv", sep = ""); write.csv(ConfusionTable_movie1_train, file= ConfusionTable.name)
     ROC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ROC_train.pdf", sep = ""); pdf(ROC.name, width = 8, height = 3); autoplot(ROC_movie1_train); dev.off()
     ACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ACC_train.pdf", sep = ""); pdf(ACC.name, width = 16, height = 8); autoplot(ACC_movie1_train); dev.off()
     AUC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__train_AUC.csv", sep = ""); write.csv(AUC_movie1_train, file= AUC.name)
     #png("term2_N125_80perc_all_CV-0.001-LOOCV-157__ROC_train2.png", width = 5, height = 4, units = 'in', res = 800); rocplot(fitted, dat$behavior, main="Training Data"); dev.off()
     #ROC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ROC_train.png", sep = ""); png(ROC.name, width = 7, height = 4, units = 'in', res = 800); autoplot(ROC); dev.off()
     #ACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ACC_train.png", sep = ""); png(ACC.name, width = 14, height = 8, units = 'in', res = 800); autoplot(ACC); dev.off()
     
     
     
     #---------------------------------------------------------------
     # ------------- Build SVM with 80% of Sample - Movie 2 ---------
     #---------------------------------------------------------------
     #behavior<-read.csv(("state.csv"),header=FALSE)
     #FC<-read.csv(("train_sum_movie_rest.csv"),header=FALSE); colnames(FC) = c("FC")
     data_rest=data.frame(FC=train_sum_rest, behavior=as.factor(df.full$state_rest[train.id]), subjects=factor(df.full$subjects[train.id], levels = c(1:136)))
     data_movie2=data.frame(FC=train_sum_movie2, behavior=df.full$state_movie2[train.id], subjects=factor(df.full$subjects[train.id], levels = c(1:136)))
     data_train2=rbind(data_rest, data_movie2); colnames(data_train2) <- c("FC", "behavior", "subjects")
     
     write.table(data_train2, paste0("iter", iter, "__SVM_data_train_movie2.csv"), row.names=FALSE, col.names=FALSE, sep=",")
     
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
       leftout = data_train2$subjects[sub]
       train_dat <- data_train2[data_train2$subjects != leftout, ]
       test_dat <- data_train2[data_train2$subjects == leftout, ]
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
     print("Saving SVM Results...")
     predictions_movie2_train = c(predrest, predmovie) # rest=2, movie=1
     ConfusionTable_movie2_train  = table(predictions_movie2_train,data_train2$behavior)
     ROC_movie2_train  <- evalmod(scores = predictions_movie2_train, labels = data_train2$behavior)
     ACC_movie2_train <- evalmod(scores = predictions_movie2_train, labels = data_train2$behavior, mode="basic")
     AUC_movie2_train <- auc(ROC_movie2_train)
     fitted_movie2_train = c(fittedrest, fittedmovie)
     #rocplot(fitted, dat$behavior, main="Training Data") # create plot
     
     # Save Results
     predictions.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV-", value, "-LOOCV-157__train2_predictions.csv", sep = ""); write.csv(predictions_movie2_train, file= predictions.name)
     fittedValues.name = paste("iter", iter, "__term", term, "_N125_80perc_all_CV--", value, "-LOOCV-157__train2_fittedValues.csv", sep = ""); write.csv(fitted_movie2_train, file= fittedValues.name)
     ConfusionTable.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__train2_ConfusionTable.csv", sep = ""); write.csv(ConfusionTable_movie2_train, file= ConfusionTable.name)
     AUC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__train_AUC.csv", sep = ""); write.csv(AUC_movie2_train, file= AUC.name)
     #ROC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ROC_train.pdf", sep = ""); pdf(ROC.name, width = 8, height = 3); autoplot(ROC_movie2_train); dev.off()
     #ACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ACC_train.pdf", sep = ""); pdf(ACC.name, width = 16, height = 8); autoplot(ACC_movie2_train); dev.off()
     #png("term2_N125_80perc_all_CV-0.001-LOOCV-157__ROC_train2.png", width = 5, height = 4, units = 'in', res = 800); rocplot(fitted, dat$behavior, main="Training Data"); dev.off()
     #ROC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ROC_train.png", sep = ""); png(ROC.name, width = 7, height = 4, units = 'in', res = 800); autoplot(ROC); dev.off()
     #ACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ACC_train.png", sep = ""); png(ACC.name, width = 14, height = 8, units = 'in', res = 800); autoplot(ACC); dev.off()
     
     # ---------------------------------------Prediction: SVM with left-out sample ----------------------------------------------------
     
     #---------------------------------------------------------------
     # ------ Run SVM model with 20% of Sample - Movie 1 ------------
     #---------------------------------------------------------------
     #FC<-read.csv(("test_sum_movie_rest.csv"),header=FALSE); colnames(FC) <- c("FC")
     dat_rest=data.frame(FC=test_sum_rest, behavior=as.factor(df.full$state_rest[test.id]), subjects=factor(df.full$subjects[test.id], levels = c(1:136)))
     dat_movie1=data.frame(FC=test_sum_movie1, behavior=df.full$state_movie1[test.id], subjects=factor(df.full$subjects[test.id], levels = c(1:136)))
     data_test <- rbind(dat_rest, dat_movie1); colnames(data_test) <- c("FC", "behavior", "subjects")
     
     write.table(data_test, paste0("iter", iter, "__SVM_data_test_movie1.csv"), row.names=FALSE, col.names=FALSE, sep=",")
     
     # data_rest=data.frame(FC=train_sum[train.id], behavior=as.factor(df.full$state_rest[train.id]), subjects=as.factor(df.full$subjects[train.id]))
     # data_movie=data.frame(FC=train_sum[test.id], behavior=df.full$state_movie[train.id], subjects=as.factor(df.full$subjects[train.id]))
     # dat=rbind(data_rest, data_movie); colnames(dat) <- c("FC", "behavior", "subjects")
     
     print("Running SVM Model on Test data...")
     tuned.out <- tune(svm, behavior ~ ., data = dat, kernel="linear", ranges=list(cost=c(0.001, 0.01, 0.1, 1,5,10,100)))
     bestmod=tuned.out$best.model
     
     # SVM Results
     print("Saving SVM Results...")
     ypred_movie1_test <- predict(bestmod, data_test, type = "response")
     ypredictions_movie1_test = as.numeric(ypred_movie1_test)
     yfitted_movie1_test  <- attributes(predict(bestmod, data_test, decision.values=TRUE))$decision.values # negative values belong to 2, positive to 1
     yConfusionTable_movie1_test  <- table(ypred_movie1_test, data_test$behavior)
     yROC_movie1_test  <- evalmod(scores = ypredictions_movie1_test, labels = data_test$behavior)
     yACC_movie1_test  <- evalmod(scores = ypredictions_movie1_test, labels = data_test$behavior, mode="basic")
     yAUC_movie1_test  <- auc(yROC_movie1_test)
     
     # Save Results
     ypredictions.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__test_predictions.csv", sep = ""); write.csv(ypredictions_movie1_test , file= ypredictions.name)
     yfittedValues.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV--", value, "-LOOCV-157__test_fittedValues.csv", sep = ""); write.csv(yfitted_movie1_test , file= yfittedValues.name)
     yConfusionTable.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__test_ConfusionTable.csv", sep = ""); write.csv(yConfusionTable_movie1_test , file= yConfusionTable.name)
     yAUC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__test_AUC.csv", sep = ""); write.csv(yAUC_movie1_test , file= yAUC.name)
     #yROC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ROC_test.pdf", sep = ""); pdf(yROC.name, width = 8, height = 3); autoplot(yROC_movie1_test ); dev.off()
     #yACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ACC_test.pdf", sep = ""); pdf(yACC.name, width = 16, height = 8); autoplot(yACC_movie1_test ); dev.off()
     #png("term2_N125_80perc_all_CV-0.001-LOOCV-157__ROC_test2.png", width = 5, height = 4, units = 'in', res = 800); rocplot(yfitted, data_test$behavior, main="testing Data"); dev.off()
     #yROC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ROC_test.png", sep = ""); png(yROC.name, width = 7, height = 4, units = 'in', res = 800); autoplot(yROC); dev.off()
     #yACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ACC_test.png", sep = ""); png(yACC.name, width = 14, height = 8, units = 'in', res = 800); autoplot(yACC); dev.off()
     
     #---------------------------------------------------------------
     # ------ Run SVM model with 20% of Sample - Movie 2 ------------
     #---------------------------------------------------------------
     #FC<-read.csv(("test_sum_movie_rest.csv"),header=FALSE); colnames(FC) <- c("FC")
     dat_rest=data.frame(FC=test_sum_rest, behavior=as.factor(df.full$state_rest[test.id]), subjects=factor(df.full$subjects[test.id], levels = c(1:136)))
     dat_movie2=data.frame(FC=test_sum_movie2, behavior=df.full$state_movie2[test.id], subjects=factor(df.full$subjects[test.id], levels = c(1:136)))
     data_test2 <- rbind(dat_rest, dat_movie2); colnames(data_test2) <- c("FC", "behavior", "subjects")
     
     write.table(data_test2, paste0("iter", iter, "__SVM_data_test_movie2.csv"), row.names=FALSE, col.names=FALSE, sep=",")
     
     # data_rest=data.frame(FC=train_sum[train.id], behavior=as.factor(df.full$state_rest[train.id]), subjects=as.factor(df.full$subjects[train.id]))
     # data_movie=data.frame(FC=train_sum[test.id], behavior=df.full$state_movie[train.id], subjects=as.factor(df.full$subjects[train.id]))
     # dat=rbind(data_rest, data_movie); colnames(dat) <- c("FC", "behavior", "subjects")
     
     print("Running SVM Model on Test data...")
     tuned.out <- tune(svm, behavior ~ ., data = dat, kernel="linear", ranges=list(cost=c(0.001, 0.01, 0.1, 1,5,10,100)))
     bestmod=tuned.out$best.model
     
     # SVM Results
     print("Saving SVM Results...")
     ypred2_movie2_test  <- predict(bestmod, data_test2, type = "response")
     ypredictions2_movie2_test = as.numeric(ypred2_movie2_test)
     yfitted2_movie2_test <- attributes(predict(bestmod, data_test2, decision.values=TRUE))$decision.values # negative values belong to 2, positive to 1
     yConfusionTable2_movie2_test <- table(ypred2_movie2_test, data_test2$behavior)
     yROC2_movie2_test <- evalmod(scores = ypredictions2_movie2_test, labels = data_test2$behavior)
     yACC2_movie2_test <- evalmod(scores = ypredictions2_movie2_test, labels = data_test2$behavior, mode="basic")
     yAUC2_movie2_test <- auc(yROC2_movie2_test)
     
     # Save Results
     ypredictions.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__test2_predictions.csv", sep = ""); write.csv(ypredictions2_movie2_test, file= ypredictions.name)
     yfittedValues.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV--", value, "-LOOCV-157__test2_fittedValues.csv", sep = ""); write.csv(yfitted2_movie2_test, file= yfittedValues.name)
     yConfusionTable.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__test2_ConfusionTable.csv", sep = ""); write.csv(yConfusionTable2_movie2_test, file= yConfusionTable.name)
     yAUC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__test2_AUC.csv", sep = ""); write.csv(yAUC2_movie2_test, file= yAUC.name)
     #yROC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ROC_test.pdf", sep = ""); pdf(yROC.name, width = 8, height = 3); autoplot(yROC2_movie2_test); dev.off()
     #yACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ACC_test.pdf", sep = ""); pdf(yACC.name, width = 16, height = 8); autoplot(yACC2_movie2_test); dev.off()
     #png("term2_N125_80perc_all_CV-0.001-LOOCV-157__ROC_test2.png", width = 5, height = 4, units = 'in', res = 800); rocplot(yfitted, data_test2$behavior, main="testing Data"); dev.off()
     #yROC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ROC_test.png", sep = ""); png(yROC.name, width = 7, height = 4, units = 'in', res = 800); autoplot(yROC); dev.off()
     #yACC.name = paste("iter", iter, "__term", term, "N125_80perc_all_CV-", value, "-LOOCV-157__ACC_test.png", sep = ""); png(yACC.name, width = 14, height = 8, units = 'in', res = 800); autoplot(yACC); dev.off()
     
     }
   iteration.completed = paste("PRIMENET iteration ", iter, " finished",  sep = "")
   print(iteration.completed)
   print("------------------------------------------------------------------------")
 }
 print("PRIMENET successfully completed")
 warnings = warnings(); write.table(warnings, paste0("warnings.csv"), row.names=FALSE, col.names=TRUE, sep=",")
}
 
