#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
library(hypergeo)
library(R.matlab)
library(stats)
library(traitr)
library(aod)
library(ggplot2)
library(glm2)
library(nlme)
library(gdata)
library(e1071)
library(kernlab)
library(e1071)
library(ISLR)
library(RColorBrewer)
library(caTools)
library(GGally)
library(kernlab)      # SVM methodology
library(ISLR)         # contains example data set "Khan"
library(ROCR)
library(abind)        # to merge arrays
library(precrec)


#---------------------------------------------------------------
#--------------- Load necessary datasets -----------------------
#---------------------------------------------------------------  
subjects <-read.csv(("subjects.csv"),header=FALSE)
age <-read.csv(("age.csv"),header=FALSE)
sex <-read.csv(("sex.csv"),header=FALSE)
diagnosis <-read.csv(("diagnosis.csv"),header=FALSE)

state_rest <-read.csv(("state_rest.csv"),header=FALSE)
tsnr_rest <-read.csv(("tsnr_rest.csv"),header=FALSE, fileEncoding="latin1")
mov_rest <-read.csv(("mov_rest.csv"),header=FALSE, fileEncoding="latin1")

state_movie <-read.csv(("state_movie.csv"),header=FALSE)
tsnr_movie <-read.csv(("tsnr_movie.csv"),header=FALSE, fileEncoding="latin1")
mov_movie <-read.csv(("mov_movie.csv"),header=FALSE, fileEncoding="latin1")


df.full = data.frame(subjects = subjects, age = age, sex = sex, diagnosis = diagnosis, state_rest = state_rest, 
                     tsnr_rest = tsnr_rest, mov_rest = mov_rest, state_movie = state_movie, tsnr_movie = tsnr_movie, mov_movie = mov_movie); 
                     colnames(df.full) <- c("subjects", "age", "sex", "diagnosis", "state_rest", "tsnr_rest", "mov_rest","state_movie", "tsnr_movie", "mov_movie")

subjects <-read.csv(("subjects.csv"),header=FALSE)
age <-read.csv(("age.csv"),header=FALSE)
sex <-read.csv(("sex.csv"),header=FALSE)
diagnosis <-read.csv(("diagnosis.csv"),header=FALSE)

state_rest <-read.csv(("state_rest.csv"),header=FALSE)
tsnr_rest <-read.csv(("tsnr_rest.csv"),header=FALSE, fileEncoding="latin1")
mov_rest <-read.csv(("mov_rest.csv"),header=FALSE, fileEncoding="latin1")

state_movie <-read.csv(("state_movie.csv"),header=FALSE)
tsnr_movie <-read.csv(("tsnr_movie.csv"),header=FALSE, fileEncoding="latin1")
mov_movie <-read.csv(("mov_movie.csv"),header=FALSE, fileEncoding="latin1")


df.full = data.frame(subjects = subjects, age = age, sex = sex, diagnosis = diagnosis, state_rest = state_rest, 
                     tsnr_rest = tsnr_rest, mov_rest = mov_rest, state_movie = state_movie, tsnr_movie = tsnr_movie, mov_movie = mov_movie); 
                     colnames(df.full) <- c("subjects", "age", "sex", "diagnosis", "state_rest", "tsnr_rest", "mov_rest","state_movie", "tsnr_movie", "mov_movie")

print(df.full)
write.csv(df.full, file="df_full.csv")
print("Script ran successfully!")

# print("Loading FC matrixes for movie scans, please wait...")
# neuralarray_movie <-readMat(("fcmatrices_movie_n157.mat"))
# neuralarray_movie<-neuralarray_movie[[1]] # dim(neuralarray_movie)
# print("Loading FC matrixes for rest scans, please wait...")
# neuralarray_rest <-readMat(("fcmatrices_rest_n157.mat"))
# neuralarray_rest<-neuralarray_rest[[1]] # dim(neuralarray_rest)
# 
# write.table(neuralarray_movie, paste0("neuralarray_movie.csv"), row.names=FALSE, col.names=FALSE, sep=",")
# write.table(neuralarray_rest, paste0("neuralarray_rest.csv"), row.names=FALSE, col.names=FALSE, sep=",")

