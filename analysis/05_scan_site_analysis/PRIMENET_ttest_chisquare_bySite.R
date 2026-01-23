#---------------------------------------------------------------
#--------- t-test with continuous variables --------------------
#---------------------------------------------------------------

# --- Methods NeuroImage: t-tests by movie
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
cont.dvs <- read.csv("rest1_movie1_selection_n157_MatchedDemographics_May2020.csv", header=TRUE)
head(cont.dvs)
sapply(cont.dvs, class)

# - tSNR
mean(cont.dvs$movie1_tsnr_y); sd(cont.dvs$movie1_tsnr_y) # 70.35364, 15.26408
mean(cont.dvs$movie2_tsnr_y); sd(cont.dvs$movie2_tsnr_y) # 62.84489, 12.79486
tSNR.test = t.test(cont.dvs$movie1_tsnr_y, cont.dvs$movie2_tsnr_y)
tSNR.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1_tsnr_y and cont.dvs$movie2_tsnr_y
# t = 4.4287, df = 265.89, p-value = 1.386e-05
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   4.170477 10.847013
# sample estimates:
#   mean of x mean of y 
# 70.35364  62.84489 

# - mov (percent of frames retained)
mean(cont.dvs$movie1_mov_y); sd(cont.dvs$movie1_mov_y) # 92.64058,  9.890205
mean(cont.dvs$movie2_mov_y); sd(cont.dvs$movie2_mov_y) # 92.75072, 8.997086
mov.test = t.test(cont.dvs$movie1_mov_y, cont.dvs$movie2_mov_y)
mov.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1_mov_y and cont.dvs$movie2_mov_y
# t = -0.096775, df = 271.58, p-value = 0.923
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -2.350866  2.130578
# sample estimates:
#   mean of x mean of y 
# 92.64058  92.75072 


# - DVARS
mean(cont.dvs$dvars3); sd(cont.dvs$dvars3) # 338.3178,  53.13751
mean(cont.dvs$dvars4); sd(cont.dvs$dvars4) # 338.1173, 45.82899
dvars.test = t.test(cont.dvs$dvars3, cont.dvs$dvars4)
dvars.test
# Welch Two Sample t-test
# 
# data:  cont.dvs$dvars3 and cont.dvs$dvars4
# t = 0.033567, df = 268.21, p-value = 0.9732
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -11.56002  11.96104
# sample estimates:
#   mean of x mean of y 
# 338.3178  338.1173 

# - FD
mean(cont.dvs$fd3); sd(cont.dvs$fd3) # 0.2530805,  0.1958526
mean(cont.dvs$fd4); sd(cont.dvs$fd4) # 0.2513865, 0.1707818
dvars.test = t.test(cont.dvs$fd3, cont.dvs$fd4)
dvars.test
# Welch Two Sample t-test
# 
# data:  cont.dvs$dvars3 and cont.dvs$dvars4
# t = 0.033567, df = 268.21, p-value = 0.9732
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -11.56002  11.96104
# sample estimates:
#   mean of x mean of y 
# 338.3178  338.1173 



# -- Remove participants to increase tSNR in movie 2 (n=84_)

setwd("/Users/ss2569/Desktop")
cont.dvs <- read.csv("tsnr_final.csv", header=TRUE)
head(cont.dvs)
sapply(cont.dvs, class)

# - tSNR
mean(cont.dvs$movie1_tsnr_y); sd(cont.dvs$movie1_tsnr_y) # 71.26499, 16.78968
mean(cont.dvs$movie2_tsnr_y); sd(cont.dvs$movie2_tsnr_y) # 69.87742, 8.613837
tSNR.test = t.test(cont.dvs$movie1_tsnr_y, cont.dvs$movie2_tsnr_y)
tSNR.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1_tsnr_y and cont.dvs$movie2_tsnr_y
# t = 0.67393, df = 123.86, p-value = 0.5016
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -2.687666  5.462816
# sample estimates:
#   mean of x mean of y 
# 71.26499  69.87742 

# - FD
mean(cont.dvs$fd3); sd(cont.dvs$fd3) # 70.35364, 15.26408
mean(cont.dvs$fd4); sd(cont.dvs$fd4) # 62.84489, 12.79486
tSNR.test = t.test(cont.dvs$fd3, cont.dvs$fd4)
tSNR.test
# 
# Welch Two Sample t-test
# 
# data:  cont.dvs$fd3 and cont.dvs$fd4
# t = 2.6342, df = 102.77, p-value = 0.009738
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   0.01542717 0.10944922
# sample estimates:
#   mean of x mean of y 
# 0.2443193 0.1818812 


# - DVARS
mean(cont.dvs$dvars3); sd(cont.dvs$dvars3) # 338.1017, 59.62458
mean(cont.dvs$dvars4); sd(cont.dvs$dvars4) # 324.0877, 39.45338
tSNR.test = t.test(cont.dvs$dvars3, cont.dvs$dvars4)
tSNR.test


# Welch Two Sample t-test
# 
# data:  cont.dvs$dvars3 and cont.dvs$dvars4
# t = 1.7965, df = 143.99, p-value = 0.07451
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -1.404906 29.433002
# sample estimates:
#   mean of x mean of y 
# 338.1017  324.0877 

# - mov
mean(cont.dvs$movie1_mov_y); sd(cont.dvs$movie1_mov_y) # 92.9381, 10.12205
mean(cont.dvs$movie2_mov_y); sd(cont.dvs$movie2_mov_y) # 96.59841, 4.507536
mov.test = t.test(cont.dvs$movie1_mov_y, cont.dvs$movie2_mov_y)
mov.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1_mov_y and cont.dvs$movie2_mov_y
# t = -3.0276, df = 114.67, p-value = 0.003045
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -6.055112 -1.265519
# sample estimates:
#   mean of x mean of y 
# 92.93810  96.59841 




# -- REST 1 vers Movie 2 DM comparisons with n=138
setwd("/Users/ss2569/Desktop")
cont.dvs <- read.csv("tsnr_final.csv", header=TRUE)
head(cont.dvs)
sapply(cont.dvs, class)

# - tSNR
mean(cont.dvs$rest1_mov_y); sd(cont.dvs$rest1_mov_y) # 71.26499, 16.78968
mean(cont.dvs$movie2_tsnr_y); sd(cont.dvs$movie2_tsnr_y) # 69.87742, 8.613837
tSNR.test = t.test(cont.dvs$rest1_mov_y, cont.dvs$movie2_tsnr_y)
tSNR.test








# --- Methods NeuroImage: t-tests by Site
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
cont.dvs <- read.csv("rest1_movie1_selection_n157_MatchedDemographics_May2020.csv", header=TRUE)

head(cont.dvs)
sapply(cont.dvs, class)

cont.dvs$MRI_Track.Scan_Location = as.factor(cont.dvs$MRI_Track.Scan_Location)
levels(cont.dvs$MRI_Track.Scan_Location)
head(cont.dvs)
colnames(cont.dvs)

# subset by site
rubic = subset(cont.dvs, MRI_Track.Scan_Location == 2)
cbic = subset(cont.dvs, MRI_Track.Scan_Location == 3)


# --------- age
head(cbic)
#            ID MRI_Track.Scan_Location Age ParentEdu rest1_tsnr movie1_tsnr rest1_mov movie1_mov

mean(rubic$Age); sd(rubic$Age)
mean(cbic$Age); sd(cbic$Age)
age.test = t.test(cbic$Age, rubic$Age)
age.test

# --- Movie-Rest NeuroImage
# Welch Two Sample t-test
# 
# data:  cbic$Age and rubic$Age
# t = -0.35272, df = 108.07, p-value = 0.725
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -1.2950134  0.9037478
# sample estimates:
#   mean of x mean of y  
# 11.12255  11.31818 


# --- Methods NeuroImage
# Welch Two Sample t-test
# 
# data:  cbic$Age and rubic$Age
# t = 0.63983, df = 75.299, p-value = 0.5242
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.8455763  1.6458211
# sample estimates:
#   mean of x mean of y 
# 11.57907  11.17895 


# --------- Parental Education
mean(rubic$ParentEdu, na.rm=TRUE); sd(rubic$ParentEdu, na.rm=TRUE)
mean(cbic$ParentEdu, na.rm=TRUE); sd(cbic$ParentEdu, na.rm=TRUE)
ParentEdu.test = t.test(cbic$ParentEdu, rubic$ParentEdu, na.rm=TRUE)
ParentEdu.test

# Welch Two Sample t-test
# 
# data:  cbic$ParentEdu and rubic$ParentEdu
# t = 2.5737, df = 108.57, p-value = 0.01141
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   0.4369987 3.3651105
# sample estimates:
#   mean of x mean of y 
# 17.33654  15.43548 

# --------- Rest tSNR
mean(rubic$rest1_tsnr, na.rm=TRUE); sd(rubic$rest1_tsnr, na.rm=TRUE)
mean(cbic$rest1_tsnr, na.rm=TRUE); sd(cbic$rest1_tsnr, na.rm=TRUE)
rest1_tsnr.test = t.test(cbic$rest1_tsnr, rubic$rest1_tsnr, na.rm=TRUE)
rest1_tsnr.test
# 
# Welch Two Sample t-test
# 
# data:  cbic$rest1_tsnr and rubic$rest1_tsnr
# t = -1.6901, df = 114.66, p-value = 0.09373
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -8.4898627  0.6724924
# sample estimates:
#   mean of x mean of y 
# 66.31063  70.21931 

colnames(cont.dvs)
# --------- Movie 1 tSNR
mean(rubic$movie1TP_bold6_tsnr, na.rm=TRUE); sd(rubic$movie1TP_bold6_tsnr, na.rm=TRUE)
mean(cbic$movie1TP_bold6_tsnr, na.rm=TRUE); sd(cbic$movie1TP_bold6_tsnr, na.rm=TRUE)
movie1_tsnr.test = t.test(cbic$movie1TP_bold6_tsnr, rubic$movie1TP_bold6_tsnr, na.rm=TRUE)
movie1_tsnr.test

# --- Methods NeuroImage
# Welch Two Sample t-test
# 
# data:  cbic$movie1_tsnr and rubic$movie1_tsnr
# t = -3.7676, df = 95.33, p-value = 0.0002854
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -14.534730  -4.503424
# sample estimates:
#   mean of x mean of y 
# 63.80065  73.31973 


# --------- Movie 2 tSNR
mean(rubic$movie2_tsnr, na.rm=TRUE); sd(rubic$movie2_tsnr, na.rm=TRUE)
mean(cbic$movie2_tsnr, na.rm=TRUE); sd(cbic$movie2_tsnr, na.rm=TRUE)
movie2_tsnr.test = t.test(cbic$movie2_tsnr, rubic$movie2_tsnr, na.rm=TRUE)
movie2_tsnr.test

# --- Methods NeuroImage
# Welch Two Sample t-test
# 
# data:  cbic$movie2_tsnr and rubic$movie2_tsnr
# t = -0.90303, df = 84.563, p-value = 0.3691
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -6.691945  2.512027
# sample estimates:
#   mean of x mean of y 
# 61.40615  63.49611 


colnames(cont.dvs)
# --------- Rest DVARS
mean(rubic$rest1_dvars_raw, na.rm=TRUE); sd(rubic$rest1_dvars_raw, na.rm=TRUE)
mean(cbic$rest1_dvars_raw, na.rm=TRUE); sd(cbic$rest1_dvars_raw, na.rm=TRUE)
rest1_dvars.test = t.test(cbic$rest1_dvars_raw, rubic$rest1_dvars_raw, na.rm=TRUE)
rest1_tsnr.test
# 
# Welch Two Sample t-test
# 
# data:  cbic$rest1_dvars_raw and rubic$rest1_dvars_raw
# t = 3.7053, df = 111.81, p-value = 0.00033
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   15.94165 52.58847
# sample estimates:
#   mean of x mean of y 
# 362.2359  327.9709 


colnames(cont.dvs)
# --------- Movie 1 DVARS
mean(rubic$movie1TP_bold6_dvars_raw, na.rm=TRUE); sd(rubic$movie1TP_bold6_dvars_raw, na.rm=TRUE)
mean(cbic$movie1TP_bold6_dvars_raw, na.rm=TRUE); sd(cbic$movie1TP_bold6_dvars_raw, na.rm=TRUE)
movie1_dvars.test = t.test(cbic$movie1TP_bold6_dvars_raw, rubic$movie1TP_bold6_dvars_raw, na.rm=TRUE)
movie1_dvars.test

# --- Methods NeuroImage
# Welch Two Sample t-test
# 
# data:  cbic$movie1_tsnr and rubic$movie1_tsnr
# t = -3.7676, df = 95.33, p-value = 0.0002854
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -14.534730  -4.503424
# sample estimates:
#   mean of x mean of y 
# 63.80065  73.31973 



colnames(cont.dvs)
# --------- Rest DVARSme
mean(rubic$rest1_dvarsme_raw, na.rm=TRUE); sd(rubic$rest1_dvarsme_raw, na.rm=TRUE)
mean(cbic$rest1_dvarsme_raw, na.rm=TRUE); sd(cbic$rest1_dvarsme_raw, na.rm=TRUE)
rest1_dvarsme.test = t.test(cbic$rest1_dvarsme_raw, rubic$rest1_dvarsme_raw, na.rm=TRUE)
rest1_dvarsme.test
# 
# Welch Two Sample t-test
# 
# data:  cbic$rest1_dvarsme_raw and rubic$rest1_dvarsme_raw
# t = -0.70318, df = 138.3, p-value = 0.4831
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.03611966  0.01716853
# sample estimates:
#   mean of x mean of y 
# 1.047056  1.056531 


colnames(cont.dvs)
# --------- Movie 1 DVARSme
mean(rubic$movie1TP_bold6_dvarsme_raw, na.rm=TRUE); sd(rubic$movie1TP_bold6_dvarsme_raw, na.rm=TRUE)
mean(cbic$movie1TP_bold6_dvarsme_raw, na.rm=TRUE); sd(cbic$movie1TP_bold6_dvarsme_raw, na.rm=TRUE)
movie1_dvarsme.test = t.test(cbic$movie1TP_bold6_dvarsme_raw, rubic$movie1TP_bold6_dvarsme_raw, na.rm=TRUE)
movie1_dvarsme.test
# 
# Welch Two Sample t-test
# 
# data:  cbic$movie1TP_bold6_dvarsme_raw and rubic$movie1TP_bold6_dvarsme_raw
# t = 0.75622, df = 85.944, p-value = 0.4516
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.02696278  0.06007002
# sample estimates:
#   mean of x mean of y 
# 1.088952  1.072398 


# --------- rest1_mov
mean(rubic$rest1_mov, na.rm=TRUE); sd(rubic$rest1_mov, na.rm=TRUE)
mean(cbic$rest1_mov, na.rm=TRUE); sd(cbic$rest1_mov, na.rm=TRUE)
rest1_mov.test = t.test(cbic$rest1_mov, rubic$rest1_mov, na.rm=TRUE)
rest1_mov.test

# --- Methods NeuroImage
# Welch Two Sample t-test
# 
# data:  cbic$rest1_mov and rubic$rest1_mov
# t = -0.61576, df = 70.215, p-value = 0.54
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -4.546442  2.401297
# sample estimates:
#   mean of x mean of y 
# 93.73023  94.80281 



# --------- movie1_mov
mean(rubic$movie1_mov, na.rm=TRUE); sd(rubic$movie1_mov, na.rm=TRUE)
mean(cbic$movie1_mov, na.rm=TRUE); sd(cbic$movie1_mov, na.rm=TRUE)
movie1_mov.test = t.test(cbic$movie1_mov, rubic$movie1_mov, na.rm=TRUE)
movie1_mov.test

# --- Methods NeuroImage
# Welch Two Sample t-test
# 
# data:  cbic$movie1_mov and rubic$movie1_mov
# t = 0.40578, df = 106.56, p-value = 0.6857
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -2.579962  3.907942
# sample estimates:
#   mean of x mean of y 
# 93.09767  92.43368 

# --------- movie2_mov
mean(rubic$movie2_mov, na.rm=TRUE); sd(rubic$movie2_mov, na.rm=TRUE)
mean(cbic$movie2_mov, na.rm=TRUE); sd(cbic$movie2_mov, na.rm=TRUE)
movie2_mov.test = t.test(cbic$movie2_mov, rubic$movie2_mov, na.rm=TRUE)
movie2_mov.test

# --- Methods NeuroImage
# Welch Two Sample t-test
# 
# data:  cbic$movie2_mov and rubic$movie2_mov
# t = 1.3221, df = 94.415, p-value = 0.1893
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -1.030144  5.137077
# sample estimates:
#   mean of x mean of y 
# 94.16434  92.11088 


# --- Methods NeuroImage


#---------------------------------------------------------------
#--------- t-test with continuous variables --------------------
#---------------------------------------------------------------
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/demographics")
#cont.dvs <- read.csv("movie-rest-continuous.csv", header=TRUE)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/demographics")
cont.dvs <- read.csv("rest1_movies1-2_selection_n138_MatchedDemographics.csv", header=TRUE)

head(cont.dvs)
sapply(cont.dvs, class)

cont.dvs$MRI_Track.Scan_Location = as.factor(cont.dvs$MRI_Track.Scan_Location)
levels(cont.dvs$MRI_Track.Scan_Location)
head(cont.dvs)

# subset by site
rubic = subset(cont.dvs, MRI_Track.Scan_Location == 2)
cbic = subset(cont.dvs, MRI_Track.Scan_Location == 3)


# --------- age
head(cbic)
#            ID MRI_Track.Scan_Location Age ParentEdu rest1_tsnr movie1_tsnr rest1_mov movie1_mov

mean(rubic$Age); sd(rubic$Age)
mean(cbic$Age); sd(cbic$Age)
age.test = t.test(cbic$Age, rubic$Age)
age.test

# --- Movie-Rest NeuroImage
# Welch Two Sample t-test
# 
# data:  cbic$Age and rubic$Age
# t = -0.35272, df = 108.07, p-value = 0.725
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -1.2950134  0.9037478
# sample estimates:
#   mean of x mean of y  
# 11.12255  11.31818 




#---------------------------------------------------------------
#------------------------ Chi-Square test ----------------------
#---------------------------------------------------------------
#cat.dvs <- read.csv("movie-rest-categorical.csv", header=TRUE)
head(cat.dvs)

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/demographics")
cat.dvs <- read.csv("movie1_2-rest-categorical_byAge.csv", header=TRUE)

# subset by site
rubic = subset(cat.dvs, MRI_Track.Scan_Location == 2)
cbic = subset(cat.dvs, MRI_Track.Scan_Location == 3)

mean(rubic$Sex)
mean(cbic$Sex)
mean(rubic$EHQ_bin,  na.rm=TRUE)
mean(cbic$EHQ_bin,  na.rm=TRUE)
mean(rubic$Diagnosis,  na.rm=TRUE)
mean(cbic$Diagnosis,  na.rm=TRUE)

library(plyr)

combos <- combn(ncol(cat.dvs),2)

adply(combos, 2, function(x) {
  test <- chisq.test(cat.dvs[, x[1]], cat.dvs[, x[2]], correct=FALSE)
  
  out <- data.frame("Row" = colnames(cat.dvs)[x[1]]
                    , "Column" = colnames(cat.dvs[x[2]])
                    , "Chi.Square" = round(test$statistic,3)
                    ,  "df"= test$parameter
                    ,  "p.value" = round(test$p.value, 3)
  )
  options(max.print = .Machine$integer.max)
  return(out)
})  

# movie-rest NeuroImage
#                   Row    Column Chi.Square df p.value
# MRI_Track.Scan_Location       Sex      0.541  1   0.462
# MRI_Track.Scan_Location   EHQ_bin      0.563  1   0.453
# MRI_Track.Scan_Location Diagnosis      2.994  1   0.084
#                     Sex   EHQ_bin      0.298  1   0.585
#                     Sex Diagnosis      0.055  1   0.815
#                 EHQ_bin Diagnosis      0.037  1   0.847# 


# Methods NeuroImage
#                  Row    Column Chi.Square df p.value
# MRI_Track.Scan_Location       Sex      0.119  1   0.730
# MRI_Track.Scan_Location Diagnosis      2.773  1   0.096
# MRI_Track.Scan_Location  ageGroup     11.404 11   0.410
# MRI_Track.Scan_Location   EHQ_bin      1.338  1   0.247
#                     Sex Diagnosis      0.027  1   0.871
#                     Sex  ageGroup     14.010 11   0.232
#                     Sex   EHQ_bin      0.472  1   0.492
#               Diagnosis  ageGroup     10.539 11   0.483
#               Diagnosis   EHQ_bin      0.071  1   0.790
#                ageGroup   EHQ_bin      8.156 11   0.699

