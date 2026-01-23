#---------------------------------------------------------------
#--------- t-test with continuous variables --------------------
#---------------------------------------------------------------
# Datasets analyzed: n=157, n=138, n78

# ----------------------------------------------
# ------ DATASET N157 --------------------------
# ----------------------------------------------
# THIS IS THE ORIGINAL DATASET FOR REST1 vs. MOVIE1 TP COMPARISON

# --- Methods NeuroImage: Sample n=157 (movie1 vers rest1)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
cont.dvs <- read.csv("rest1_movie1_selection_n157_MatchedDemographics_May2020.csv", header=TRUE)
#cont.dvs <- read.csv("rest1_movie1_selection_n102_MatchedDemographics_May2020.csv", header=TRUE)

head(cont.dvs)
sapply(cont.dvs, class)
colnames(cont.dvs)
# - tSNR
mean(cont.dvs$movie1TP_bold6_tsnr); sd(cont.dvs$movie1TP_bold6_tsnr) #  69.23371, 15.74813
mean(cont.dvs$rest1_tsnr); sd(cont.dvs$rest1_tsnr) # 68.85003, 14.07435
tSNR.test = t.test(cont.dvs$movie1TP_bold6_tsnr, cont.dvs$rest1_tsnr)
tSNR.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1_tsnr and cont.dvs$rest1_tsnr
# t = 0.22762, df = 308.14, p-value = 0.8201
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -2.933117  3.700480
# sample estimates:
#   mean of x mean of y 
# 69.23371  68.85003 


colnames(cont.dvs)
# - Mov (percent frames retained)
mean(cont.dvs$movie1TP_bold6_frames_retained_fd05); sd(cont.dvs$movie1TP_bold6_frames_retained_fd05) #  92.04841, 10.36516
mean(cont.dvs$rest1_frames_retained_fd05); sd(cont.dvs$rest1_frames_retained_fd05) # 94.08408, 9.156695
mov.test = t.test(cont.dvs$movie1TP_bold6_frames_retained_fd05, cont.dvs$rest1_frames_retained_fd05)
mov.test


# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1_mov and cont.dvs$rest1_mov
# t = -1.8443, df = 307.33, p-value = 0.06611
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -4.2076128  0.1362752
# sample estimates:
#   mean of x mean of y 
# 92.04841  94.08408 


colnames(cont.dvs)
# - Numframes_retained_fd05 (number of frames retained)
mean(cont.dvs$movie1TP_bold6_Numframes_retained_fd05); sd(cont.dvs$movie1TP_bold6_Numframes_retained_fd05) #  230.121, 25.91291
mean(cont.dvs$rest1_Numframes_retained_fd05); sd(cont.dvs$rest1_Numframes_retained_fd05) # 352.8153, 34.33761
mov.test = t.test(cont.dvs$movie1TP_bold6_Numframes_retained_fd05, cont.dvs$rest1_Numframes_retained_fd05)
mov.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1TP_bold6_Numframes_retained_fd05 and cont.dvs$rest1_Numframes_retained_fd05
# t = -35.737, df = 290.17, p-value < 2.2e-16
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -129.4514 -115.9371
# sample estimates:
#   mean of x mean of y 
# 230.1210  352.8153 



# - DVARSme
mean(cont.dvs$movie1TP_bold6_dvarsme_raw); sd(cont.dvs$movie1TP_bold6_dvarsme_raw) #  0.9970468, 0.02253441
mean(cont.dvs$rest1_dvarsme); sd(cont.dvs$rest1_dvarsme) # 1.000124, 0.02163448
dvars.test = t.test(cont.dvs$movie1TP_bold6_dvarsme_raw, cont.dvs$rest1_dvarsme)
dvars.test
# 
# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1_dvarsme and cont.dvs$rest1_dvarsme
# t = -1.2344, df = 311.48, p-value = 0.218
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.007982990  0.001827951
# sample estimates:
#   mean of x mean of y 
# 0.9970468 1.0001243 


colnames(cont.dvs)
# - DVARS
mean(cont.dvs$rest1_dvars_raw); sd(cont.dvs$rest1_dvars_raw) #  339.9745, 57.67059
mean(cont.dvs$movie1TP_bold6_dvars_raw); sd(cont.dvs$movie1TP_bold6_dvars_raw) # 343.3845, 61.14736
dvars.test = t.test(cont.dvs$rest1_dvars_raw, cont.dvs$movie1TP_bold6_dvars_raw)
dvars.test
# # 
# Welch Two Sample t-test
# 
# data:  cont.dvs$rest1_dvars_raw and cont.dvs$movie1TP_bold6_dvars_raw
# t = -0.50832, df = 310.94, p-value = 0.6116
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -16.609035   9.789201
# sample estimates:
#   mean of x mean of y 
# 339.9745  343.3845 


## - FD
mean(cont.dvs$movie1_fd); sd(cont.dvs$movie1_fd) #  0.1619605, 0.05251701
mean(cont.dvs$rest1_fd); sd(cont.dvs$rest1_fd) # 0.154752, 0.04602789
fd.test = t.test(cont.dvs$movie1_fd, cont.dvs$rest1_fd)
fd.test
# 
# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1_fd and cont.dvs$rest1_fd
# t = 1.2934, df = 306.73, p-value = 0.1968
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.003758217  0.018175082
# sample estimates:
#   mean of x mean of y 
# 0.1619605 0.1547520 

# ----------------------------------------------
# ------ DATASET N138 --------------------------
# ----------------------------------------------
# THIS IS THE ORIGINAL DATASET FOR REST1 MOVIE1 TP COMPARISON

# -- Dataset with n=138 (this is the  number of subjects that passed QC for movie2)

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/demographics")
cont.dvs <- read.csv("rest1_movie1-2_selection_n138_MatchedDemographics_ALL.csv", header=TRUE)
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


# ---- rest 1 versus movie 2

# - tSNR
mean(cont.dvs$rest1_tsnr_y); sd(cont.dvs$rest1_tsnr_y) # 69.40355, 14.15318
mean(cont.dvs$movie2_tsnr_y); sd(cont.dvs$movie2_tsnr_y) # 62.84489, 12.79486
tSNR.test = t.test(cont.dvs$rest1_tsnr_y, cont.dvs$movie2_tsnr_y)
tSNR.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$rest1_tsnr_y and cont.dvs$movie2_tsnr_y
# t = 4.0382, df = 271.26, p-value = 7.015e-05
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   3.361132 9.756178
# sample estimates:
#   mean of x mean of y 
# 69.40355  62.84489 


# - mov (percent of frames retained)
mean(cont.dvs$movie1_mov_y); sd(cont.dvs$movie1_mov_y) # 92.64058,  9.890205
mean(cont.dvs$movie2_mov_y); sd(cont.dvs$movie2_mov_y) # 92.75072, 8.997086
mov.test = t.test(cont.dvs$movie1_mov_y, cont.dvs$movie2_mov_y)
mov.test



# - DVARS
mean(cont.dvs$dvars3); sd(cont.dvs$dvars3) # 338.3178,  53.13751
mean(cont.dvs$dvars4); sd(cont.dvs$dvars4) # 338.1173, 45.82899
dvars.test = t.test(cont.dvs$dvars3, cont.dvs$dvars4)
dvars.test


# - FD
mean(cont.dvs$fd3); sd(cont.dvs$fd3) # 0.2530805,  0.1958526
mean(cont.dvs$fd4); sd(cont.dvs$fd4) # 0.2513865, 0.1707818
dvars.test = t.test(cont.dvs$fd3, cont.dvs$fd4)
dvars.test


# ----------------------------------------------
# ------ DATASET N84 --------------------------
# ----------------------------------------------

# -- Dataset with n=84
## -- Movie1 versus Movie2
setwd("/Users/ss2569/Desktop/")
cont.dvs <- read.csv("rest1_movie1-2_selection_n84_MatchedDemographics_COMPLETE.csv", header=TRUE)
head(cont.dvs)
sapply(cont.dvs, class)

# - tSNR
mean(cont.dvs$movie1TP_bold6_tsnr); sd(cont.dvs$movie1TP_bold6_tsnr) # 71.26499, 16.78968
mean(cont.dvs$movie2DM_bold7_tsnr); sd(cont.dvs$movie2DM_bold7_tsnr) # 69.87742, 8.613837
tSNR.test = t.test(cont.dvs$movie1TP_bold6_tsnr, cont.dvs$movie2DM_bold7_tsnr)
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


# - DVARS
mean(cont.dvs$movie1TP_bold6_dvars_raw); sd(cont.dvs$movie1TP_bold6_dvars_raw) # 338.1017, 16.78968
mean(cont.dvs$movie2DM_bold7_dvars_raw); sd(cont.dvs$movie2DM_bold7_dvars_raw) # 324.0877, 39.45338
dvars.test = t.test(cont.dvs$movie1TP_bold6_dvars_raw, cont.dvs$movie2DM_bold7_dvars_raw)
dvars.test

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


# - Dvarsme
mean(cont.dvs$movie1TP_bold6_dvarsme_raw); sd(cont.dvs$movie1TP_bold6_dvarsme_raw) # 338.1017, 16.78968
mean(cont.dvs$movie2DM_bold7_dvarsme_raw); sd(cont.dvs$movie2DM_bold7_dvarsme_raw) # 324.0877, 39.45338
dvars.test = t.test(cont.dvs$movie1TP_bold6_dvarsme_raw, cont.dvs$movie2DM_bold7_dvarsme_raw)
dvars.test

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
mean(cont.dvs$movie1TP_bold6_frames_retained_fd05); sd(cont.dvs$movie1TP_bold6_frames_retained_fd05) # 92.9381, 10.12205
mean(cont.dvs$movie2DM_bold7_frames_retained_fd05); sd(cont.dvs$movie2DM_bold7_frames_retained_fd05) # 96.59841, 4.507536
mov.test = t.test(cont.dvs$movie1TP_bold6_frames_retained_fd05, cont.dvs$movie2DM_bold7_frames_retained_fd05)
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



### -- Rest 1 versus Movie 2
sapply(cont.dvs, class)
# - tSNR
mean(cont.dvs$rest1_tsnr_y); sd(cont.dvs$rest1_tsnr_y) # 72.68561, 11.8583
mean(cont.dvs$movie2_tsnr_y); sd(cont.dvs$movie2_tsnr_y) # 69.87742, 8.613837
tSNR.test = t.test(cont.dvs$rest1_tsnr_y, cont.dvs$movie2_tsnr_y)
tSNR.test

# 
# Welch Two Sample t-test
# 
# data:  cont.dvs$rest1_tsnr_y and cont.dvs$movie2_tsnr_y
# t = 1.756, df = 151.51, p-value = 0.0811
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.3513625  5.9677489
# sample estimates:
#   mean of x mean of y 
# 72.68561  69.87742 
# 


# - DVARS
mean(cont.dvs$dvars1); sd(cont.dvs$dvars1) # 330.7386, 52.69813
mean(cont.dvs$dvars4); sd(cont.dvs$dvars4) # 324.0877, 39.45338
dvars.test = t.test(cont.dvs$dvars1, cont.dvs$dvars4)
dvars.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$dvars1 and cont.dvs$dvars4
# t = 0.92596, df = 153.8, p-value = 0.3559
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -7.538561 20.840418
# sample estimates:
#   mean of x mean of y 
# 330.7386  324.0877 

# - mov
mean(cont.dvs$rest1_mov_y); sd(cont.dvs$rest1_mov_y) # 96.52698, 6.335988
mean(cont.dvs$movie2_mov_y); sd(cont.dvs$movie2_mov_y) # 96.59841, 4.507536
mov.test = t.test(cont.dvs$rest1_mov_y, cont.dvs$movie2_mov_y)
mov.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$rest1_mov_y and cont.dvs$movie2_mov_y
# t = -0.084193, df = 149.88, p-value = 0.933
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -1.747811  1.604951
# sample estimates:
#   mean of x mean of y 
# 96.52698  96.59841 



# - FD
mean(cont.dvs$fd1); sd(cont.dvs$fd1) # 0.1816297, 0.1067398
mean(cont.dvs$fd4); sd(cont.dvs$fd4) # 0.1818812, 0.07132657
fd.test = t.test(cont.dvs$rest1_mov_y, cont.dvs$movie2_mov_y)
fd.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$rest1_mov_y and cont.dvs$movie2_mov_y
# t = -0.084193, df = 149.88, p-value = 0.933
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -1.747811  1.604951
# sample estimates:
#   mean of x mean of y 
# 96.52698  96.59841 





# ----------------------------------------------
# ------ DATASET N78 --------------------------
# ----------------------------------------------

# -- Dataset with n=78 (this is the dataset in which movie 1 and movie2 are matched in tSNR)
## -- Comparisons across the three groups: rest1, movieTP (bold6), movieDM (bold7)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
cont.dvs <- read.csv("rest1_movie1-2_selection_n78_MatchedDemographics_COMPLETE.csv", header=TRUE)
head(cont.dvs)
sapply(cont.dvs, class)

# -- tSNR
library(tidyr)
tsnr_data <- data.frame(cont.dvs$rest1_tsnr, cont.dvs$movie1TP_bold6_tsnr, cont.dvs$movie2DM_bold7_tsnr)
data_long <- gather(tsnr_data, condition, tsnr_value, cont.dvs.rest1_tsnr:cont.dvs.movie2DM_bold7_tsnr, factor_key=TRUE)
levels(data_long$condition)

fd_data <- data.frame(cont.dvs$rest1_meanfd_raw, cont.dvs$movie1TP_bold6_meanfd_raw, cont.dvs$movie2DM_bold7_meanfd_raw)
fd_long <- gather(fd_data, condition, fd_value, cont.dvs.rest1_tsnr:cont.dvs.movie2DM_bold7_tsnr, factor_key=TRUE)
levels(data_long$condition)

library(dplyr)
group_by(data_long, condition) %>%
  summarise(
    count = n(),
    mean = mean(tsnr_value, na.rm = TRUE),
    sd = sd(tsnr_value, na.rm = TRUE)
  )

# condition                    count  mean    sd
# <fct>                        <int> <dbl> <dbl>
# 1 cont.dvs.rest1_tsnr             78  72.9 12.1 
# 2 cont.dvs.movie1TP_bold6_tsnr    78  73.2 15.7 
# 3 cont.dvs.movie2DM_bold7_tsnr    78  70.2  8.60


library("ggpubr")
ggboxplot(data_long, x = "condition", y = "tsnr_value", 
          color = "condition", palette = c("#00AFBB", "#E7B800", "#FC4E07"),
          ylab = "tsnr_value", xlab = "bold run")

# Compute the analysis of variance
tsnr_aov <- aov(tsnr_value ~ condition, data = data_long)
# Summary of the analysis
summary(tsnr_aov)

# Df Sum Sq Mean Sq F value Pr(>F)
# condition     2    421   210.7   1.351  0.261
# Residuals   231  36013   155.9   


# -- FD
library(tidyr)
fd_data <- data.frame(cont.dvs$rest1_meanfd_raw, cont.dvs$movie1TP_bold6_meanfd_raw, cont.dvs$movie2DM_bold7_meanfd_raw)
fd_long <- gather(fd_data, condition, fd_value, cont.dvs.rest1_meanfd_raw:cont.dvs.movie2DM_bold7_meanfd_raw, factor_key=TRUE)
levels(fd_long$condition)


library(dplyr)
group_by(fd_long, condition) %>%
  summarise(
    count = n(),
    mean = mean(fd_value, na.rm = TRUE),
    sd = sd(fd_value, na.rm = TRUE)
  )

# condition                          count  mean     sd
# <fct>                              <int> <dbl>  <dbl>
# 1 cont.dvs.rest1_meanfd_raw             78 0.181 0.110 
# 2 cont.dvs.movie1TP_bold6_meanfd_raw    78 0.210 0.127 
# 3 cont.dvs.movie2DM_bold7_meanfd_raw    78 0.179 0.0720


library("ggpubr")
ggboxplot(fd_long, x = "condition", y = "fd_value", 
          color = "condition", palette = c("#00AFBB", "#E7B800", "#FC4E07"),
          ylab = "fd_value", xlab = "bold run")

# Compute the analysis of variance
fd_aov <- aov(fd_value ~ condition, data = fd_long)
# Summary of the analysis
summary(fd_aov)

# Df Sum Sq Mean Sq F value Pr(>F)
# condition     2 0.0472 0.02361   2.124  0.122
# Residuals   231 2.5681 0.01112  



# -- DVARS
sapply(cont.dvs, class)
library(tidyr)
dvars_data <- data.frame(cont.dvs$rest1_dvars_raw, cont.dvs$movie1TP_bold6_dvars_raw, cont.dvs$movie2DM_bold7_dvars_raw)
head(dvars_data)
dvars_long <- gather(dvars_data, condition, dvars_value, cont.dvs.rest1_dvars_raw:cont.dvs.movie2DM_bold7_dvars_raw, factor_key=TRUE)
levels(dvars_long$condition)


library(dplyr)
group_by(dvars_long, condition) %>%
  summarise(
    count = n(),
    mean = mean(dvars_value, na.rm = TRUE),
    sd = sd(dvars_value, na.rm = TRUE)
  )

# condition                         count  mean    sd
# <fct>                             <int> <dbl> <dbl>
# 1 cont.dvs.rest1_dvars_raw             78  330.  54.2
# 2 cont.dvs.movie1TP_bold6_dvars_raw    78  329.  49.1
# 3 cont.dvs.movie2DM_bold7_dvars_raw    78  322.  40.1


library("ggpubr")
ggboxplot(dvars_long, x = "condition", y = "dvars_value", 
          color = "condition", palette = c("#00AFBB", "#E7B800", "#FC4E07"),
          ylab = "dvars_value", xlab = "bold run")

# Compute the analysis of variance
dvars_aov <- aov(dvars_value ~ condition, data = dvars_long)
# Summary of the analysis
summary(dvars_aov)

# Df Sum Sq Mean Sq F value Pr(>F)
# condition     2   2547    1274    0.55  0.578
# Residuals   231 535122    2316    


# -- DVARSme
sapply(cont.dvs, class)
library(tidyr)
dvarsme_data <- data.frame(cont.dvs$rest1_dvarsme_raw, cont.dvs$movie1TP_bold6_dvarsme_raw, cont.dvs$movie2DM_bold7_dvarsme_raw)
head(dvarsme_data)
dvarsme_long <- gather(dvarsme_data, condition, dvarsme_value, cont.dvs.rest1_dvarsme_raw:cont.dvs.movie2DM_bold7_dvarsme_raw, factor_key=TRUE)
levels(dvarsme_long$condition)


library(dplyr)
group_by(dvarsme_long, condition) %>%
  summarise(
    count = n(),
    mean = mean(dvarsme_value, na.rm = TRUE),
    sd = sd(dvarsme_value, na.rm = TRUE)
  )

# <fct>                               <int> <dbl>  <dbl>
#   1 cont.dvs.rest1_dvarsme_raw             78  1.04 0.0578
# 2 cont.dvs.movie1TP_bold6_dvarsme_raw    78  1.05 0.0644
# 3 cont.dvs.movie2DM_bold7_dvarsme_raw    78  1.03 0.0344

library("ggpubr")
ggboxplot(dvarsme_long, x = "condition", y = "dvarsme_value", 
          color = "condition", palette = c("#00AFBB", "#E7B800", "#FC4E07"),
          ylab = "dvarsme_value", xlab = "bold run")

# Compute the analysis of variance
dvarsme_aov <- aov(dvarsme_value ~ condition, data = dvarsme_long)
# Summary of the analysis
summary(dvarsme_aov)

# Df Sum Sq  Mean Sq F value Pr(>F)  
# condition     2 0.0192 0.009592    3.32 0.0379 *
#   Residuals   231 0.6673 0.002889                 
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


library(multcomp)
summary(glht(dvarsme_aov, linfct = mcp(condition = "Tukey")))

# Simultaneous Tests for General Linear Hypotheses
# Multiple Comparisons of Means: Tukey Contrasts
# Fit: aov(formula = dvarsme_value ~ condition, data = dvarsme_long)
# 
# Linear Hypotheses:
#   Estimate Std. Error t value Pr(>|t|)  
# cont.dvs.movie1TP_bold6_dvarsme_raw - cont.dvs.rest1_dvarsme_raw == 0           0.015772   0.008606   1.833   0.1613  
# cont.dvs.movie2DM_bold7_dvarsme_raw - cont.dvs.rest1_dvarsme_raw == 0          -0.005618   0.008606  -0.653   0.7910  
# cont.dvs.movie2DM_bold7_dvarsme_raw - cont.dvs.movie1TP_bold6_dvarsme_raw == 0 -0.021389   0.008606  -2.485   0.0363 *
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# (Adjusted p values reported -- single-step method)


# -- % frames retained
sapply(cont.dvs, class)
library(tidyr)
frames_data <- data.frame(cont.dvs$rest1_frames_retained_fd05, cont.dvs$movie1TP_bold6_frames_retained_fd05, cont.dvs$movie2DM_bold7_frames_retained_fd05)
head(frames_data)
frames_long <- gather(frames_data, condition, frames_value, cont.dvs.rest1_frames_retained_fd05:cont.dvs.movie2DM_bold7_frames_retained_fd05, factor_key=TRUE)
levels(frames_long$condition)


library(dplyr)
group_by(frames_long, condition) %>%
  summarise(
    count = n(),
    mean = mean(frames_value, na.rm = TRUE),
    sd = sd(frames_value, na.rm = TRUE)
  )

# condition                                    count  mean    sd
# <fct>                                        <int> <dbl> <dbl>
# 1 cont.dvs.rest1_frames_retained_fd05             78  96.4  6.51
# 2 cont.dvs.movie1TP_bold6_frames_retained_fd05    78  94.8  6.62
# 3 cont.dvs.movie2DM_bold7_frames_retained_fd05    78  96.6  4.61

library("ggpubr")
ggboxplot(frames_long, x = "condition", y = "frames_value", 
          color = "condition", palette = c("#00AFBB", "#E7B800", "#FC4E07"),
          ylab = "frames_value", xlab = "bold run")

# Compute the analysis of variance
frames_aov <- aov(frames_value ~ condition, data = frames_long)
# Summary of the analysis
summary(frames_aov)

#             Df Sum Sq Mean Sq F value Pr(>F)
# condition     2    150   74.84   2.088  0.126
# Residuals   231   8281   35.85      



# -- Number of frames retained
sapply(cont.dvs, class)
library(tidyr)
frames_data <- data.frame(cont.dvs$rest1_Numframes_retained_fd05, cont.dvs$movie1TP_bold6_Numframes_retained_fd05, cont.dvs$movie2DM_bold7_Numframes_retained_fd05)
head(frames_data)
frames_long <- gather(frames_data, condition, frames_value, cont.dvs.rest1_Numframes_retained_fd05:cont.dvs.movie2DM_bold7_Numframes_retained_fd05, factor_key=TRUE)
levels(frames_long$condition)


library(dplyr)
group_by(frames_long, condition) %>%
  summarise(
    count = n(),
    mean = mean(frames_value, na.rm = TRUE),
    sd = sd(frames_value, na.rm = TRUE)
  )

# condition                                       count  mean    sd
# <fct>                                           <int> <dbl> <dbl>
# 1 cont.dvs.rest1_Numframes_retained_fd05             79  362.  24.3
# 2 cont.dvs.movie1TP_bold6_Numframes_retained_fd05    79  237.  16.5
# 3 cont.dvs.movie2DM_bold7_Numframes_retained_fd05    79  724.  34.4

library("ggpubr")
ggboxplot(frames_long, x = "condition", y = "frames_value", 
          color = "condition", palette = c("#00AFBB", "#E7B800", "#FC4E07"),
          ylab = "frames_value", xlab = "bold run")

# Compute the analysis of variance
frames_aov <- aov(frames_value ~ condition, data = frames_long)
# Summary of the analysis
summary(frames_aov)

# Df   Sum Sq Mean Sq F value Pr(>F)    
# condition     2 10122134 5061067    7443 <2e-16 ***
# Residuals   234   159115     680                   
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


## -- Movie1 versus Movie2
setwd("/Users/ss2569/Desktop/")
cont.dvs <- read.csv("rest1_movie1-2_selection_n78_MatchedDemographics.csv", header=TRUE)
head(cont.dvs)
sapply(cont.dvs, class)

# - tSNR
mean(cont.dvs$movie1TP_bold6_tsnr); sd(cont.dvs$movie1TP_bold6_tsnr) # 73.17498, 15.73529
mean(cont.dvs$movie2DM_bold7_tsnr); sd(cont.dvs$movie2DM_bold7_tsnr) # 70.18411, 8.603747
tSNR.test = t.test(cont.dvs$movie1TP_bold6_tsnr, cont.dvs$movie2DM_bold7_tsnr)
tSNR.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1TP_bold6_tsnr and cont.dvs$movie2DM_bold7_tsnr
# t = 1.4729, df = 119.26, p-value = 0.1434
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -1.029851  7.011593
# sample estimates:
#   mean of x mean of y 
# 73.17498  70.18411 


# - DVARS
mean(cont.dvs$movie1TP_bold6_dvars_raw); sd(cont.dvs$movie1TP_bold6_dvars_raw) # 328.961, 49.07601
mean(cont.dvs$movie2DM_bold7_dvars_raw); sd(cont.dvs$movie2DM_bold7_dvars_raw) # 322.2836, 40.07882
dvars.test = t.test(cont.dvs$movie1TP_bold6_dvars_raw, cont.dvs$movie2DM_bold7_dvars_raw)
dvars.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1TP_bold6_dvars_raw and cont.dvs$movie2DM_bold7_dvars_raw
# t = 0.93073, df = 148.09, p-value = 0.3535
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -7.499975 20.854693
# sample estimates:
#   mean of x mean of y 
# 328.9610  322.2836 


# - Dvarsme
mean(cont.dvs$movie1TP_bold6_dvarsme_raw); sd(cont.dvs$movie1TP_bold6_dvarsme_raw) # 1.051146, 0.06438781
mean(cont.dvs$movie2DM_bold7_dvarsme_raw); sd(cont.dvs$movie2DM_bold7_dvarsme_raw) # 1.029757, 0.03439497
dvars.test = t.test(cont.dvs$movie1TP_bold6_dvarsme_raw, cont.dvs$movie2DM_bold7_dvarsme_raw)
dvars.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1TP_bold6_dvarsme_raw and cont.dvs$movie2DM_bold7_dvarsme_raw
# t = 2.5878, df = 117.64, p-value = 0.01088
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   0.005021093 0.037757907
# sample estimates:
#   mean of x mean of y 
# 1.051146  1.029757 


# - mov
mean(cont.dvs$movie1TP_bold6_frames_retained_fd05); sd(cont.dvs$movie1TP_bold6_frames_retained_fd05) # 94.81026, 6.624935
mean(cont.dvs$movie2DM_bold7_frames_retained_fd05); sd(cont.dvs$movie2DM_bold7_frames_retained_fd05) # 96.56581, 4.61076
mov.test = t.test(cont.dvs$movie1TP_bold6_frames_retained_fd05, cont.dvs$movie2DM_bold7_frames_retained_fd05)
mov.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1TP_bold6_frames_retained_fd05 and cont.dvs$movie2DM_bold7_frames_retained_fd05
# t = -1.9209, df = 137.42, p-value = 0.05681
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -3.56271033  0.05160264
# sample estimates:
#   mean of x mean of y 
# 94.81026  96.56581 

# - mean FD
mean(cont.dvs$movie1TP_bold6_meanfd_raw); sd(cont.dvs$movie1TP_bold6_meanfd_raw) # 0.2099923, 0.1271069
mean(cont.dvs$movie2DM_bold7_meanfd_raw); sd(cont.dvs$movie2DM_bold7_meanfd_raw) # 0.1791386, 0.0720445
fd.test = t.test(cont.dvs$movie1TP_bold6_meanfd_raw, cont.dvs$movie2DM_bold7_meanfd_raw)
fd.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1TP_bold6_meanfd_raw and cont.dvs$movie2DM_bold7_meanfd_raw
# t = 1.865, df = 121.85, p-value = 0.06458
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.001895442  0.063602804
# sample estimates:
#   mean of x mean of y 
# 0.2099923 0.1791386 



# ---- Movie1 versus Rest 1

# -- Dataset with n=84 (this is the datasets in which movie 1 and movie2 are matched in tSNR)
setwd("/Users/ss2569/Desktop/")
cont.dvs <- read.csv("rest1_movie1-2_selection_n78_MatchedDemographics.csv", header=TRUE)
head(cont.dvs)
sapply(cont.dvs, class)

# - tSNR
mean(cont.dvs$movie1TP_bold6_tsnr); sd(cont.dvs$movie1TP_bold6_tsnr) # 73.17498, 15.73529
mean(cont.dvs$rest1_tsnr); sd(cont.dvs$rest1_tsnr) # 72.85995, 12.08613
tSNR.test = t.test(cont.dvs$movie1TP_bold6_tsnr, cont.dvs$rest1_tsnr)
tSNR.test

# 
# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1TP_bold6_tsnr and cont.dvs$rest1_tsnr
# t = 0.14023, df = 144.4, p-value = 0.8887
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -4.125394  4.755449
# sample estimates:
#   mean of x mean of y 
# 73.17498  72.85995 

# - DVARS
mean(cont.dvs$movie1TP_bold6_dvars_raw); sd(cont.dvs$movie1TP_bold6_dvars_raw) # 328.961, 49.07601
mean(cont.dvs$rest1_dvars_raw); sd(cont.dvs$rest1_dvars_raw) # 329.5644, 54.1745
dvars.test = t.test(cont.dvs$movie1TP_bold6_dvars_raw, cont.dvs$rest1_dvars_raw)
dvars.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1TP_bold6_dvars_raw and cont.dvs$rest1_dvars_raw
# t = -0.072903, df = 152.52, p-value = 0.942
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -16.95523  15.74844
# sample estimates:
#   mean of x mean of y 
# 328.9610  329.5644 


# - Dvarsme
mean(cont.dvs$movie1TP_bold6_dvarsme_raw); sd(cont.dvs$movie1TP_bold6_dvarsme_raw) # 1.051146, 0.06438781
mean(cont.dvs$rest1_dvarsme_raw); sd(cont.dvs$rest1_dvarsme_raw) # 1.035375, 0.05776971
dvars.test = t.test(cont.dvs$movie1TP_bold6_dvarsme_raw, cont.dvs$rest1_dvarsme_raw)
dvars.test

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
mean(cont.dvs$movie1TP_bold6_frames_retained_fd05); sd(cont.dvs$movie1TP_bold6_frames_retained_fd05) # 94.81026, 6.624935
mean(cont.dvs$rest1_frames_retained_fd05); sd(cont.dvs$rest1_frames_retained_fd05) # 96.44102, 6.511733
mov.test = t.test(cont.dvs$movie1TP_bold6_frames_retained_fd05, cont.dvs$rest1_frames_retained_fd05)
mov.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1TP_bold6_frames_retained_fd05 and cont.dvs$rest1_frames_retained_fd05
# t = -1.5504, df = 153.95, p-value = 0.1231
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -3.7086181  0.4470848
# sample estimates:
#   mean of x mean of y 
# 94.81026  96.44102 

# - mean FD
mean(cont.dvs$movie1TP_bold6_meanfd_raw); sd(cont.dvs$movie1TP_bold6_meanfd_raw) # 0.2099923, 0.1271069
mean(cont.dvs$rest1_meanfd_raw); sd(cont.dvs$rest1_meanfd_raw) # 0.1806361, 0.1095668
fd.test = t.test(cont.dvs$movie1TP_bold6_meanfd_raw, cont.dvs$rest1_meanfd_raw)
fd.test




# ---- Movie2 versus Rest 1

# -- Dataset with n=78 (this is the datasets in which movie 1 and movie2 are matched in tSNR)
setwd("/Users/ss2569/Desktop/")
cont.dvs <- read.csv("rest1_movie1-2_selection_n78_MatchedDemographics.csv", header=TRUE)
head(cont.dvs)
sapply(cont.dvs, class)

# - tSNR
mean(cont.dvs$movie2DM_bold7_tsnr); sd(cont.dvs$movie2DM_bold7_tsnr) # 70.18411, 8.603747
mean(cont.dvs$rest1_tsnr); sd(cont.dvs$rest1_tsnr) # 72.85995, 12.08613
tSNR.test = t.test(cont.dvs$movie2DM_bold7_tsnr, cont.dvs$rest1_tsnr)
tSNR.test


# Welch Two Sample t-test
# 
# data:  cont.dvs$movie2DM_bold7_tsnr and cont.dvs$rest1_tsnr
# t = -1.5929, df = 139.09, p-value = 0.1134
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -5.9971183  0.6454319
# sample estimates:
#   mean of x mean of y 
# 70.18411  72.85995 


# - DVARS
mean(cont.dvs$movie2DM_bold7_dvars_raw); sd(cont.dvs$movie2DM_bold7_dvars_raw) # 322.2836, 40.07882
mean(cont.dvs$rest1_dvars_raw); sd(cont.dvs$rest1_dvars_raw) # 329.5644, 54.1745
dvars.test = t.test(cont.dvs$movie2DM_bold7_dvars_raw, cont.dvs$rest1_dvars_raw)
dvars.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie2DM_bold7_dvars_raw and cont.dvs$rest1_dvars_raw
# t = -0.9542, df = 141.86, p-value = 0.3416
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -22.364402   7.802889
# sample estimates:
#   mean of x mean of y 
# 322.2836  329.5644 

# - Dvarsme
mean(cont.dvs$movie2DM_bold7_dvarsme_raw); sd(cont.dvs$movie2DM_bold7_dvarsme_raw) # 1.029757, 0.03439497
mean(cont.dvs$rest1_dvarsme_raw); sd(cont.dvs$rest1_dvarsme_raw) # 1.035375, 0.05776971
dvars.test = t.test(cont.dvs$movie2DM_bold7_dvarsme_raw, cont.dvs$rest1_dvarsme_raw)
dvars.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie2DM_bold7_dvarsme_raw and cont.dvs$rest1_dvarsme_raw
# t = -0.73796, df = 125.5, p-value = 0.4619
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.020683775  0.009448032
# sample estimates:
#   mean of x mean of y 
# 1.029757  1.035375 


# - mov
mean(cont.dvs$movie2DM_bold7_frames_retained_fd05); sd(cont.dvs$movie2DM_bold7_frames_retained_fd05) # 96.56581, 0
mean(cont.dvs$rest1_frames_retained_fd05); sd(cont.dvs$rest1_frames_retained_fd05) # 96.44102, 6.511733
mov.test = t.test(cont.dvs$movie2DM_bold7_frames_retained_fd05, cont.dvs$rest1_frames_retained_fd05)
mov.test
# Welch Two Sample t-test
# 
# data:  cont.dvs$movie2DM_bold7_frames_retained_fd05 and cont.dvs$rest1_frames_retained_fd05
# t = 0.13813, df = 138.7, p-value = 0.8903
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -1.661478  1.911053
# sample estimates:
#   mean of x mean of y 
# 96.56581  96.44102 


# - mean FD
mean(cont.dvs$movie2DM_bold7_meanfd_raw); sd(cont.dvs$movie2DM_bold7_meanfd_raw) # 0.1791386, 0.0720445
mean(cont.dvs$rest1_meanfd_raw); sd(cont.dvs$rest1_meanfd_raw) # 0.1806361, 0.1095668
fd.test = t.test(cont.dvs$movie2DM_bold7_meanfd_raw, cont.dvs$rest1_meanfd_raw)
fd.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$movie2DM_bold7_meanfd_raw and cont.dvs$rest1_meanfd_raw
# t = -0.10086, df = 133.1, p-value = 0.9198
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.03086536  0.02787036
# sample estimates:
#   mean of x mean of y 
# 0.1791386 0.1806361 

# ----------------------------------------------
# ------ DATASET N64 --------------------------
# ----------------------------------------------
# Dataset n=64

setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
cont.dvs <- read.csv("rest1_movie1_selection_n64_MatchedDemographics_May2020.csv", header=TRUE)
colnames(cont.dvs)

### -- Rest 2 versus Movie 1
sapply(cont.dvs, class)
# - tSNR
mean(na.omit(cont.dvs$rest2_tsnr_y)); sd(na.omit(cont.dvs$rest2_tsnr_y)) # 69.15228, 16.06606
mean(na.omit(cont.dvs$movie2_tsnr_y)); sd(na.omit(cont.dvs$movie2_tsnr_y)) # 69.15265, 8.415131
tSNR.test = t.test(cont.dvs$rest2_tsnr_y, cont.dvs$movie2_tsnr_y)
tSNR.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$rest2_tsnr_y and cont.dvs$movie2_tsnr_y
# t = 0.037787, df = 92.576, p-value = 0.9699
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -4.495327  4.669715
# sample estimates:
#   mean of x mean of y 
# 69.15228  69.06509 


# - DVARS
mean(cont.dvs$rest2_dvars_raw); sd(cont.dvs$rest2_dvars_raw) # 342.4993, 62.45453
mean(cont.dvs$movie1TP_bold6_dvars_raw); sd(movie1TP_bold6_dvars_raw) # 327.9546, 41.28569
dvars.test = t.test(cont.dvs$movie1TP_bold6_dvars_raw, cont.dvs$rest2_dvars_raw)
dvars.test
# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1TP_bold6_dvars_raw and cont.dvs$rest2_dvars_raw
# t = 0.3658, df = 126, p-value = 0.7151
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -17.80653  25.88212
# sample estimates:
#   mean of x mean of y 
# 346.5371  342.4993 

# - mov
mean(cont.dvs$rest2_frames_retained_fd05); sd(cont.dvs$rest2_frames_retained_fd05) # 95.04999, 7.508563
mean(cont.dvs$movie1TP_bold6_frames_retained_fd05); sd(cont.dvs$movie1TP_bold6_frames_retained_fd05) # 92.01875, 10.88594
mov.test = t.test(cont.dvs$rest2_frames_retained_fd05, cont.dvs$movie1TP_bold6_frames_retained_fd05)
mov.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$rest2_frames_retained_fd05 and cont.dvs$movie1TP_bold6_frames_retained_fd05
# t = 1.8337, df = 111.88, p-value = 0.06935
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.2440778  6.3065653
# sample estimates:
#   mean of x mean of y 
# 95.04999  92.01875 
# 




### -- Rest 2 versus Rest 1
sapply(cont.dvs, class)
# - tSNR
mean(na.omit(cont.dvs$rest2_tsnr_y)); sd(na.omit(cont.dvs$rest2_tsnr_y)) # 69.15228, 16.06606
mean(na.omit(cont.dvs$rest1_tsnr_y)); sd(na.omit(cont.dvs$rest1_tsnr_y)) # 68.51475, 16.06606
tSNR.test = t.test(cont.dvs$rest2_tsnr_y, cont.dvs$rest1_tsnr_y)
tSNR.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$rest2_tsnr_y and cont.dvs$movie1_tsnr_y
# t = 0.21938, df = 124, p-value = 0.8267
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -5.114388  6.389447
# sample estimates:
#   mean of x mean of y 
# 69.15228  68.51475 


# - DVARS
mean(cont.dvs$rest2_dvars_raw); sd(cont.dvs$rest2_dvars_raw) # 342.4993, 62.45453
mean(cont.dvs$rest1_dvars_raw); sd(cont.dvs$rest1_dvars_raw) # 327.9546, 41.28569
dvars.test = t.test(cont.dvs$rest2_dvars_raw, cont.dvs$rest1_dvars_raw)
dvars.test
# Welch Two Sample t-test
# 
# data:  cont.dvs$movie2DM_bold7_dvars_raw and cont.dvs$rest2_dvars_raw
# t = -1.5542, df = 109.23, p-value = 0.123
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -33.092207   4.002926
# sample estimates:
#   mean of x mean of y 
# 327.9546  342.4993 


# - mov
mean(cont.dvs$rest2_frames_retained_fd05); sd(cont.dvs$rest2_frames_retained_fd05) # 95.04999, 7.508563
mean(cont.dvs$rest1_frames_retained_fd05); sd(cont.dvs$rest1_frames_retained_fd05) # 96.81458, 3.743081
mov.test = t.test(cont.dvs$rest2_frames_retained_fd05, cont.dvs$rest1_frames_retained_fd05)
mov.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$rest2_frames_retained_fd05 and cont.dvs$movie2DM_bold7_frames_retained_fd05
# t = -1.6826, df = 92.491, p-value = 0.09583
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -3.8473049  0.3181299
# sample estimates:
#   mean of x mean of y 
# 95.04999  96.81458 
# 


### -- Rest 2 versus Movie 2
sapply(cont.dvs, class)
# - tSNR
mean(na.omit(cont.dvs$rest2_tsnr_y)); sd(na.omit(cont.dvs$rest2_tsnr_y)) # 69.15228, 16.06606
mean(na.omit(cont.dvs$movie1_tsnr_y)); sd(na.omit(cont.dvs$movie1_tsnr_y)) # 68.51475, 16.06606
tSNR.test = t.test(cont.dvs$rest2_tsnr_y, cont.dvs$movie1_tsnr_y)
tSNR.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$rest2_tsnr_y and cont.dvs$movie1_tsnr_y
# t = 0.21938, df = 124, p-value = 0.8267
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -5.114388  6.389447
# sample estimates:
#   mean of x mean of y 
# 69.15228  68.51475 


# - DVARS
mean(cont.dvs$rest2_dvars_raw); sd(cont.dvs$rest2_dvars_raw) # 342.4993, 62.45453
mean(cont.dvs$movie2DM_bold7_dvars_raw); sd(cont.dvs$movie2DM_bold7_dvars_raw) # 327.9546, 41.28569
dvars.test = t.test(cont.dvs$movie2DM_bold7_dvars_raw, cont.dvs$rest2_dvars_raw)
dvars.test
# Welch Two Sample t-test
# 
# data:  cont.dvs$movie2DM_bold7_dvars_raw and cont.dvs$rest2_dvars_raw
# t = -1.5542, df = 109.23, p-value = 0.123
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -33.092207   4.002926
# sample estimates:
#   mean of x mean of y 
# 327.9546  342.4993 


# - mov
mean(cont.dvs$rest2_frames_retained_fd05); sd(cont.dvs$rest2_frames_retained_fd05) # 95.04999, 7.508563
mean(cont.dvs$movie2DM_bold7_frames_retained_fd05); sd(cont.dvs$movie2DM_bold7_frames_retained_fd05) # 96.81458, 3.743081
mov.test = t.test(cont.dvs$rest2_frames_retained_fd05, cont.dvs$movie2DM_bold7_frames_retained_fd05)
mov.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$rest2_frames_retained_fd05 and cont.dvs$movie2DM_bold7_frames_retained_fd05
# t = -1.6826, df = 92.491, p-value = 0.09583
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -3.8473049  0.3181299
# sample estimates:
#   mean of x mean of y 
# 95.04999  96.81458 
# 

# ----------------------------------------------
# ------ DATASET N102 --------------------------
# ----------------------------------------------
# Dataset n=102, people who have rest1, rest2, movie1, movie2

setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
cont.dvs <- read.csv("rest1_movie1_selection_n102_MatchedDemographics_May2020.csv", header=TRUE)
colnames(cont.dvs)

### -- Rest 2 versus Movie 1
sapply(cont.dvs, class)
# - tSNR
mean(na.omit(cont.dvs$rest2_tsnr)); sd(na.omit(cont.dvs$rest2_tsnr)) # 65.76251, 16.64282
mean(na.omit(cont.dvs$movie2DM_bold7_tsnr)); sd(na.omit(cont.dvs$movie2DM_bold7_tsnr)) # 63.1783, 11.81199
tSNR.test = t.test(cont.dvs$rest2_tsnr, cont.dvs$movie2DM_bold7_tsnr)
tSNR.test
# 
# Welch Two Sample t-test
# 
# data:  cont.dvs$rest2_tsnr and cont.dvs$movie2DM_bold7_tsnr
# t = 1.2704, df = 178.3, p-value = 0.2056
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -1.429875  6.598280
# sample estimates:
#   mean of x mean of y 
# 65.76251  63.17830 

# - DVARS
mean(cont.dvs$rest2_dvars_raw); sd(cont.dvs$rest2_dvars_raw) # 342.4993, 62.45453
mean(cont.dvs$movie1TP_bold6_dvars_raw); sd(na.omit(cont.dvs$movie1TP_bold6_dvars_raw)) # 342.0405, 55.81328
dvars.test = t.test(cont.dvs$movie1TP_bold6_dvars_raw, cont.dvs$rest2_dvars_raw)
dvars.test
# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1TP_bold6_dvars_raw and cont.dvs$rest2_dvars_raw
# t = -1.2558, df = 179.98, p-value = 0.2108
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -31.295986   6.953731
# sample estimates:
#   mean of x mean of y 
# 342.0405  354.2117 


# # - mov
mean(cont.dvs$rest2_frames_retained_fd05); sd(cont.dvs$rest2_frames_retained_fd05) # 91.73855, 12.34015
mean(cont.dvs$movie1TP_bold6_frames_retained_fd05); sd(cont.dvs$movie1TP_bold6_frames_retained_fd05) # 92.51373, 10.16324
mov.test = t.test(cont.dvs$rest2_frames_retained_fd05, cont.dvs$movie1TP_bold6_frames_retained_fd05)
mov.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$rest2_frames_retained_fd05 and cont.dvs$movie1TP_bold6_frames_retained_fd05
# t = -0.48971, df = 194.84, p-value = 0.6249
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -3.897002  2.346661
# sample estimates:
#   mean of x mean of y 
# 91.73855  92.51373 




### -- Rest 2 versus Movie 2
sapply(cont.dvs, class)
# - tSNR
mean(na.omit(cont.dvs$rest2_tsnr)); sd(na.omit(cont.dvs$rest2_tsnr)) # 65.76251, 16.64282
mean(na.omit(cont.dvs$movie1TP_bold6_tsnr)); sd(na.omit(cont.dvs$movie1TP_bold6_tsnr)) # 69.06598, 15.2773
tSNR.test = t.test(cont.dvs$rest2_tsnr, cont.dvs$movie1TP_bold6_tsnr)
tSNR.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$rest2_tsnr and cont.dvs$movie1TP_bold6_tsnr
# t = -1.4689, df = 197.81, p-value = 0.1435
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -7.738577  1.131636
# sample estimates:
#   mean of x mean of y 
# 65.76251  69.06598 

# - DVARS
mean(cont.dvs$rest2_dvars_raw); sd(cont.dvs$rest2_dvars_raw) # 354.2117, 80.41471
mean(cont.dvs$movie2DM_bold7_dvars_raw); sd(cont.dvs$movie2DM_bold7_dvars_raw) # 338, 43.78041
dvars.test = t.test(cont.dvs$movie2DM_bold7_dvars_raw, cont.dvs$rest2_dvars_raw)
dvars.test
# Welch Two Sample t-test
# 
# data:  cont.dvs$movie2DM_bold7_dvars_raw and cont.dvs$rest2_dvars_raw
# t = -1.7882, df = 156.04, p-value = 0.07568
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -34.119232   1.695821
# sample estimates:
#   mean of x mean of y 
# 338.0000  354.2117 

# - mov
mean(cont.dvs$rest2_frames_retained_fd05); sd(cont.dvs$rest2_frames_retained_fd05) # 91.73855, 12.34015
mean(cont.dvs$movie2DM_bold7_frames_retained_fd05); sd(cont.dvs$movie2DM_bold7_frames_retained_fd05) # 93.49281, 7.813629
mov.test = t.test(cont.dvs$rest2_frames_retained_fd05, cont.dvs$movie2DM_bold7_frames_retained_fd05)
mov.test

# Welch Two Sample t-test
# 
# data:  cont.dvs$rest2_frames_retained_fd05 and cont.dvs$movie2DM_bold7_frames_retained_fd05
# t = -1.213, df = 170.77, p-value = 0.2268
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -4.608981  1.100474
# sample estimates:
#   mean of x mean of y 
# 91.73855  93.49281 




### -- Rest 1 versus Movie 1
sapply(cont.dvs, class)
# - tSNR
mean(na.omit(cont.dvs$rest1_tsnr)); sd(na.omit(cont.dvs$rest1_tsnr)) # 70.95931, 13.33591
mean(na.omit(cont.dvs$movie2DM_bold7_tsnr)); sd(na.omit(cont.dvs$movie2DM_bold7_tsnr)) # 63.1783, 11.81199
tSNR.test = t.test(cont.dvs$rest1_tsnr, cont.dvs$movie2DM_bold7_tsnr)
tSNR.test
# 
# Welch Two Sample t-test
# 
# data:  cont.dvs$rest1_tsnr and cont.dvs$movie2DM_bold7_tsnr
# t = 4.4112, df = 199.1, p-value = 1.682e-05
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   4.302614 11.259399
# sample estimates:
#   mean of x mean of y 
# 70.95931  63.17830 

# - DVARS
mean(cont.dvs$rest1_dvars_raw); sd(cont.dvs$rest1_dvars_raw) # 336.9126, 53.44553
mean(cont.dvs$movie1TP_bold6_dvars_raw); sd(na.omit(cont.dvs$movie1TP_bold6_dvars_raw)) # 342.0405, 55.81328
dvars.test = t.test(cont.dvs$movie1TP_bold6_dvars_raw, cont.dvs$rest1_dvars_raw)
dvars.test
# Welch Two Sample t-test
# 
# data:  cont.dvs$movie1TP_bold6_dvars_raw and cont.dvs$rest1_dvars_raw
# t = 0.67019, df = 201.62, p-value = 0.5035
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -9.959162 20.215064
# sample estimates:
#   mean of x mean of y 
# 342.0405  336.9126 


# # - mov
mean(cont.dvs$rest1_frames_retained_fd05); sd(cont.dvs$rest1_frames_retained_fd05) # 91.73855, 12.34015
mean(cont.dvs$movie1TP_bold6_frames_retained_fd05); sd(cont.dvs$movie1TP_bold6_frames_retained_fd05) # 92.51373, 10.16324
mov.test = t.test(cont.dvs$rest1_frames_retained_fd05, cont.dvs$movie1TP_bold6_frames_retained_fd05)
mov.test
# 
# Welch Two Sample t-test
# 
# data:  cont.dvs$rest1_frames_retained_fd05 and cont.dvs$movie1TP_bold6_frames_retained_fd05
# t = 2.3165, df = 187.3, p-value = 0.02161
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   0.4324132 5.3950378
# sample estimates:
#   mean of x mean of y 
# 95.42745  92.51373 


