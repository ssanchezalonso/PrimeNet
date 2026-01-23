#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
library(lme4)
library(dplyr)

#---------------------------------------------------------------
#----- Run ANOVA with Task * Network  Interaction --------------
#---------------------------------------------------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
df <- read.csv("fcMean_byNetwork_bySubject_n157.csv", header=TRUE)
head(df)


# Summary statistics with movie-rest difference only
meanFC.difference <- subset(df, Task== "Difference")
meanFC.difference %>%
  group_by(Network) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Network                 Mean
# Auditory              0.278 
# Cingulo-Opercular     0.0543
# Default              -0.130 
# Dorsal_Attention     -0.328 
# Frontoparietal        0.0274
# Language              0.304 
# Posterior_Multimodal  0.284 
# Somatomotor           0.141 
# Visual1              -0.268 
# Visual2              -0.340 


# Rest vs movie dataset
meanFC.networks <- subset(df, Task== "Rest" | Task == "Movie")
str(meanFC.networks)
head(meanFC.networks)
meanFC.networks <- droplevels(meanFC.networks)

meanFC.networks$Task = factor(meanFC.networks$Task, levels=c("Rest", "Movie"))
levels(meanFC.networks$Task)

meanFC.networks$Network = as.factor(meanFC.networks$Network) 
levels(meanFC.networks$Network)

# ----- Some plots
library("ggpubr")
ggboxplot(meanFC.networks, x = "Network", y = "MeanFC", color = "Task",
          palette = c("#00AFBB", "#E7B800", "red"))


# Two-way interaction plot
interaction.plot(x.factor = meanFC.networks$Task, trace.factor = meanFC.networks$Network,
                 response = meanFC.networks$MeanFC, fun = mean,
                 type = "b", legend = TRUE,
                 xlab = "Mean FC", ylab="Task",
                 pch=c(1,19), col = c("#00AFBB", "#E7B800", "red"))

# -- Summary 
meanFC.networks %>%
  group_by(Network, Task) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Network              Task     Mean
# Auditory             Rest  -0.154 
# Auditory             Movie  0.124 
# Cingulo-Opercular    Rest  -0.0168
# Cingulo-Opercular    Movie  0.0376
# Default              Rest   0.216 
# Default              Movie  0.0855
# Dorsal_Attention     Rest   0.360 
# Dorsal_Attention     Movie  0.0313
# Frontoparietal       Rest  -0.0393
# Frontoparietal       Movie -0.0119
# Language             Rest  -0.102 
# Language             Movie  0.203 
# Posterior_Multimodal Rest   0.0615
# Posterior_Multimodal Movie  0.345 
# Somatomotor          Rest  -0.0850
# Somatomotor          Movie  0.0559
# Visual1              Rest   0.381 
# Visual1              Movie  0.113 
# Visual2              Rest   0.483 
# Visual2              Movie  0.143 



# Two-way ANOVA with interaction effect
# These two calls are equivalent
res.aov3 <- aov(MeanFC ~ Task * Network + Error(Subject/Task), data = meanFC.networks)
#res.aov3 <- aov(len ~ supp + dose + supp:dose, data = my_data)
summary(res.aov3)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  129.8  0.8322               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1 154.84  154.84   272.3 <2e-16 ***
#   Residuals 156  88.72    0.57                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)    
# Network          9    754   83.81   837.5 <2e-16 ***
# Task:Network     9    647   71.84   717.9 <2e-16 ***
#   Residuals    48024   4806    0.10                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

levels(meanFC.networks$Network)
# [1] "Auditory"             "Cingulo-Opercular"    "Default"              "Dorsal_Attention"     "Frontoparietal"       "Language"             "Posterior_Multimodal"
# [8] "Somatomotor"          "Visual1"              "Visual2"    


# ------ Break down interaction by network ---------------------
# ------------ Auditory
meanFC.Auditory <- subset(meanFC.networks, Network== "Auditory")
meanFC.Auditory %>%
  group_by(Task) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Task    Mean
# Rest  -0.154
# Movie  0.124

# -- Movie > Rest

Auditory <- aov(MeanFC ~ Task + Error(Subject/Task), data = meanFC.Auditory)
summary(Auditory)

# Error: Subject
#           Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  41.77  0.2678               
# 
# Error: Subject:Task
#             Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  30.30  30.296   127.7 <2e-16 ***
#   Residuals 156  37.01   0.237                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Error: Within
#           Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 1256  58.26 0.04638  


# ---- Cingulo-Opercular
meanFC.COpercular <- subset(meanFC.networks, Network== "Cingulo-Opercular")
meanFC.COpercular %>%
  group_by(Task) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Task    Mean
# 1 Rest  -0.0168
# 2 Movie  0.0376

# - Movie > Rest

COpercular <- aov(MeanFC ~ Task + Error(Subject/Task), data = meanFC.COpercular)
summary(COpercular)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  32.93  0.2111               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value  Pr(>F)    
# Task        1  3.012  3.0122    17.2 5.5e-05 ***
# Residuals 156 27.312  0.1751                    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 3768  550.6  0.1461        

# ---- Default
meanFC.Default <- subset(meanFC.networks, Network== "Default")
meanFC.Default %>%
  group_by(Task) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Task    Mean
# 1 Rest  0.216 
# 2 Movie 0.0855

# - Rest > Movie

meanFC.Default <- aov(MeanFC ~ Task + Error(Subject/Task), data = meanFC.Default)
summary(meanFC.Default)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  90.32   0.579               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  43.93   43.93   163.5 <2e-16 ***
#   Residuals 156  41.92    0.27                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 10048   1243  0.1237     

# ---- Dorsal_Attention
meanFC.Dorsal_Attention <- subset(meanFC.networks, Network== "Dorsal_Attention")
meanFC.Dorsal_Attention %>%
  group_by(Task) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Task    Mean
# Rest  0.360 
# Movie 0.0313

# - Rest > Movie

meanFC.Dorsal_Attention <- aov(MeanFC ~ Task + Error(Subject/Task), data = meanFC.Dorsal_Attention)
summary(meanFC.Dorsal_Attention)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  34.61  0.2219               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  76.16   76.16   355.2 <2e-16 ***
#   Residuals 156  33.45    0.21                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 2512  157.2 0.06256 


# ---- Frontoparietal
meanFC.Frontoparietal <- subset(meanFC.networks, Network== "Frontoparietal")
meanFC.Frontoparietal %>%
  group_by(Task) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Task    Mean
# Rest  -0.0393
# Movie -0.0119

# - Movie > Rest

meanFC.Frontoparietal <- aov(MeanFC ~ Task + Error(Subject/Task), data = meanFC.Frontoparietal)
summary(meanFC.Frontoparietal)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  23.11  0.1482               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)  
# Task        1  0.532  0.5316   4.584 0.0338 *
#   Residuals 156 18.092  0.1160                 
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 2512  279.7  0.1114         

# ---- Language
meanFC.Language <- subset(meanFC.networks, Network== "Language")
meanFC.Language %>%
  group_by(Task) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Task    Mean
# 1 Rest  -0.102
# 2 Movie  0.203

# - Movie > Rest

meanFC.Language <- aov(MeanFC ~ Task + Error(Subject/Task), data = meanFC.Language)
summary(meanFC.Language)


# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  32.18  0.2063               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  80.02   80.02   280.1 <2e-16 ***
#   Residuals 156  44.56    0.29                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 3140  287.9 0.09171    


# ---- Posterior_Multimodal
meanFC.Posterior_Multimodal <- subset(meanFC.networks, Network== "Posterior_Multimodal")
meanFC.Posterior_Multimodal %>%
  group_by(Task) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Task    Mean
# 1 Rest  0.0615
# 2 Movie 0.345 

# - Movie > Rest

meanFC.Posterior_Multimodal <- aov(MeanFC ~ Task + Error(Subject/Task), data = meanFC.Posterior_Multimodal)
summary(meanFC.Posterior_Multimodal)


# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  28.78  0.1845               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  50.52   50.52   339.2 <2e-16 ***
#   Residuals 156  23.23    0.15                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 2198  206.8  0.0941               


# ---- Somatomotor
meanFC.Somatomotor <- subset(meanFC.networks, Network== "Somatomotor")
meanFC.Somatomotor %>%
  group_by(Task) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Task    Mean
# 1 Rest  -0.0850
# 2 Movie  0.0559

# - Movie > Rest

meanFC.Somatomotor <- aov(MeanFC ~ Task + Error(Subject/Task), data = meanFC.Somatomotor)
summary(meanFC.Somatomotor)


# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  20.57  0.1319               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Task        1  12.47   12.47   82.96 3.83e-16 ***
#   Residuals 156  23.46    0.15                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 2198  180.2 0.08199            

# ---- Visual1
meanFC.Visual1 <- subset(meanFC.networks, Network== "Visual1")
meanFC.Visual1 %>%
  group_by(Task) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Task    Mean
# 1 Rest  0.381
# 2 Movie 0.113

# - Rest > Movie

meanFC.Visual1 <- aov(MeanFC ~ Task + Error(Subject/Task), data = meanFC.Visual1)
summary(meanFC.Visual1)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156   19.3  0.1237               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  33.75   33.75   348.5 <2e-16 ***
#   Residuals 156  15.11    0.10                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 1570  73.81 0.04701            

# ---- Visual2
meanFC.Visual2 <- subset(meanFC.networks, Network== "Visual2")
meanFC.Visual2 %>%
  group_by(Task) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Task    Mean
# Rest  0.483
# Movie 0.143

# - Rest > Movie

meanFC.Visual2 <- aov(MeanFC ~ Task + Error(Subject/Task), data = meanFC.Visual2)
summary(meanFC.Visual2)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156    165   1.058               
# 
# Error: Subject:Task
#             Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  470.7   470.7   522.8 <2e-16 ***
#   Residuals 156  140.5     0.9                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 16014   1093 0.06828     


