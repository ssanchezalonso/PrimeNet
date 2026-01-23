#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
library(lme4)
library(dplyr)

#---------------------------------------------------------------
#----- Run ANOVA with Task * Parcel  Interaction --------------
#---------------------------------------------------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
df <- read.csv("fcMean_byParcel_bySubject_n157.csv", header=TRUE)
head(df)
meanFC.parcels <- subset(df, Task== "Rest" | Task == "Movie")
meanFC.difference <- subset(df, Task== "Difference")


#Auditory, Language, Posterior-Multimodal, Default, Dorsal-Attention, Visual 1, Visual 2

#---------------------------------------------------------------
#----- Run ANOVA with Auditory Parcels  -----------------------
#---------------------------------------------------------------
head(meanFC.parcels)
auditory.parcels <- subset(meanFC.parcels, Network== "Auditory")

aud.parcels <- aov(MeanFC ~ Task * Parcel + Error(Subject/Task), data = auditory.parcels)
summary(aud.parcels)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  41.77  0.2678               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  30.30  30.296   127.7 <2e-16 ***
#   Residuals 156  37.01   0.237                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)  
# Parcel         4   0.38 0.09443   2.040 0.0866 .
# Task:Parcel    4   0.10 0.02622   0.566 0.6871  
# Residuals   1248  57.78 0.04629                 
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

head(auditory.parcels)
auditory.parcels <- droplevels(auditory.parcels)
levels(auditory.parcels$Parcel)


# -- Plots
library("ggpubr")
ggboxplot(auditory.parcels, x = "Parcel", y = "MeanFC", color = "Task")


# Two-way interaction plot
interaction.plot(x.factor = auditory.parcels$Task, trace.factor = auditory.parcels$Parcel,
                 response = auditory.parcels$MeanFC, fun = mean,
                 type = "b", legend = TRUE,
                 xlab = "Mean FC", ylab="Task",
                 pch=c(1,19), col = c("#00AFBB", "#E7B800", "red"))


#---------------------------------------------------------------
#----- Run ANOVA with Language Parcels  ------------------------
#---------------------------------------------------------------
head(meanFC.parcels)
language.parcels <- subset(meanFC.parcels, Network== "Language")
language.parcels <- droplevels(language.parcels)
head(language.parcels)

lang.parcels <- aov(MeanFC ~ Task * Parcel + Error(Subject/Task), data = language.parcels)
summary(lang.parcels)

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
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Parcel        10  74.90   7.490 112.295  < 2e-16 ***
#   Task:Parcel   10   4.97   0.497   7.452 8.36e-12 ***
#   Residuals   3120 208.09   0.067                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1



# ----- Posthoc Analyses
head(language.parcels)
levels(language.parcels$Parcel)
# "Language_1 "  "Language_10 " "Language_11 " "Language_12 " "Language_18 " "Language_20 " "Language_21 " "Language_5 "  "Language_6 "  "Language_7 "  "Language-8 " 


# -- Plots
library("ggpubr")
plot = ggboxplot(language.parcels, x = "Parcel", y = "MeanFC", color = "Task")
png("Boxplot_LangParcels.png", width = 18, height = 6, units = 'in', res = 300)
plot
dev.off()

# Two-way interaction plot
library(viridis)
png("InteractionPlot_langParcels.png", width = 10, height = 6, units = 'in', res = 300)
interaction.plot(x.factor = language.parcels$Task, trace.factor = language.parcels$Parcel,
                 response = language.parcels$MeanFC, fun = mean,
                 type = "b", legend = TRUE,
                 xlab = "Mean FC", ylab="Task",
                 pch=c(1,19), col = viridis(11))
dev.off()



# Movie-Rest Difference Summary
language.difference <- subset(meanFC.difference, Network== "Language")
language.difference %>%
  group_by(Parcel) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Parcel          Mean
#  "Language_1 "  0.116
#  "Language_10 " 0.298
#  "Language_11 " 0.291
#  "Language_12 " 0.319
#  "Language_18 " 0.345
#  "Language_20 " 0.357
#  "Language_21 " 0.200
#  "Language_5 "  0.335
#  "Language_6 "  0.374
#  "Language_7 "  0.377
#  "Language-8 "  0.337


language_1 <- subset(language.parcels, Parcel == "Language_1 ")
head(language_1)
lang1 <- aov(MeanFC ~ Task + Error(Subject/Task), data = language_1)
summary(lang1)
# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  7.642 0.04898               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Task        1  1.055  1.0551   28.44 3.34e-07 ***
#   Residuals 156  5.787  0.0371                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1



language_2 <- subset(language.parcels, Parcel == "Language_10 ")
head(language_2)
lang2 <- aov(MeanFC ~ Task + Error(Subject/Task), data = language_2)
summary(lang2)
# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  10.36 0.06639               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  6.992   6.992   140.8 <2e-16 ***
#   Residuals 156  7.745   0.050                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


language_12 <- subset(language.parcels, Parcel == "Language_12 ")
head(language_12)
lang12 <- aov(MeanFC ~ Task + Error(Subject/Task), data = language_12)
summary(lang12)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  10.97 0.07034               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  7.992   7.992   121.6 <2e-16 ***
#   Residuals 156 10.253   0.066                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


language_18 <- subset(language.parcels, Parcel == "Language_18 ")
head(language_18)
lang18 <- aov(MeanFC ~ Task + Error(Subject/Task), data = language_18)
summary(lang18)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  12.37 0.07932               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  9.317   9.317   109.8 <2e-16 ***
#   Residuals 156 13.232   0.085                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

language_20 <- subset(language.parcels, Parcel == "Language_20 ")
head(language_20)
lang20 <- aov(MeanFC ~ Task + Error(Subject/Task), data = language_20)
summary(lang20)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  9.667 0.06197               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  10.03  10.027   154.2 <2e-16 ***
#   Residuals 156  10.14   0.065                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 

language_21 <- subset(language.parcels, Parcel == "Language_21 ")
head(language_21)
lang21 <- aov(MeanFC ~ Task + Error(Subject/Task), data = language_21)
summary(lang21)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  9.374 0.06009               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Task        1  3.139  3.1394   72.43 1.35e-14 ***
#   Residuals 156  6.761  0.0433                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


language_5 <- subset(language.parcels, Parcel == "Language_5 ")
head(language_5)
lang5 <- aov(MeanFC ~ Task + Error(Subject/Task), data = language_5)
summary(lang5)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  18.51  0.1186               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Task        1  8.784   8.784   77.14 2.69e-15 ***
#   Residuals 156 17.764   0.114                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 

language_6 <- subset(language.parcels, Parcel == "Language_6 ")
head(language_6)
lang6 <- aov(MeanFC ~ Task + Error(Subject/Task), data = language_6)
summary(lang6)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  10.89 0.06983               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  10.99   10.99     157 <2e-16 ***
#   Residuals 156  10.91    0.07                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

language_7 <- subset(language.parcels, Parcel == "Language_7 ")
head(language_7)
lang7 <- aov(MeanFC ~ Task + Error(Subject/Task), data = language_7)
summary(lang7)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  18.59  0.1191               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  11.14  11.144   106.8 <2e-16 ***
#   Residuals 156  16.28   0.104                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

language_8 <- subset(language.parcels, Parcel == "Language-8 ")
head(language_8)
lang8 <- aov(MeanFC ~ Task + Error(Subject/Task), data = language_8)
summary(lang8)

# 
# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156  22.98  0.1473               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Task        1  8.902   8.902   70.38 2.74e-14 ***
#   Residuals 156 19.730   0.126                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


# #---------------------------------------------------------------
#----- Run ANOVA with PMM Parcels  -----------------------------
#---------------------------------------------------------------
head(meanFC.parcels)
pmm.parcels <- subset(meanFC.parcels, Network== "Posterior_Multimodal")

post.parcels <- aov(MeanFC ~ Task * Parcel  + Error(Subject/Task), data = pmm.parcels)
summary(post.parcels)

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
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Parcel         6  17.01  2.8354  33.140  < 2e-16 ***
#   Task:Parcel    6   2.79  0.4646   5.431 1.38e-05 ***
#   Residuals   2186 187.03  0.0856                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

head(pmm.parcels)
pmm.parcels <- droplevels(pmm.parcels)
levels(pmm.parcels$Parcel)
# "Posterior"               "Posterior_Multimodal "   "Posterior_Multimodal_1 " "Posterior_Multimodal_2 " "Posterior_Multimodal_3 " "Posterior_Multimodal_4 " "Posterior_Multimodal_6 "

# ---- Plots
library("ggpubr")
plot = ggboxplot(pmm.parcels, x = "Parcel", y = "MeanFC", color = "Task")

png("Boxplot_PMMParcels.png", width = 18, height = 6, units = 'in', res = 300)
plot
dev.off()

# Two-way interaction plot
png("InteractionPlot_pmmParcels.png", width = 10, height = 6, units = 'in', res = 300)
interaction.plot(x.factor = pmm.parcels$Task, trace.factor = pmm.parcels$Parcel,
                 response = pmm.parcels$MeanFC, fun = mean,
                 type = "b", legend = TRUE,
                 xlab = "Mean FC", ylab="Task",
                 pch=c(1,19), col = viridis(7))
dev.off()

sapply(language.parcels, class)
# Movie-Rest Difference Summary
pmm.difference <- subset(meanFC.difference, Network== "Posterior_Multimodal")
pmm.difference %>%
  group_by(Parcel) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Parcel                     Mean
# <fct>                     <dbl>
# 1 Posterior                 0.284
# 2 "Posterior_Multimodal "   0.308
# 3 "Posterior_Multimodal_1 " 0.114
# 4 "Posterior_Multimodal_2 " 0.330
# 5 "Posterior_Multimodal_3 " 0.305
# 6 "Posterior_Multimodal_4 " 0.337
# 7 "Posterior_Multimodal_6 " 0.308





#---------------------------------------------------------------
#----- Run ANOVA with Default Parcels  -----------------------------
#---------------------------------------------------------------
head(meanFC.parcels)
default.parcels <- subset(meanFC.parcels, Network== "Default")

def.parcels <- aov(MeanFC ~ Task * Parcel + Error(Subject/Task), data = default.parcels)
summary(def.parcels)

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
# Parcel        32  326.9  10.214  133.91 <2e-16 ***
#   Task:Parcel   32  155.1   4.846   63.53 <2e-16 ***
#   Residuals   9984  761.5   0.076                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

head(default.parcels)
default.parcels <- droplevels(default.parcels)
length(levels(default.parcels$Parcel))

# "Default "    "Default_1 "  "Default_11 " "Default_12 " "Default_13 " "Default_18 " "Default_2 "  "Default_24 " "Default_26 " "Default_28 " "Default_3 "  "Default_30 " "Default_32 " "Default_33 "
#  "Default_35 " "Default_37 " "Default_39 " "Default_4 "  "Default_40 " "Default_41 " "Default_42 " "Default_43 " "Default_5 "  "Default_6 "  "Default_64 " "Default_68 " "Default_69 " "Default_70 "
#  "Default_71 " "Default_74 " "Default_8 "  "Default_9 "  "Default-11 

# ---- Plots
library("ggpubr")
plot = ggboxplot(default.parcels, x = "Parcel", y = "MeanFC", color = "Task")
png("Boxplot_DefaultParcels.png", width = 18, height = 6, units = 'in', res = 300)
plot
dev.off()

# Two-way interaction plot
library(viridis)
png("InteractionPlot_defaultParcels.png", width = 10, height = 6, units = 'in', res = 300)
interaction.plot(x.factor = default.parcels$Task, trace.factor = default.parcels$Parcel,
                 response = default.parcels$MeanFC, fun = mean,
                 type = "b", legend = TRUE,
                 xlab = "Mean FC", ylab="Task",
                 pch=c(1,19), col = viridis(33))
dev.off()

# Movie-Rest Difference Summary
default.difference <- subset(meanFC.difference, Network== "Default")
default.difference %>%
  group_by(Parcel) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

# Parcel           Mean
#   1 "Default "    -0.313 
# 2 "Default_1 "   0.316 
# 3 "Default_11 " -0.319 
# 4 "Default_12 " -0.152 
# 5 "Default_13 " -0.298 
# 6 "Default_18 " -0.301 
# 7 "Default_2 "   0.304 
# 8 "Default_24 " -0.290 
# 9 "Default_26 "  0.299 
# 10 "Default_28 " -0.310 
# 11 "Default_3 "  -0.346 
# 12 "Default_30 " -0.343 
# 13 "Default_32 " -0.0616
# 14 "Default_33 " -0.323 
# 15 "Default_35 " -0.323 
# 16 "Default_37 " -0.300 
# 17 "Default_39 "  0.284 
# 18 "Default_4 "  -0.218 
# 19 "Default_40 "  0.0475
# 20 "Default_41 " -0.122 
# 21 "Default_42 " -0.318 
# 22 "Default_43 " -0.296 
# 23 "Default_5 "  -0.314 
# 24 "Default_6 "  -0.289 
# 25 "Default_64 "  0.310 
# 26 "Default_68 " -0.139 
# 27 "Default_69 " -0.183 
# 28 "Default_70 " -0.0104
# 29 "Default_71 " -0.283 
# 30 "Default_74 " -0.313 
# 31 "Default_8 "  -0.311 
# 32 "Default_9 "   0.303 
# 33 "Default-11 "  0.315 


#---------------------------------------------------------------
#----- Run ANOVA with Dorsal Attention  ------------------------
#---------------------------------------------------------------
head(meanFC.parcels)
attention.parcels <- subset(meanFC.parcels, Network== "Dorsal_Attention")

att.parcels <- aov(MeanFC ~ Task * Parcel + Error(Subject/Task), data = attention.parcels)
summary(att.parcels)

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
# Parcel         8  37.20   4.650  97.052 <2e-16 ***
#   Task:Parcel    8   0.37   0.047   0.978  0.451    
# Residuals   2496 119.59   0.048                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

head(attention.parcels)
attention.parcels <- droplevels(attention.parcels)
levels(attention.parcels$Parcel)
#  "Dorsal_Attention "    "Dorsal_Attention_1 "  "Dorsal_Attention_10 " "Dorsal_Attention_13 " "Dorsal_Attention_18 " "Dorsal_Attention_21 " "Dorsal_Attention_22 " "Dorsal_Attention_6 " 
#  "Dorsal_Attention_9 "


# -- Plots
library("ggpubr")
ggboxplot(attention.parcels, x = "Parcel", y = "MeanFC", color = "Task")


# Two-way interaction plot
interaction.plot(x.factor = attention.parcels$Task, trace.factor = attention.parcels$Parcel,
                 response = attention.parcels$MeanFC, fun = mean,
                 type = "b", legend = TRUE,
                 xlab = "Mean FC", ylab="Task",
                 pch=c(1,19), col = c("#00AFBB", "#E7B800", "red"))

#---------------------------------------------------------------
#-------------- Run ANOVA with Visual1  ------------------------
#---------------------------------------------------------------
head(meanFC.parcels)
visual1.parcels <- subset(meanFC.parcels, Network== "Visual1")

v1.parcels <- aov(MeanFC ~ Task * Parcel + Error(Subject/Task), data = visual1.parcels)
summary(v1.parcels)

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
# Parcel         5  30.16   6.033  231.56 <2e-16 ***
#   Task:Parcel    5   3.00   0.600   23.04 <2e-16 ***
#   Residuals   1560  40.64   0.026                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

head(visual1.parcels)
visual1.parcels <- droplevels(visual1.parcels)
length(levels(visual1.parcels$Parcel))
# "Visual "   "Visual_1 " "Visual_2 " "Visual_3 " "Visual_4 " "Visual_5 "

# -- Plots
library("ggpubr")
plot = ggboxplot(visual1.parcels, x = "Parcel", y = "MeanFC", color = "Task")
png("Boxplot_V1Parcels.png", width = 18, height = 6, units = 'in', res = 300)
plot
dev.off()


# Two-way interaction plot
png("InteractionPlot_v1Parcels.png", width = 10, height = 6, units = 'in', res = 300)
interaction.plot(x.factor = visual1.parcels$Task, trace.factor = visual1.parcels$Parcel,
                 response = visual1.parcels$MeanFC, fun = mean,
                 type = "b", legend = TRUE,
                 xlab = "Mean FC", ylab="Task",
                 pch=c(1,19), col = viridis(6))
dev.off()

#---------------------------------------------------------------
#-------------- Run ANOVA with Visual2  ------------------------
#---------------------------------------------------------------
head(meanFC.parcels)
visual2.parcels <- subset(meanFC.parcels, Network== "Visual2")

v2.parcels <- aov(MeanFC ~ Task * Parcel + Error(Subject/Task), data = visual2.parcels)
summary(v2.parcels)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 156    165   1.058               
# 
# Error: Subject:Task
# Df Sum Sq Mean Sq F value Pr(>F)    
# Task        1  470.7   470.7   522.8 <2e-16 ***
#   Residuals 156  140.5     0.9                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)    
# Parcel         51  410.6   8.052  204.04 <2e-16 ***
#   Task:Parcel    51   54.8   1.075   27.24 <2e-16 ***
#   Residuals   15912  627.9   0.039                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

head(visual2.parcels)
visual2.parcels <- droplevels(visual2.parcels)
length(levels(visual2.parcels$Parcel))

# "Visual2 "    "Visual2_1 "  "Visual2_10 " "Visual2_11 " "Visual2_12 " "Visual2_13 " "Visual2_15 " "Visual2_16 " "Visual2_17 " "Visual2_18 " "Visual2_19 " "Visual2_2 "  "Visual2_20 " "Visual2_21 "
#  "Visual2_23 " "Visual2_24 " "Visual2_25 " "Visual2_26 " "Visual2_27 " "Visual2_28 " "Visual2_29 " "Visual2_3 "  "Visual2_30 " "Visual2_31 " "Visual2_32 " "Visual2_33 " "Visual2_34 " "Visual2_35 "
#  "Visual2_36 " "Visual2_37 " "Visual2_38 " "Visual2_39 " "Visual2_4 "  "Visual2_40 " "Visual2_41 " "Visual2_42 " "Visual2_44 " "Visual2_45 " "Visual2_46 " "Visual2_47 " "Visual2_48 " "Visual2_5 " 
#  "Visual2_50 " "Visual2_51 " "Visual2_52 " "Visual2_53 " "Visual2_6 "  "Visual2_7 "  "Visual2_8 "  "Visual2_9 "  "Visual2-28 " "Visual2-29 "




# -- Plots
library("ggpubr")
plot = ggboxplot(visual2.parcels, x = "Parcel", y = "MeanFC", color = "Task")
png("Boxplot_V2Parcels.png", width = 18, height = 6, units = 'in', res = 300)
plot
dev.off()

# Two-way interaction plot
png("InteractionPlot_v2Parcels.png", width = 10, height = 6, units = 'in', res = 300)
interaction.plot(x.factor = visual2.parcels$Task, trace.factor = visual2.parcels$Parcel,
                 response = visual2.parcels$MeanFC, fun = mean,
                 type = "b", legend = TRUE,
                 xlab = "Mean FC", ylab="Task",
                 pch=c(1,19), col = viridis(52))
dev.off()

sapply(visual2.parcels, class)
# Movie-Rest Difference Summary
language.difference <- subset(meanFC.difference, Network== "Visual2")
visual2_byparcel = language.difference %>%
  group_by(Parcel) %>%
  dplyr::summarize(Mean = mean(MeanFC, na.rm=TRUE))

tibble(visual2_byparcel, options(tibble.print_max = Inf))



# visual2_byparcel$Parcel    $Mean `options(tibble.print_max = Inf)`
# <fct>                      <dbl> <named list>                     
#   1 "Visual2 "              -0.289   <NULL>                           
#   2 "Visual2_1 "            -0.369   <NULL>                           
#   3 "Visual2_10 "           -0.405   <NULL>                           
#   4 "Visual2_11 "           -0.374   <NULL>                           
#   5 "Visual2_12 "           -0.352   <NULL>                           
#   6 "Visual2_13 "           -0.355   <NULL>                           
#   7 "Visual2_15 "           -0.340   <NULL>                           
#   8 "Visual2_16 "           -0.314   <NULL>                           
#   9 "Visual2_17 "            0.316   <NULL>                           
#   10 "Visual2_18 "           -0.340   <NULL>                           
#   11 "Visual2_19 "           -0.365   <NULL>                           
#   12 "Visual2_2 "            -0.358   <NULL>                           
#   13 "Visual2_20 "           -0.405   <NULL>                           
#   14 "Visual2_21 "           -0.232   <NULL>                           
#   15 "Visual2_23 "           -0.392   <NULL>                           
#   16 "Visual2_24 "           -0.369   <NULL>                           
#   17 "Visual2_25 "           -0.392   <NULL>                           
#   18 "Visual2_26 "           -0.359   <NULL>                           
#   19 "Visual2_27 "            0.00778 <NULL>                           
#   20 "Visual2_28 "           -0.316   <NULL>                           
#   21 "Visual2_29 "           -0.399   <NULL>                           
#   22 "Visual2_3 "            -0.390   <NULL>                           
#   23 "Visual2_30 "           -0.418   <NULL>                           
#   24 "Visual2_31 "           -0.415   <NULL>                           
#   25 "Visual2_32 "           -0.356   <NULL>                           
#   26 "Visual2_33 "           -0.423   <NULL>                           
#   27 "Visual2_34 "           -0.380   <NULL>                           
#   28 "Visual2_35 "           -0.317   <NULL>                           
#   29 "Visual2_36 "           -0.379   <NULL>                           
#   30 "Visual2_37 "           -0.431   <NULL>                           
#   31 "Visual2_38 "           -0.368   <NULL>                           
#   32 "Visual2_39 "           -0.371   <NULL>                           
#   33 "Visual2_4 "            -0.377   <NULL>                           
#   34 "Visual2_40 "           -0.340   <NULL>                           
#   35 "Visual2_41 "           -0.318   <NULL>                           
#   36 "Visual2_42 "           -0.321   <NULL>                           
#   37 "Visual2_44 "           -0.183   <NULL>                           
#   38 "Visual2_45 "           -0.382   <NULL>                           
#   39 "Visual2_46 "           -0.349   <NULL>                           
#   40 "Visual2_47 "           -0.387   <NULL>                           
#   41 "Visual2_48 "           -0.310   <NULL>                           
#   42 "Visual2_5 "            -0.403   <NULL>                           
#   43 "Visual2_50 "           -0.400   <NULL>                           
#   44 "Visual2_51 "           -0.368   <NULL>                           
#   45 "Visual2_52 "           -0.418   <NULL>                           
#   46 "Visual2_53 "           -0.339   <NULL>                           
#   47 "Visual2_6 "            -0.468   <NULL>                           
#   48 "Visual2_7 "            -0.395   <NULL>                           
#   49 "Visual2_8 "            -0.361   <NULL>                           
#   50 "Visual2_9 "            -0.341   <NULL>                           
#   51 "Visual2-28 "           -0.279   <NULL>                           
#   52 "Visual2-29 "           -0.269   <NULL>                

