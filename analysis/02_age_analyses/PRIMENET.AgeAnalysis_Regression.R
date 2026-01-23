# --- This file computes regression for Age by Mean FC for Movie-Rest
# --- It creates associated plots

#---------------------------------------------------------------
#----- Framewise Displacement Value = 0.5 & and 0.5 pmask ------
#---------------------------------------------------------------

# # ---- Summary of best models per network -----

Language
FC.reg.dvars <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars)
# Coefficients:
#               Estimate Std. Error t value Pr(>|t|)  
# (Intercept)  0.219767   0.112732   1.949   0.0531 .
# Age          0.012085   0.005575   2.168   0.0318 *
# Diagnosis    0.026873   0.037424   0.718   0.4738  
# Site        -0.026558   0.038613  -0.688   0.4926  
# FD           0.019069   0.523584   0.036   0.9710  
# dvarsme     -0.296726   0.730843  -0.406   0.6853  
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2271 on 151 degrees of freedom
# Multiple R-squared:  0.03894,	Adjusted R-squared:  0.007112 
# F-statistic: 1.223 on 5 and 151 DF,  p-value: 0.3008

Language
FC.reg.dvars2 <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars2)
anova(FC.reg.dvars, FC.reg.dvars2)

# -- linear model is better than quadratic
# Analysis of Variance Table
# 
# Model 1: MeanFC ~ Age + Diagnosis + Site + FD + dvarsme
# Model 2: MeanFC ~ Age + Age2 + Diagnosis + Site + FD + dvarsme
# Res.Df    RSS Df Sum of Sq      F Pr(>F)
# 1    151 7.7868                           
# 2    150 7.7034  1  0.083426 1.6245 0.2044


PMM
FC.PMM.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -0.142175   0.191075  -0.744   0.4580   
# Age          0.080088   0.029744   2.693   0.0079 **
# Age2        -0.002986   0.001204  -2.480   0.0142 * 
# Diagnosis    0.029561   0.031212   0.947   0.3451   
# Site        -0.032808   0.032173  -1.020   0.3095   
# FD           0.378118   0.436250   0.867   0.3875   
# dvarsme      0.674960   0.609022   1.108   0.2695   
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1892 on 150 degrees of freedom
# Multiple R-squared:  0.07551,	Adjusted R-squared:  0.03853 
# F-statistic: 2.042 on 6 and 150 DF,  p-value: 0.06349

PMM
FC.PMM.reg.cov <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg.cov)
anova(FC.PMM.reg.cov, FC.PMM.reg2.cov)
# -- Quadratic model is better than linear
# Analysis of Variance Table
# 
# Model 1: MeanFC ~ Age + Diagnosis + Site + FD + dvarsme
# Model 2: MeanFC ~ Age + Age2 + Diagnosis + Site + FD + dvarsme
# Res.Df    RSS Df Sum of Sq      F  Pr(>F)  
# 1    151 5.5898                              
# 2    150 5.3696  1    0.2202 6.1513 0.01424 *
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


V2
FC.reg.dvars <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.333371   0.090030  -3.703 0.000298 ***
# Age         -0.010154   0.004452  -2.281 0.023970 *  
# Diagnosis   -0.041297   0.029888  -1.382 0.169096    
# Site         0.054361   0.030837   1.763 0.079951 .  
# FD          -0.363327   0.418144  -0.869 0.386278    
# dvarsme      0.371164   0.583664   0.636 0.525790    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1814 on 151 degrees of freedom
# Multiple R-squared:  0.08071,	Adjusted R-squared:  0.05027 
# F-statistic: 2.651 on 5 and 151 DF,  p-value: 0.02501


# Auditory
FC.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#               Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -2.182357   0.810757  -2.692  0.00792 **
# Age          0.626685   0.209288   2.994  0.00322 **
# Age2        -0.047058   0.017229  -2.731  0.00707 **
# Age3         0.001109   0.000452   2.453  0.01533 * 
# Diagnosis    0.069801   0.049065   1.423  0.15694   
# Site        -0.070940   0.050584  -1.402  0.16287   
# FD           0.720137   0.690431   1.043  0.29863   
# dvarsme     -0.299605   0.955820  -0.313  0.75437   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2969 on 149 degrees of freedom
# Multiple R-squared:  0.1126,	Adjusted R-squared:  0.07087 
# F-statistic:   2.7 on 7 and 149 DF,  p-value: 0.01158


FC.reg.cov <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.cov)
anova(FC.reg.cov, FC.reg3.cov)
# -- A cubic model is a better fit than a linear model
# Analysis of Variance Table
# 
# Model 1: MeanFC ~ Age + Diagnosis + Site + FD + dvarsme
# Model 2: MeanFC ~ Age + Age2 + Age3 + Diagnosis + Site + FD + dvarsme
# Res.Df    RSS Df Sum of Sq      F   Pr(>F)   
# 1    151 14.298                                
# 2    149 13.138  2    1.1607 6.5818 0.001823 **
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

FC.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
anova(FC.reg2.cov, FC.reg3.cov)
# Cubic is better than quadratic
# Analysis of Variance Table
# 
# Model 1: MeanFC ~ Age2 + Diagnosis + Site + FD + dvarsme
# Model 2: MeanFC ~ Age + Age2 + Age3 + Diagnosis + Site + FD + dvarsme
# Res.Df    RSS Df Sum of Sq      F   Pr(>F)   
# 1    151 14.313                                
# 2    149 13.138  2    1.1756 6.6666 0.001687 **
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1



DORSAL-ATTENTION
FC.reg.dvars <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.435157   0.105396  -4.129 6.01e-05 ***
# Age         -0.009697   0.005212  -1.861  0.06476 .  
# Diagnosis   -0.032505   0.034989  -0.929  0.35437    
# Site         0.096640   0.036100   2.677  0.00825 ** 
# FD          -0.217854   0.489512  -0.445  0.65693    
# dvarsme     -0.923775   0.683283  -1.352  0.17841    
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2123 on 151 degrees of freedom
# Multiple R-squared:  0.08432,	Adjusted R-squared:  0.054 
# F-statistic: 2.781 on 5 and 151 DF,  p-value: 0.01965




# ---- Create datasets by network -----
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
#FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
#FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL_ageNumeric.csv", header=TRUE)
FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL_ageNumeric_withCovariates.csv", header=TRUE)
head(FCmean.byAge)

FCmean.Difference = data.frame(Network = FCmean.byAge$Network, Parcel = FCmean.byAge$Parcel, Subject = FCmean.byAge$Subject, 
                               FCDifference = FCmean.byAge$FCDifference, Age = FCmean.byAge$age.Numeric, Diagnosis = FCmean.byAge$Diagnosis, 
                               Site = FCmean.byAge$Site, FD = FCmean.byAge$FD, dvarsme = FCmean.byAge$dvarsme)
levels(FCmean.Difference$Network)
# [1] "Auditory"              "Cingulo-Opercular"     "Default"               "Dorsal_Attention "     "Frontoparietal"        "Language"             
# [7] "Posterior_Multimodal " "Somatomotor"           "Visual1"               "Visual2"      

str(FCmean.Difference)
FCmean.Auditory = FCmean.Difference[ which(FCmean.Difference$Network=="Auditory"),] # --- Age effect
head(FCmean.Auditory)

FCmean.CinguloOpercular = FCmean.Difference[ which(FCmean.Difference$Network=="Cingulo-Opercular"),] 
head(FCmean.CinguloOpercular)

FCmean.Default = FCmean.Difference[ which(FCmean.Difference$Network=="Default"),]
head(FCmean.Default)

FCmean.Dorsal_Attention  = FCmean.Difference[ which(FCmean.Difference$Network=="Dorsal_Attention "),]
head(FCmean.Dorsal_Attention)

FCmean.Frontoparietal = FCmean.Difference[ which(FCmean.Difference$Network=="Frontoparietal"),] # --- Age effect
head(FCmean.Frontoparietal)

FCmean.Language = FCmean.Difference[ which(FCmean.Difference$Network=="Language"),] # --- Age effect
head(FCmean.Language)

FCmean.Posterior_Multimodal  = FCmean.Difference[ which(FCmean.Difference$Network=="Posterior_Multimodal "),] # --- Age effect
head(FCmean.Posterior_Multimodal)

FCmean.Somatomotor = FCmean.Difference[ which(FCmean.Difference$Network=="Somatomotor"),]
head(FCmean.Somatomotor)

FCmean.Visual1 = FCmean.Difference[ which(FCmean.Difference$Network=="Visual1"),]
head(FCmean.Visual1)

FCmean.Visual2 = FCmean.Difference[ which(FCmean.Difference$Network=="Visual2"),] # --- Age effect
head(FCmean.Visual2)


# --- Language network
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
library(plyr)
mean.bySubj <- ddply(FCmean.Language, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

scatter.smooth(x=mean.bySubj$Age, y=mean.bySubj$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj$Age, mean.bySubj$MeanFC) 
0.173231

# --- Linear term --- 
FC.reg <- lm(MeanFC ~ Age, data = mean.bySubj)
summary(FC.reg)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)   
# (Intercept) 0.169654   0.064114   2.646  0.00898 **
# Age         0.012043   0.005499   2.190  0.03003 * 
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2252 on 155 degrees of freedom
# Multiple R-squared:  0.03001,	Adjusted R-squared:  0.02375 
# F-statistic: 4.795 on 1 and 155 DF,  p-value: 0.03003

# ====> Best performing model
FC.reg.dvars <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars)
# Coefficients:
#               Estimate Std. Error t value Pr(>|t|)  
# (Intercept)  0.219767   0.112732   1.949   0.0531 .
# Age          0.012085   0.005575   2.168   0.0318 *
# Diagnosis    0.026873   0.037424   0.718   0.4738  
# Site        -0.026558   0.038613  -0.688   0.4926  
# FD           0.019069   0.523584   0.036   0.9710  
# dvarsme     -0.296726   0.730843  -0.406   0.6853  
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2271 on 151 degrees of freedom
# Multiple R-squared:  0.03894,	Adjusted R-squared:  0.007112 
# F-statistic: 1.223 on 5 and 151 DF,  p-value: 0.3008

coefficients(FC.reg.dvars)
# (Intercept)         Age   Diagnosis        Site          FD     dvarsme 
# 0.21976743  0.01208486  0.02687290 -0.02655800  0.01906876 -0.29672623 

attach(mean.bySubj)
# --- Quadratic term --- 
Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.078668   0.206195  -0.382    0.703
# Age          0.056207   0.035291   1.593    0.113
# Age2        -0.001809   0.001428  -1.267    0.207
# 
# Residual standard error: 0.2247 on 154 degrees of freedom
# Multiple R-squared:  0.04001,	Adjusted R-squared:  0.02755 
# F-statistic: 3.209 on 2 and 154 DF,  p-value: 0.04309

FC.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.034254   0.228863  -0.150    0.881
# Age          0.056935   0.035626   1.598    0.112
# Age2        -0.001838   0.001442  -1.275    0.204
# Diagnosis    0.029000   0.037385   0.776    0.439
# Site        -0.026064   0.038536  -0.676    0.500
# FD           0.013369   0.522524   0.026    0.980
# dvarsme     -0.279288   0.729464  -0.383    0.702
# 
# Residual standard error: 0.2266 on 150 degrees of freedom
# Multiple R-squared:  0.04923,	Adjusted R-squared:  0.0112 
# F-statistic: 1.295 on 6 and 150 DF,  p-value: 0.2631

Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)    
# (Intercept) 0.2449369  0.0352908   6.941    1e-10 ***
# Age2        0.0004377  0.0002232   1.961   0.0517 .  
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2258 on 155 degrees of freedom
# Multiple R-squared:  0.0242,	Adjusted R-squared:  0.01791 
# F-statistic: 3.844 on 1 and 155 DF,  p-value: 0.05171

FC.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)   
# (Intercept)  0.2951744  0.0999409   2.953  0.00365 **
# Age2         0.0004384  0.0002264   1.937  0.05467 . 
# Diagnosis    0.0266841  0.0375482   0.711  0.47839   
# Site        -0.0264449  0.0387326  -0.683  0.49581   
# FD           0.0312755  0.5250853   0.060  0.95258   
# dvarsme     -0.2893459  0.7331811  -0.395  0.69366   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2278 on 151 degrees of freedom
# Multiple R-squared:  0.03304,	Adjusted R-squared:  0.001025 
# F-statistic: 1.032 on 5 and 151 DF,  p-value: 0.4009



# --- Cubic term ---
Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age+Age2+Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.6269111  0.6064726  -1.034    0.303
# Age          0.2030648  0.1567983   1.295    0.197
# Age2        -0.0141274  0.0128936  -1.096    0.275
# Age3         0.0003250  0.0003381   0.961    0.338
# 
# Residual standard error: 0.2248 on 153 degrees of freedom
# Multiple R-squared:  0.04578,	Adjusted R-squared:  0.02707 
# F-statistic: 2.447 on 3 and 153 DF,  p-value: 0.06601

FC.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.6039006  0.6187928  -0.976    0.331
# Age          0.2112209  0.1597350   1.322    0.188
# Age2        -0.0147891  0.0131501  -1.125    0.263
# Age3         0.0003419  0.0003450   0.991    0.323
# Diagnosis    0.0268840  0.0374478   0.718    0.474
# Site        -0.0283612  0.0386075  -0.735    0.464
# FD           0.0807052  0.5269564   0.153    0.878
# dvarsme     -0.2784790  0.7295091  -0.382    0.703
# 
# Residual standard error: 0.2266 on 149 degrees of freedom
# Multiple R-squared:  0.05546,	Adjusted R-squared:  0.01108 



Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)    
# (Intercept) 2.698e-01  2.687e-02  10.041   <2e-16 ***
# Age3        1.944e-05  1.116e-05   1.742   0.0835 .  
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2264 on 155 degrees of freedom
# Multiple R-squared:  0.0192,	Adjusted R-squared:  0.01287 
# F-statistic: 3.034 on 1 and 155 DF,  p-value: 0.08352

FC.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)   
# (Intercept)  3.200e-01  9.773e-02   3.274  0.00131 **
# Age3         1.943e-05  1.132e-05   1.717  0.08799 . 
# Diagnosis    2.656e-02  3.766e-02   0.705  0.48164   
# Site        -2.641e-02  3.884e-02  -0.680  0.49759   
# FD           4.776e-02  5.261e-01   0.091  0.92778   
# dvarsme     -2.796e-01  7.351e-01  -0.380  0.70418   
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2284 on 151 degrees of freedom
# Multiple R-squared:  0.02801,	Adjusted R-squared:  -0.004174 
# F-statistic: 0.8703 on 5 and 151 DF,  p-value: 0.5026



library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +  theme_classic(base_size = 20) + theme(text = element_text(size=20)) +
  theme(axis.text.x = element_text(size=20)) +   theme(axis.text.y = element_text(size=20)) 

#plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot

png("LNet_RegressionPlot_linearTerm_fc_byAgeGroup_n157_withNetworks_withCovariates.png", width = 6, height = 5, units = 'in', res = 800)
plot
dev.off()


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^2), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()



# --- Posterior Multimodal network
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj.PMM <- ddply(FCmean.Posterior_Multimodal, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj.PMM, 44)
head(mean.bySubj.PMM)

scatter.smooth(x=mean.bySubj.PMM$Age, y=mean.bySubj.PMM$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj.PMM$Age, mean.bySubj.PMM$MeanFC) 
0.1309836

# --- Linear term
attach(mean.bySubj.PMM)
FC.PMM.reg <- lm(MeanFC ~ Age, data = mean.bySubj.PMM)
summary(FC.PMM.reg)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)    
# (Intercept) 0.197347   0.054642   3.612  0.00041 ***
# Age         0.007710   0.004687   1.645  0.10202    
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1919 on 155 degrees of freedom
# Multiple R-squared:  0.01716,	Adjusted R-squared:  0.01082 
# F-statistic: 2.706 on 1 and 155 DF,  p-value: 0.102

FC.PMM.reg.cov <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg.cov)

# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept)  0.270519   0.095514   2.832  0.00525 **
# Age          0.007222   0.004724   1.529  0.12835   
# Diagnosis    0.026104   0.031708   0.823  0.41166   
# Site        -0.033611   0.032715  -1.027  0.30589   
# FD           0.387377   0.443613   0.873  0.38392   
# dvarsme      0.646629   0.619214   1.044  0.29803   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1924 on 151 degrees of freedom
# Multiple R-squared:  0.0376,	Adjusted R-squared:  0.005733 
# F-statistic:  1.18 on 5 and 151 DF,  p-value: 0.3217


# --- Quadratic term
Age2 <- Age^2
FC.PMM.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj.PMM)
summary(FC.PMM.reg2)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -0.203735   0.173343  -1.175  0.24168   
# Age          0.079042   0.029668   2.664  0.00854 **
# Age2        -0.002922   0.001201  -2.434  0.01608 * 
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1889 on 154 degrees of freedom
# Multiple R-squared:  0.05357,	Adjusted R-squared:  0.04127 
# F-statistic: 4.358 on 2 and 154 DF,  p-value: 0.01442

# ===> Best performing model
FC.PMM.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -0.142175   0.191075  -0.744   0.4580   
# Age          0.080088   0.029744   2.693   0.0079 **
# Age2        -0.002986   0.001204  -2.480   0.0142 * 
# Diagnosis    0.029561   0.031212   0.947   0.3451   
# Site        -0.032808   0.032173  -1.020   0.3095   
# FD           0.378118   0.436250   0.867   0.3875   
# dvarsme      0.674960   0.609022   1.108   0.2695   
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1892 on 150 degrees of freedom
# Multiple R-squared:  0.07551,	Adjusted R-squared:  0.03853 
# F-statistic: 2.042 on 6 and 150 DF,  p-value: 0.06349



FC.PMM.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj.PMM)
summary(FC.PMM.reg2)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)    
# (Intercept) 0.2513421  0.0300972   8.351 3.55e-14 ***
# Age2        0.0002375  0.0001904   1.248    0.214    
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1926 on 155 degrees of freedom
# Multiple R-squared:  0.009943,	Adjusted R-squared:  0.003555 
# F-statistic: 1.557 on 1 and 155 DF,  p-value: 0.214


FC.PMM.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg2.cov)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  0.3212165  0.0847141   3.792 0.000216 ***
# Age2         0.0002159  0.0001919   1.125 0.262185    
# Diagnosis    0.0263024  0.0318274   0.826 0.409877    
# Site        -0.0333443  0.0328313  -1.016 0.311433    
# FD           0.4033054  0.4450844   0.906 0.366309    
# dvarsme      0.6608119  0.6214751   1.063 0.289345    
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1931 on 151 degrees of freedom
# Multiple R-squared:  0.03083,	Adjusted R-squared:  -0.001262 
# F-statistic: 0.9607 on 5 and 151 DF,  p-value: 0.4439


Age3 <- Age^3
FC.PMM.reg3 <- lm(MeanFC ~ Age + Age2 + Age3, data = mean.bySubj.PMM)
summary(FC.PMM.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.5451628  0.5105411  -1.068    0.287
# Age          0.1705006  0.1319961   1.292    0.198
# Age2        -0.0105937  0.0108541  -0.976    0.331
# Age3         0.0002024  0.0002846   0.711    0.478
# 
# Residual standard error: 0.1892 on 153 degrees of freedom
# Multiple R-squared:  0.05668,	Adjusted R-squared:  0.03819 
# F-statistic: 3.065 on 3 and 153 DF,  p-value: 0.02987

FC.PMM.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.5181045  0.5172618  -1.002    0.318
# Age          0.1819066  0.1335258   1.362    0.175
# Age2        -0.0115330  0.0109924  -1.049    0.296
# Age3         0.0002256  0.0002884   0.782    0.435
# Diagnosis    0.0281640  0.0313034   0.900    0.370
# Site        -0.0343244  0.0322728  -1.064    0.289
# FD           0.4225549  0.4404938   0.959    0.339
# dvarsme      0.6754937  0.6098119   1.108    0.270
# 
# Residual standard error: 0.1894 on 149 degrees of freedom
# Multiple R-squared:  0.07929,	Adjusted R-squared:  0.03604 
# F-statistic: 1.833 on 7 and 149 DF,  p-value: 0.08488


FC.PMM.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj.PMM)
summary(FC.PMM.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) 2.686e-01  2.291e-02  11.724   <2e-16 ***
# Age3        8.417e-06  9.517e-06   0.884    0.378    
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1931 on 155 degrees of freedom
# Multiple R-squared:  0.00502,	Adjusted R-squared:  -0.001399 
# F-statistic: 0.7821 on 1 and 155 DF,  p-value: 0.3779


FC.PMM.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  3.368e-01  8.281e-02   4.067 7.64e-05 ***
# Age3         7.300e-06  9.589e-06   0.761    0.448    
# Diagnosis    2.660e-02  3.191e-02   0.834    0.406    
# Site        -3.311e-02  3.291e-02  -1.006    0.316    
# FD           4.191e-01  4.458e-01   0.940    0.349    
# dvarsme      6.753e-01  6.229e-01   1.084    0.280    
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1935 on 151 degrees of freedom
# Multiple R-squared:  0.02644,	Adjusted R-squared:  -0.005801 
# F-statistic: 0.8201 on 5 and 151 DF,  p-value: 0.5372



library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.PMM, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.PMM, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^2), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd


png("PMM_RegressionPlot_QuatraticTerm_fc_byAgeGroup_n157_withNetworks_withCovariates.png", width = 6, height = 5, units = 'in', res = 800)
plot.fd
dev.off()


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.PMM, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^3), fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  + theme_classic(base_size = 20) + theme(text = element_text(size=20)) +
 theme(axis.text.x = element_text(size=25)) +   theme(axis.text.y = element_text(size=25)) 

# plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot

png("PMM_RegressionPlot_CubicTerm_fc_byAgeGroup_n157_withNetworks_withCovariates.png", width = 7, height = 6, units = 'in', res = 800)
plot
dev.off()



# --- Visual2 network
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.Visual2, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

scatter.smooth(x=mean.bySubj$Age, y=mean.bySubj$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj$Age, mean.bySubj$MeanFC) 
-0.1816978

# --- Linear term --- 
# -- Best performing model
Age = mean.bySubj$Age
FC.reg <- lm(MeanFC ~ Age, data = mean.bySubj)
summary(FC.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.224147   0.052272  -4.288 3.16e-05 ***
#   Age         -0.010314   0.004484  -2.300   0.0228 *  
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1836 on 155 degrees of freedom
# Multiple R-squared:  0.03301,	Adjusted R-squared:  0.02678 
# F-statistic: 5.292 on 1 and 155 DF,  p-value: 0.02276

# === Best performing model
FC.reg.dvars <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.333371   0.090030  -3.703 0.000298 ***
# Age         -0.010154   0.004452  -2.281 0.023970 *  
# Diagnosis   -0.041297   0.029888  -1.382 0.169096    
# Site         0.054361   0.030837   1.763 0.079951 .  
# FD          -0.363327   0.418144  -0.869 0.386278    
# dvarsme      0.371164   0.583664   0.636 0.525790    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1814 on 151 degrees of freedom
# Multiple R-squared:  0.08071,	Adjusted R-squared:  0.05027 
# F-statistic: 2.651 on 5 and 151 DF,  p-value: 0.02501


# --- Quadratic term --- 
Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.2729699  0.1689329  -1.616    0.108
# Age         -0.0016310  0.0289133  -0.056    0.955
# Age2        -0.0003557  0.0011701  -0.304    0.762
# 
# Residual standard error: 0.1841 on 154 degrees of freedom
# Multiple R-squared:  0.03359,	Adjusted R-squared:  0.02104 
# F-statistic: 2.677 on 2 and 154 DF,  p-value: 0.07199


FC.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.3794548  0.1837100  -2.066   0.0406 *
# Age         -0.0020175  0.0285976  -0.071   0.9439  
# Age2        -0.0003334  0.0011576  -0.288   0.7737  
# Diagnosis   -0.0409109  0.0300089  -1.363   0.1748  
# Site         0.0544506  0.0309328   1.760   0.0804 .
# FD          -0.3643611  0.4194346  -0.869   0.3864  
# dvarsme      0.3743277  0.5855473   0.639   0.5236  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1819 on 150 degrees of freedom
# Multiple R-squared:  0.08122,	Adjusted R-squared:  0.04447 
# F-statistic:  2.21 on 6 and 150 DF,  p-value: 0.04509

Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.2823599  0.0286783  -9.846   <2e-16 ***
#   Age2        -0.0004209  0.0001814  -2.321   0.0216 *  
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1835 on 155 degrees of freedom
# Multiple R-squared:  0.03357,	Adjusted R-squared:  0.02734 
# F-statistic: 5.385 on 1 and 155 DF,  p-value: 0.02162

FC.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.3911283  0.0795504  -4.917 2.27e-06 ***
# Age2        -0.0004141  0.0001802  -2.298   0.0229 *  
# Diagnosis   -0.0408288  0.0298874  -1.366   0.1739    
# Site         0.0544641  0.0308301   1.767   0.0793 .  
# FD          -0.3649956  0.4179543  -0.873   0.3839    
# dvarsme      0.3746841  0.5835931   0.642   0.5218    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1813 on 151 degrees of freedom
# Multiple R-squared:  0.08119,	Adjusted R-squared:  0.05076 
# F-statistic: 2.668 on 5 and 151 DF,  p-value: 0.02423


# --- Cubic term ---
Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age+Age2+Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.0319659  0.4979422  -0.064    0.949
# Age         -0.0661887  0.1287387  -0.514    0.608
# Age2         0.0050592  0.0105862   0.478    0.633
# Age3        -0.0001429  0.0002776  -0.515    0.608
# 
# Residual standard error: 0.1846 on 153 degrees of freedom
# Multiple R-squared:  0.03526,	Adjusted R-squared:  0.01635 
# F-statistic: 1.864 on 3 and 153 DF,  p-value: 0.138

FC.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.0465401  0.4974786  -0.094   0.9256  
# Age         -0.0921857  0.1284190  -0.718   0.4740  
# Age2         0.0072355  0.0105720   0.684   0.4948  
# Age3        -0.0001998  0.0002774  -0.720   0.4725  
# Diagnosis   -0.0396739  0.0301062  -1.318   0.1896  
# Site         0.0557931  0.0310385   1.798   0.0743 .
# FD          -0.4037138  0.4236467  -0.953   0.3422  
# dvarsme      0.3738549  0.5864891   0.637   0.5248  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1822 on 149 degrees of freedom
# Multiple R-squared:  0.08441,	Adjusted R-squared:  0.04139 
# F-statistic: 1.962 on 7 and 149 DF,  p-value: 0.06388




Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -3.024e-01  2.178e-02 -13.883   <2e-16 ***
#   Age3        -2.085e-05  9.048e-06  -2.304   0.0225 *  
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1836 on 155 degrees of freedom
# Multiple R-squared:  0.03312,	Adjusted R-squared:  0.02688 
# F-statistic: 5.309 on 1 and 155 DF,  p-value: 0.02254

FC.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -4.113e-01  7.760e-02  -5.301 4.02e-07 ***
# Age3        -2.055e-05  8.986e-06  -2.287   0.0236 *  
# Diagnosis   -4.037e-02  2.990e-02  -1.350   0.1790    
# Site         5.464e-02  3.084e-02   1.772   0.0785 .  
# FD          -3.732e-01  4.178e-01  -0.893   0.3731    
# dvarsme      3.749e-01  5.837e-01   0.642   0.5217    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1813 on 151 degrees of freedom
# Multiple R-squared:  0.08088,	Adjusted R-squared:  0.05044 
# F-statistic: 2.657 on 5 and 151 DF,  p-value: 0.02473


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-1,0.2), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  + theme_classic(base_size = 25) +
  theme(axis.text.x = element_text(size=25)) +   theme(axis.text.y = element_text(size=25)) 

#plot.fd = plot + stat_cor(method = "spearman", label.x = 12, label.y = 0.8,  size = 4.5)
plot

png("Visual2_RegressionPlot_linearTerm_fc_byAgeGroup_n157_withNetworks_withCovariates.png", width = 6, height = 5, units = 'in', res = 800)
plot
dev.off()




# [1] "Auditory"              "Cingulo-Opercular"     "Default"               "Dorsal_Attention "     "Frontoparietal"                    
#  " "Somatomotor"           "Visual1"          "      
# --- AUDITORY NETWORK
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.Auditory, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

scatter.smooth(x=mean.bySubj$Age, y=mean.bySubj$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj$Age, mean.bySubj$MeanFC) 
0.03617342

# --- Linear term --- 
Age = mean.bySubj$Age
FC.reg <- lm(MeanFC ~ Age, data = mean.bySubj)
summary(FC.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) 0.239786   0.087937   2.727  0.00713 **
#   Age         0.003399   0.007543   0.451  0.65287   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.3088 on 155 degrees of freedom
# Multiple R-squared:  0.001309,	Adjusted R-squared:  -0.005135 
# F-statistic: 0.2031 on 1 and 155 DF,  p-value: 0.6529

FC.reg.dvars <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)  
# (Intercept)  0.363414   0.152761   2.379   0.0186 *
# Age          0.003002   0.007555   0.397   0.6916  
# Diagnosis    0.070818   0.050713   1.396   0.1646  
# Site        -0.064847   0.052324  -1.239   0.2171  
# FD           0.517403   0.709497   0.729   0.4670  
# dvarsme     -0.350158   0.990348  -0.354   0.7242  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.3077 on 151 degrees of freedom
# Multiple R-squared:  0.03416,	Adjusted R-squared:  0.002179 
# F-statistic: 1.068 on 5 and 151 DF,  p-value: 0.3804


# --- Quadratic term --- 
Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -0.442683   0.278333  -1.590  0.11378   
# Age          0.124777   0.047637   2.619  0.00969 **
# Age2        -0.004973   0.001928  -2.579  0.01083 * 
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.3034 on 154 degrees of freedom
# Multiple R-squared:  0.04267,	Adjusted R-squared:  0.03023 
# F-statistic: 3.432 on 2 and 154 DF,  p-value: 0.03482


FC.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)

Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -0.334753   0.304852  -1.098  0.27393   
# Age          0.126272   0.047456   2.661  0.00864 **
# Age2        -0.005052   0.001921  -2.630  0.00943 **
# Diagnosis    0.076665   0.049797   1.540  0.12578   
# Site        -0.063490   0.051331  -1.237  0.21807   
# FD           0.501739   0.696019   0.721  0.47211   
# dvarsme     -0.302229   0.971670  -0.311  0.75620   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.3019 on 150 degrees of freedom
# Multiple R-squared:  0.07673,	Adjusted R-squared:  0.0398 
# F-statistic: 2.078 on 6 and 150 DF,  p-value: 0.05907


FC.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept)  3.959e-01  1.351e-01   2.930  0.00391 **
# Age2        -3.159e-06  3.060e-04  -0.010  0.99177   
# Diagnosis    7.153e-02  5.075e-02   1.409  0.16078   
# Site        -6.433e-02  5.235e-02  -1.229  0.22103   
# FD           5.415e-01  7.097e-01   0.763  0.44671   
# dvarsme     -3.245e-01  9.910e-01  -0.327  0.74376   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.3079 on 151 degrees of freedom
# Multiple R-squared:  0.03315,	Adjusted R-squared:  0.001136 
# F-statistic: 1.035 on 5 and 151 DF,  p-value: 0.3989


# --- Cubic term ---
Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age+Age2+Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -2.1796224  0.8074262  -2.699  0.00773 **
#   Age          0.5900509  0.2087532   2.827  0.00533 **
#   Age2        -0.0439986  0.0171659  -2.563  0.01134 * 
#   Age3         0.0010295  0.0004501   2.288  0.02353 * 
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2993 on 153 degrees of freedom
# Multiple R-squared:  0.07433,	Adjusted R-squared:  0.05618 
# F-statistic: 4.095 on 3 and 153 DF,  p-value: 0.007897

# ==> Best performing model
FC.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -2.182357   0.810757  -2.692  0.00792 **
# Age          0.626685   0.209288   2.994  0.00322 **
# Age2        -0.047058   0.017229  -2.731  0.00707 **
# Age3         0.001109   0.000452   2.453  0.01533 * 
# Diagnosis    0.069801   0.049065   1.423  0.15694   
# Site        -0.070940   0.050584  -1.402  0.16287   
# FD           0.720137   0.690431   1.043  0.29863   
# dvarsme     -0.299605   0.955820  -0.313  0.75437   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2969 on 149 degrees of freedom
# Multiple R-squared:  0.1126,	Adjusted R-squared:  0.07087 
# F-statistic:   2.7 on 7 and 149 DF,  p-value: 0.01158

Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  2.844e-01  3.667e-02   7.756 1.09e-12 ***
#   Age3        -3.679e-06  1.523e-05  -0.242    0.809    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.309 on 155 degrees of freedom
# Multiple R-squared:  0.0003764,	Adjusted R-squared:  -0.006073 
# F-statistic: 0.05837 on 1 and 155 DF,  p-value: 0.8094

FC.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept)  4.024e-01  1.317e-01   3.055  0.00266 **
# Age3        -4.643e-06  1.525e-05  -0.304  0.76122   
# Diagnosis    7.224e-02  5.075e-02   1.423  0.15667   
# Site        -6.390e-02  5.234e-02  -1.221  0.22401   
# FD           5.566e-01  7.091e-01   0.785  0.43373   
# dvarsme     -3.053e-01  9.907e-01  -0.308  0.75839   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.3078 on 151 degrees of freedom
# Multiple R-squared:  0.03374,	Adjusted R-squared:  0.001748 
# F-statistic: 1.055 on 5 and 151 DF,  p-value: 0.388



library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-1,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 12, label.y = 0.8,  size = 4.5)
plot.fd

png("Auditory_RegressionPlot_linearTerm_fc_byAgeGroup_n157_withNetworks_withCovariates.png", width = 6, height = 5, units = 'in', res = 800)
plot.fd
dev.off()



library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^3), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.4,1), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)  +  theme_classic(base_size = 20) + theme(text = element_text(size=20)) +
  theme(axis.text.x = element_text(size=25)) +   theme(axis.text.y = element_text(size=25)) 
#plot.fd = plot + stat_cor(method = "spearman", label.x = 13, label.y = 0.8,  size = 4.5)
plot

png("Auditory_RegressionPlot_CubicTerm_fc_byAgeGroup_n157_withNetworks_withCovariates.png", width = 6, height = 5, units = 'in', res = 800)
plot
dev.off()



# [1] "Auditory"              "Cingulo-Opercular"     "Default"               "Dorsal_Attention "     "Frontoparietal"                    
#  " "Somatomotor"           "Visual1"          "      
# --- Frontoparietal network
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.Frontoparietal, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

scatter.smooth(x=mean.bySubj$Age, y=mean.bySubj$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj$Age, mean.bySubj$MeanFC) 
0.03700695

# --- Linear term --- 
Age = mean.bySubj$Age
FC.reg <- lm(MeanFC ~ Age, data = mean.bySubj)
summary(FC.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) 0.007151   0.045826   0.156    0.876
# Age         0.001812   0.003931   0.461    0.645
# 
# Residual standard error: 0.1609 on 155 degrees of freedom
# Multiple R-squared:  0.00137,	Adjusted R-squared:  -0.005073 
# F-statistic: 0.2126 on 1 and 155 DF,  p-value: 0.6454

FC.reg.dvars <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.019692   0.079720   0.247    0.805
# Age          0.001923   0.003942   0.488    0.626
# Diagnosis    0.001071   0.026465   0.040    0.968
# Site        -0.007830   0.027306  -0.287    0.775
# FD           0.219219   0.370261   0.592    0.555
# dvarsme     -0.848322   0.516827  -1.641    0.103
# 
# Residual standard error: 0.1606 on 151 degrees of freedom
# Multiple R-squared:  0.03145,	Adjusted R-squared:  -0.0006194 
# F-statistic: 0.9807 on 5 and 151 DF,  p-value: 0.4316


# --- Quadratic term --- 
Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.184119   0.147255  -1.250    0.213
# Age          0.035830   0.025203   1.422    0.157
# Age2        -0.001394   0.001020  -1.366    0.174
# 
# Residual standard error: 0.1605 on 154 degrees of freedom
# Multiple R-squared:  0.01333,	Adjusted R-squared:  0.0005171 
# F-statistic:  1.04 on 2 and 154 DF,  p-value: 0.3558



FC.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.165645   0.161787  -1.024    0.308
# Age          0.034646   0.025185   1.376    0.171
# Age2        -0.001341   0.001019  -1.315    0.190
# Diagnosis    0.002623   0.026428   0.099    0.921
# Site        -0.007469   0.027242  -0.274    0.784
# FD           0.215060   0.369383   0.582    0.561
# dvarsme     -0.835599   0.515673  -1.620    0.107
# 
# Residual standard error: 0.1602 on 150 degrees of freedom
# Multiple R-squared:  0.0425,	Adjusted R-squared:  0.004198 
# F-statistic:  1.11 on 6 and 150 DF,  p-value: 0.3594

Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) 2.217e-02  2.516e-02   0.881    0.380
# Age2        3.874e-05  1.591e-04   0.243    0.808
# 
# Residual standard error: 0.161 on 155 degrees of freedom
# Multiple R-squared:  0.0003821,	Adjusted R-squared:  -0.006067 
# F-statistic: 0.05924 on 1 and 155 DF,  p-value: 0.808



FC.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  3.482e-02  7.050e-02   0.494    0.622
# Age2         4.418e-05  1.597e-04   0.277    0.782
# Diagnosis    1.214e-03  2.649e-02   0.046    0.964
# Site        -7.701e-03  2.732e-02  -0.282    0.778
# FD           2.260e-01  3.704e-01   0.610    0.543
# dvarsme     -8.417e-01  5.172e-01  -1.628    0.106
# 
# Residual standard error: 0.1607 on 151 degrees of freedom
# Multiple R-squared:  0.03042,	Adjusted R-squared:  -0.001688 
# F-statistic: 0.9474 on 5 and 151 DF,  p-value: 0.4522


# --- Cubic term ---
Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age+Age2+Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -1.0761979  0.4275965  -2.517   0.0129 *
#   Age          0.2747909  0.1105514   2.486   0.0140 *
#   Age2        -0.0214371  0.0090907  -2.358   0.0196 *
#   Age3         0.0005288  0.0002383   2.218   0.0280 *
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1585 on 153 degrees of freedom
# Multiple R-squared:  0.04408,	Adjusted R-squared:  0.02534 
# F-statistic: 2.352 on 3 and 153 DF,  p-value: 0.07449

# --- Best performing model 
FC.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -1.1499534  0.4302078  -2.673  0.00836 **
# Age          0.3012410  0.1110537   2.713  0.00746 **
# Age2        -0.0237196  0.0091424  -2.594  0.01042 * 
# Age3         0.0005907  0.0002399   2.463  0.01493 * 
# Diagnosis   -0.0010340  0.0260351  -0.040  0.96837   
# Site        -0.0114386  0.0268414  -0.426  0.67061   
# FD           0.3314120  0.3663597   0.905  0.36713   
# dvarsme     -0.8342010  0.5071819  -1.645  0.10212   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1576 on 149 degrees of freedom
# Multiple R-squared:  0.07995,	Adjusted R-squared:  0.03672 
# F-statistic:  1.85 on 7 and 149 DF,  p-value: 0.0819

Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) 2.586e-02  1.911e-02   1.353    0.178
# Age3        8.840e-07  7.938e-06   0.111    0.911
# 
# Residual standard error: 0.161 on 155 degrees of freedom
# Multiple R-squared:  8e-05,	Adjusted R-squared:  -0.006371 
# F-statistic: 0.0124 on 1 and 155 DF,  p-value: 0.9115

FC.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  3.837e-02  6.877e-02   0.558    0.578
# Age3         1.252e-06  7.963e-06   0.157    0.875
# Diagnosis    1.314e-03  2.650e-02   0.050    0.961
# Site        -7.629e-03  2.733e-02  -0.279    0.780
# FD           2.300e-01  3.702e-01   0.621    0.535
# dvarsme     -8.377e-01  5.173e-01  -1.619    0.107
# 
# Residual standard error: 0.1607 on 151 degrees of freedom
# Multiple R-squared:  0.03008,	Adjusted R-squared:  -0.002032 
# F-statistic: 0.9367 on 5 and 151 DF,  p-value: 0.459


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-1,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 12, label.y = 0.8,  size = 4.5)
plot.fd

png("Visual2_RegressionPlot_linearTerm_fc_byAgeGroup_n157_withNetworks_withCovariates.png", width = 6, height = 5, units = 'in', res = 800)
plot.fd
dev.off()



library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^3), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.4,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 12, label.y = 0.8,  size = 4.5)
plot.fd

png("Frontoparietal_RegressionPlot_CubicTerm_fc_byAgeGroup_n157_withNetworks_withCovariates.png", width = 6, height = 5, units = 'in', res = 800)
plot.fd
dev.off()




# [1] "Auditory"              "Cingulo-Opercular"     "Default"               "Dorsal_Attention "     "Frontoparietal"                    
#  " "Somatomotor"           "Visual1"          "      
# --- Cingulo-Opercular network
# --- No association with age (only FD effect)
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.CinguloOpercular, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

scatter.smooth(x=mean.bySubj$Age, y=mean.bySubj$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj$Age, mean.bySubj$MeanFC) 
-0.02885124

# --- Linear term --- 
Age = mean.bySubj$Age
FC.reg <- lm(MeanFC ~ Age, data = mean.bySubj)
summary(FC.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.070494   0.046860   1.504    0.135
# Age         -0.001444   0.004019  -0.359    0.720
# 
# Residual standard error: 0.1646 on 155 degrees of freedom
# Multiple R-squared:  0.0008324,	Adjusted R-squared:  -0.005614 
# F-statistic: 0.1291 on 1 and 155 DF,  p-value: 0.7198


FC.reg.dvars <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept)  0.1161715  0.0809021   1.436   0.1531  
# Age         -0.0003877  0.0040009  -0.097   0.9229  
# Diagnosis   -0.0370692  0.0268576  -1.380   0.1696  
# Site        -0.0167012  0.0277107  -0.603   0.5476  
# FD          -0.7633707  0.3757493  -2.032   0.0439 *
#  dvarsme     -0.6913380  0.5244878  -1.318   0.1895  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.163 on 151 degrees of freedom
# Multiple R-squared:  0.04556,	Adjusted R-squared:  0.01396 
# F-statistic: 1.442 on 5 and 151 DF,  p-value: 0.2125



# --- Quadratic term --- 
Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.161178   0.150210  -1.073    0.285
# Age          0.039759   0.025709   1.546    0.124
# Age2        -0.001688   0.001040  -1.622    0.107
# 
# Residual standard error: 0.1637 on 154 degrees of freedom
# Multiple R-squared:  0.01762,	Adjusted R-squared:  0.004866 
# F-statistic: 1.381 on 2 and 154 DF,  p-value: 0.2543


FC.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.108227   0.163784  -0.661   0.5098  
# Age          0.039232   0.025496   1.539   0.1260  
# Age2        -0.001624   0.001032  -1.573   0.1178  
# Diagnosis   -0.035190   0.026754  -1.315   0.1904  
# Site        -0.016265   0.027578  -0.590   0.5562  
# FD          -0.768406   0.373941  -2.055   0.0416 *
# dvarsme     -0.675933   0.522036  -1.295   0.1974  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1622 on 150 degrees of freedom
# Multiple R-squared:  0.06106,	Adjusted R-squared:  0.0235 
# F-statistic: 1.626 on 6 and 150 DF,  p-value: 0.1437


Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept)  6.773e-02  2.570e-02   2.636  0.00925 **
#   Age2        -9.857e-05  1.625e-04  -0.606  0.54510   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1645 on 155 degrees of freedom
# Multiple R-squared:  0.002367,	Adjusted R-squared:  -0.004069 
# F-statistic: 0.3678 on 1 and 155 DF,  p-value: 0.5451


FC.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept)  0.1187726  0.0714784   1.662   0.0987 .
# Age2        -0.0000551  0.0001619  -0.340   0.7341  
# Diagnosis   -0.0367859  0.0268547  -1.370   0.1728  
# Site        -0.0165273  0.0277018  -0.597   0.5517  
# FD          -0.7560669  0.3755444  -2.013   0.0459 *
# dvarsme     -0.6828639  0.5243758  -1.302   0.1948  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1629 on 151 degrees of freedom
# Multiple R-squared:  0.04623,	Adjusted R-squared:  0.01465 
# F-statistic: 1.464 on 5 and 151 DF,  p-value: 0.2049


# --- Cubic term ---
Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age+Age2+Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.1369468  0.4423964   0.310    0.757
# Age         -0.0401001  0.1143778  -0.351    0.726
# Age2         0.0050103  0.0094053   0.533    0.595
# Age3        -0.0001767  0.0002466  -0.717    0.475
# 
# Residual standard error: 0.164 on 153 degrees of freedom
# Multiple R-squared:  0.02091,	Adjusted R-squared:  0.001712 
# F-statistic: 1.089 on 3 and 153 DF,  p-value: 0.3556


FC.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept)  0.2495958  0.4431696   0.563   0.5741  
# Age         -0.0576819  0.1143997  -0.504   0.6149  
# Age2         0.0065115  0.0094179   0.691   0.4904  
# Age3        -0.0002147  0.0002471  -0.869   0.3862  
# Diagnosis   -0.0338603  0.0268195  -1.263   0.2087  
# Site        -0.0148218  0.0276501  -0.536   0.5927  
# FD          -0.8107025  0.3773978  -2.148   0.0333 *
# dvarsme     -0.6764416  0.5224630  -1.295   0.1974  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1623 on 149 degrees of freedom
# Multiple R-squared:  0.06579,	Adjusted R-squared:  0.0219 
# F-statistic: 1.499 on 7 and 149 DF,  p-value: 0.1717

Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  6.649e-02  1.949e-02   3.411 0.000826 ***
#   Age3        -6.823e-06  8.097e-06  -0.843 0.400680    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1643 on 155 degrees of freedom
# Multiple R-squared:  0.004561,	Adjusted R-squared:  -0.001861 
# F-statistic: 0.7102 on 1 and 155 DF,  p-value: 0.4007


FC.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept)  1.190e-01  6.966e-02   1.708   0.0896 .
# Age3        -4.705e-06  8.066e-06  -0.583   0.5606  
# Diagnosis   -3.641e-02  2.684e-02  -1.356   0.1770  
# Site        -1.632e-02  2.768e-02  -0.589   0.5565  
# FD          -7.505e-01  3.750e-01  -2.001   0.0472 *
# dvarsme     -6.744e-01  5.240e-01  -1.287   0.2001  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1628 on 151 degrees of freedom
# Multiple R-squared:  0.04765,	Adjusted R-squared:  0.01611 
# F-statistic: 1.511 on 5 and 151 DF,  p-value: 0.1896


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RegressionPlot_linearTerm_fc_byAgeGroup_n157_withNetworks_FINAL_ageNumeric_withCovariates.png", width = 6, height = 5, units = 'in', res = 800)
plot.fd
dev.off()



# [1] "Auditory"              "Cingulo-Opercular"     "Default"               "Dorsal_Attention "     "Frontoparietal"                    
#  " "Somatomotor"           "Visual1"          "      
# --- Default network
# --- No association with age (effect of FD)
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.Default, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

scatter.smooth(x=mean.bySubj$Age, y=mean.bySubj$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj$Age, mean.bySubj$MeanFC) 
-0.07306173

# --- Linear term --- 
Age = mean.bySubj$Age
FC.reg <- lm(MeanFC ~ Age, data = mean.bySubj)
summary(FC.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -0.098400   0.036355  -2.707  0.00756 **
#   Age         -0.002844   0.003118  -0.912  0.36316   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1277 on 155 degrees of freedom
# Multiple R-squared:  0.005338,	Adjusted R-squared:  -0.001079 
# F-statistic: 0.8318 on 1 and 155 DF,  p-value: 0.3632

FC.reg.dvars <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -1.618e-01  6.256e-02  -2.586  0.01064 * 
# Age         -2.185e-03  3.094e-03  -0.706  0.48103   
# Diagnosis   -4.955e-05  2.077e-02  -0.002  0.99810   
# Site         2.542e-02  2.143e-02   1.186  0.23732   
# FD          -7.665e-01  2.906e-01  -2.638  0.00921 **
# dvarsme     -5.933e-01  4.056e-01  -1.463  0.14561   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.126 on 151 degrees of freedom
# Multiple R-squared:  0.05607,	Adjusted R-squared:  0.02481 
# F-statistic: 1.794 on 5 and 151 DF,  p-value: 0.1174


# --- Quadratic term --- 
Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.2310189  0.1169891  -1.975   0.0501 .
# Age          0.0207422  0.0200230   1.036   0.3019  
# Age2        -0.0009663  0.0008103  -1.192   0.2349  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1275 on 154 degrees of freedom
# Multiple R-squared:  0.01444,	Adjusted R-squared:  0.001639 
# F-statistic: 1.128 on 2 and 154 DF,  p-value: 0.3263


FC.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)

Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -0.2967619  0.1270641  -2.336  0.02084 * 
# Age          0.0216431  0.0197797   1.094  0.27562   
# Age2        -0.0009765  0.0008007  -1.220  0.22451   
# Diagnosis    0.0010808  0.0207558   0.052  0.95854   
# Site         0.0256852  0.0213948   1.201  0.23183   
# FD          -0.7695153  0.2901045  -2.653  0.00885 **
# dvarsme     -0.5840021  0.4049973  -1.442  0.15139   
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1258 on 150 degrees of freedom
# Multiple R-squared:  0.06534,	Adjusted R-squared:  0.02795 
# F-statistic: 1.748 on 6 and 150 DF,  p-value: 0.1138


FC.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -0.1715347  0.0552397  -3.105  0.00227 **
# Age2        -0.0001112  0.0001251  -0.889  0.37555   
# Diagnosis    0.0002003  0.0207538   0.010  0.99231   
# Site         0.0255403  0.0214084   1.193  0.23474   
# FD          -0.7627086  0.2902272  -2.628  0.00948 **
# dvarsme     -0.5878255  0.4052467  -1.451  0.14898   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1259 on 151 degrees of freedom
# Multiple R-squared:  0.05788,	Adjusted R-squared:  0.02668 
# F-statistic: 1.855 on 5 and 151 DF,  p-value: 0.1055


# --- Cubic term ---
Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age+Age2+Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -3.649e-01  3.449e-01  -1.058    0.292
# Age          5.661e-02  8.918e-02   0.635    0.526
# Age2        -3.975e-03  7.333e-03  -0.542    0.589
# Age3         7.938e-05  1.923e-04   0.413    0.680
# 
# Residual standard error: 0.1279 on 153 degrees of freedom
# Multiple R-squared:  0.01554,	Adjusted R-squared:  -0.003768 
# F-statistic: 0.8048 on 3 and 153 DF,  p-value: 0.493


FC.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -3.169e-01  3.447e-01  -0.919  0.35942   
# Age          2.709e-02  8.898e-02   0.304  0.76121   
# Age2        -1.434e-03  7.325e-03  -0.196  0.84509   
# Age3         1.207e-05  1.922e-04   0.063  0.95002   
# Diagnosis    1.006e-03  2.086e-02   0.048  0.96159   
# Site         2.560e-02  2.151e-02   1.191  0.23570   
# FD          -7.671e-01  2.935e-01  -2.614  0.00988 **
#   dvarsme     -5.840e-01  4.063e-01  -1.437  0.15278   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1262 on 149 degrees of freedom
# Multiple R-squared:  0.06536,	Adjusted R-squared:  0.02145 
# F-statistic: 1.489 on 7 and 149 DF,  p-value: 0.1754

Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -1.167e-01  1.512e-02  -7.717 1.36e-12 ***
#   Age3        -7.601e-06  6.281e-06  -1.210    0.228    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1274 on 155 degrees of freedom
# Multiple R-squared:  0.009361,	Adjusted R-squared:  0.00297 
# F-statistic: 1.465 on 1 and 155 DF,  p-value: 0.228

FC.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -1.756e-01  5.383e-02  -3.262  0.00137 **
# Age3        -6.443e-06  6.233e-06  -1.034  0.30294   
# Diagnosis    4.709e-04  2.074e-02   0.023  0.98192   
# Site         2.568e-02  2.139e-02   1.200  0.23190   
# FD          -7.618e-01  2.898e-01  -2.629  0.00945 **
# dvarsme     -5.838e-01  4.049e-01  -1.442  0.15141   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1258 on 151 degrees of freedom
# Multiple R-squared:  0.0596,	Adjusted R-squared:  0.02846 
# F-statistic: 1.914 on 5 and 151 DF,  p-value: 0.09516

library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RegressionPlot_linearTerm_fc_byAgeGroup_n157_withNetworks_FINAL_ageNumeric_withCovariates.png", width = 6, height = 5, units = 'in', res = 800)
plot.fd
dev.off()


# [1] "Auditory"              "Cingulo-Opercular"     "Default"               "Dorsal_Attention "     "Frontoparietal"                    
#  " "Somatomotor"           "Visual1"          "      
# --- Dorsal_Attention network
# --- No association with age (Site effect)
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.Dorsal_Attention, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

scatter.smooth(x=mean.bySubj$Age, y=mean.bySubj$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj$Age, mean.bySubj$MeanFC) 
-0.1488003

# --- Linear term --- 
Age = mean.bySubj$Age
FC.reg <- lm(MeanFC ~ Age, data = mean.bySubj)
summary(FC.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.217437   0.061658  -3.526 0.000554 ***
#   Age         -0.009908   0.005289  -1.873 0.062895 .  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2165 on 155 degrees of freedom
# Multiple R-squared:  0.02214,	Adjusted R-squared:  0.01583 
# F-statistic:  3.51 on 1 and 155 DF,  p-value: 0.0629

FC.reg.dvars <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.435157   0.105396  -4.129 6.01e-05 ***
# Age         -0.009697   0.005212  -1.861  0.06476 .  
# Diagnosis   -0.032505   0.034989  -0.929  0.35437    
# Site         0.096640   0.036100   2.677  0.00825 ** 
# FD          -0.217854   0.489512  -0.445  0.65693    
# dvarsme     -0.923775   0.683283  -1.352  0.17841    
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2123 on 151 degrees of freedom
# Multiple R-squared:  0.08432,	Adjusted R-squared:  0.054 
# F-statistic: 2.781 on 5 and 151 DF,  p-value: 0.01965



# --- Quadratic term --- 
Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.001971   0.198488  -0.010    0.992
# Age         -0.048229   0.033972  -1.420    0.158
# Age2         0.001570   0.001375   1.142    0.255
# 
# Residual standard error: 0.2163 on 154 degrees of freedom
# Multiple R-squared:  0.03035,	Adjusted R-squared:  0.01776 
# F-statistic:  2.41 on 2 and 154 DF,  p-value: 0.09317


FC.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -0.206787   0.214057  -0.966  0.33558   
# Age         -0.050019   0.033322  -1.501  0.13543   
# Age2         0.001652   0.001349   1.225  0.22246   
# Diagnosis   -0.034418   0.034966  -0.984  0.32655   
# Site         0.096196   0.036042   2.669  0.00845 **
# FD          -0.212730   0.488720  -0.435  0.66399   
# dvarsme     -0.939453   0.682272  -1.377  0.17058   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.212 on 150 degrees of freedom
# Multiple R-squared:  0.09339,	Adjusted R-squared:  0.05713 
# F-statistic: 2.575 on 6 and 150 DF,  p-value: 0.02104

Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.2796422  0.0339151  -8.245 6.56e-14 ***
#   Age2        -0.0003581  0.0002145  -1.669   0.0971 .  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.217 on 155 degrees of freedom
# Multiple R-squared:  0.01766,	Adjusted R-squared:  0.01132 
# F-statistic: 2.787 on 1 and 155 DF,  p-value: 0.09706


FC.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.4961965  0.0933831  -5.314 3.79e-07 ***
# Age2        -0.0003474  0.0002115  -1.643  0.10254    
# Diagnosis   -0.0323826  0.0350844  -0.923  0.35748    
# Site         0.0965308  0.0361911   2.667  0.00848 ** 
# FD          -0.2284608  0.4906310  -0.466  0.64214    
# dvarsme     -0.9306166  0.6850723  -1.358  0.17636    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2128 on 151 degrees of freedom
# Multiple R-squared:  0.07978,	Adjusted R-squared:  0.0493 
# F-statistic: 2.618 on 5 and 151 DF,  p-value: 0.0266


# --- Cubic term ---
Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age+Age2+Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.3345393  0.5848498   0.572    0.568
# Age         -0.1383698  0.1512079  -0.915    0.362
# Age2         0.0091307  0.0124339   0.734    0.464
# Age3        -0.0001995  0.0003260  -0.612    0.542
# 
# Residual standard error: 0.2168 on 153 degrees of freedom
# Multiple R-squared:  0.03272,	Adjusted R-squared:  0.01375 
# F-statistic: 1.725 on 3 and 153 DF,  p-value: 0.1642

FC.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept)  0.1646778  0.5797395   0.284  0.77676   
# Age         -0.1506279  0.1496538  -1.007  0.31580   
# Age2         0.0100978  0.0123201   0.820  0.41374   
# Age3        -0.0002229  0.0003232  -0.690  0.49148   
# Diagnosis   -0.0330374  0.0350844  -0.942  0.34789   
# Site         0.0976941  0.0361709   2.701  0.00772 **
# FD          -0.2566393  0.4936991  -0.520  0.60395   
# dvarsme     -0.9399802  0.6834683  -1.375  0.17110   
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2123 on 149 degrees of freedom
# Multiple R-squared:  0.09628,	Adjusted R-squared:  0.05382 
# F-statistic: 2.268 on 7 and 149 DF,  p-value: 0.03195

Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -3.003e-01  2.581e-02 -11.635   <2e-16 ***
#   Age3        -1.574e-05  1.072e-05  -1.468    0.144    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2175 on 155 degrees of freedom
# Multiple R-squared:  0.01371,	Adjusted R-squared:  0.007348 
# F-statistic: 2.155 on 1 and 155 DF,  p-value: 0.1441

FC.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -5.163e-01  9.127e-02  -5.656 7.52e-08 ***
# Age3        -1.513e-05  1.057e-05  -1.432  0.15429    
# Diagnosis   -3.233e-02  3.517e-02  -0.919  0.35942    
# Site         9.647e-02  3.627e-02   2.660  0.00866 ** 
# FD          -2.424e-01  4.914e-01  -0.493  0.62244    
# dvarsme     -9.395e-01  6.865e-01  -1.368  0.17322    
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2133 on 151 degrees of freedom
# Multiple R-squared:  0.07588,	Adjusted R-squared:  0.04528 
# F-statistic:  2.48 on 5 and 151 DF,  p-value: 0.03434

library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RegressionPlot_linearTerm_fc_byAgeGroup_n157_withNetworks_FINAL_ageNumeric_withCovariates.png", width = 6, height = 5, units = 'in', res = 800)
plot.fd
dev.off()




# [1] "Auditory"              "Cingulo-Opercular"     "Default"               "Dorsal_Attention "     "Frontoparietal"                    
#  " "Somatomotor"           "Visual1"          "      
# --- Somatomotor network
# --- No effect of age (only Site)
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.Somatomotor, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

scatter.smooth(x=mean.bySubj$Age, y=mean.bySubj$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj$Age, mean.bySubj$MeanFC) 
-0.0713273

# --- Linear term --- 
Age = mean.bySubj$Age
FC.reg <- lm(MeanFC ~ Age, data = mean.bySubj)
summary(FC.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  0.188151   0.055241   3.406  0.00084 ***
#   Age         -0.004218   0.004738  -0.890  0.37469    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.194 on 155 degrees of freedom
# Multiple R-squared:  0.005088,	Adjusted R-squared:  -0.001331 
# F-statistic: 0.7926 on 1 and 155 DF,  p-value: 0.3747

FC.reg.dvars <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  0.357020   0.095233   3.749 0.000252 ***
# Age         -0.003906   0.004710  -0.829 0.408163    
# Diagnosis    0.026327   0.031615   0.833 0.406314    
# Site        -0.077992   0.032619  -2.391 0.018035 *  
# FD          -0.061033   0.442309  -0.138 0.890434    
# dvarsme     -0.266694   0.617395  -0.432 0.666381    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1918 on 151 degrees of freedom
# Multiple R-squared:  0.0524,	Adjusted R-squared:  0.02102 
# F-statistic:  1.67 on 5 and 151 DF,  p-value: 0.1452


# --- Quadratic term --- 
Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.2721878  0.1784411   1.525    0.129
# Age         -0.0191645  0.0305406  -0.628    0.531
# Age2         0.0006123  0.0012360   0.495    0.621
# 
# Residual standard error: 0.1945 on 154 degrees of freedom
# Multiple R-squared:  0.006671,	Adjusted R-squared:  -0.00623 
# F-statistic: 0.5171 on 2 and 154 DF,  p-value: 0.5973


FC.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept)  0.4392782  0.1942275   2.262   0.0252 *
# Age         -0.0184301  0.0302349  -0.610   0.5431  
# Age2         0.0005952  0.0012239   0.486   0.6274  
# Diagnosis    0.0256378  0.0317269   0.808   0.4203  
# Site        -0.0781521  0.0327037  -2.390   0.0181 *
# FD          -0.0591877  0.4434476  -0.133   0.8940  
# dvarsme     -0.2723414  0.6190703  -0.440   0.6606  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1923 on 150 degrees of freedom
# Multiple R-squared:  0.05389,	Adjusted R-squared:  0.01605 
# F-statistic: 1.424 on 6 and 150 DF,  p-value: 0.209


Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  0.1618505  0.0303308   5.336 3.31e-07 ***
#   Age2        -0.0001538  0.0001919  -0.802    0.424    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1941 on 155 degrees of freedom
# Multiple R-squared:  0.004131,	Adjusted R-squared:  -0.002294 
# F-statistic: 0.6429 on 1 and 155 DF,  p-value: 0.4239



FC.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  0.3326414  0.0842074   3.950 0.000119 ***
# Age2        -0.0001417  0.0001907  -0.743 0.458761    
# Diagnosis    0.0263876  0.0316370   0.834 0.405558    
# Site        -0.0780288  0.0326350  -2.391 0.018036 *  
# FD          -0.0649840  0.4424221  -0.147 0.883421    
# dvarsme     -0.2690857  0.6177577  -0.436 0.663760    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1919 on 151 degrees of freedom
# Multiple R-squared:  0.05155,	Adjusted R-squared:  0.02014 
# F-statistic: 1.641 on 5 and 151 DF,  p-value: 0.1524


# --- Cubic term ---
Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age+Age2+Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.4311592  0.5229394  -0.824    0.411
# Age          0.1692411  0.1352015   1.252    0.213
# Age2        -0.0151906  0.0111177  -1.366    0.174
# Age3         0.0004169  0.0002915   1.430    0.155
# 
# Residual standard error: 0.1938 on 153 degrees of freedom
# Multiple R-squared:  0.01978,	Adjusted R-squared:  0.0005559 
# F-statistic: 1.029 on 3 and 153 DF,  p-value: 0.3816


FC.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.3139905  0.5226711  -0.601   0.5489  
# Age          0.1855886  0.1349222   1.376   0.1710  
# Age2        -0.0165306  0.0111074  -1.488   0.1388  
# Age3         0.0004520  0.0002914   1.551   0.1230  
# Diagnosis    0.0228390  0.0316308   0.722   0.4714  
# Site        -0.0811898  0.0326103  -2.490   0.0139 *
# FD           0.0298535  0.4451003   0.067   0.9466  
# dvarsme     -0.2712716  0.6161891  -0.440   0.6604  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1914 on 149 degrees of freedom
# Multiple R-squared:  0.06893,	Adjusted R-squared:  0.02519 
# F-statistic: 1.576 on 7 and 149 DF,  p-value: 0.1468

Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  1.521e-01  2.305e-02   6.601 6.14e-10 ***
#   Age3        -6.288e-06  9.574e-06  -0.657    0.512    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1942 on 155 degrees of freedom
# Multiple R-squared:  0.002776,	Adjusted R-squared:  -0.003658 
# F-statistic: 0.4314 on 1 and 155 DF,  p-value: 0.5123

FC.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  3.237e-01  8.218e-02   3.939 0.000125 ***
# Age3        -5.683e-06  9.516e-06  -0.597 0.551268    
# Diagnosis    2.633e-02  3.167e-02   0.832 0.406995    
# Site        -7.810e-02  3.266e-02  -2.391 0.018016 *  
# FD          -7.233e-02  4.424e-01  -0.163 0.870352    
# dvarsme     -2.748e-01  6.182e-01  -0.445 0.657312    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.192 on 151 degrees of freedom
# Multiple R-squared:  0.05032,	Adjusted R-squared:  0.01888 
# F-statistic:   1.6 on 5 and 151 DF,  p-value: 0.1633

library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RegressionPlot_linearTerm_fc_byAgeGroup_n157_withNetworks_FINAL_ageNumeric_withCovariates.png", width = 6, height = 5, units = 'in', res = 800)
plot.fd
dev.off()


# [1] "Auditory"              "Cingulo-Opercular"     "Default"               "Dorsal_Attention "     "Frontoparietal"                    
#  " "Somatomotor"           "Visual1"          "      
# --- Visual1 network
# -- no age effect (only Site)
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.Visual1, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

scatter.smooth(x=mean.bySubj$Age, y=mean.bySubj$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj$Age, mean.bySubj$MeanFC) 
-0.07470135

# --- Linear term --- 
Age = mean.bySubj$Age
FC.reg <- lm(MeanFC ~ Age, data = mean.bySubj)
summary(FC.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.221873   0.051183  -4.335 2.61e-05 ***
#   Age         -0.004094   0.004390  -0.933    0.352    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1798 on 155 degrees of freedom
# Multiple R-squared:  0.00558,	Adjusted R-squared:  -0.0008353 
# F-statistic: 0.8698 on 1 and 155 DF,  p-value: 0.3525


FC.reg.dvars <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.346468   0.088533  -3.913 0.000137 ***
# Age         -0.004117   0.004378  -0.940 0.348546    
# Diagnosis   -0.038367   0.029391  -1.305 0.193742    
# Site         0.059739   0.030324   1.970 0.050667 .  
# FD          -0.026881   0.411192  -0.065 0.947963    
# dvarsme     -0.010225   0.573960  -0.018 0.985810    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1783 on 151 degrees of freedom
# Multiple R-squared:  0.04649,	Adjusted R-squared:  0.01492 
# F-statistic: 1.472 on 5 and 151 DF,  p-value: 0.2021


# --- Quadratic term --- 
Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.2458475  0.1654509  -1.486    0.139
# Age          0.0001694  0.0283173   0.006    0.995
# Age2        -0.0001747  0.0011460  -0.152    0.879
# 
# Residual standard error: 0.1803 on 154 degrees of freedom
# Multiple R-squared:  0.00573,	Adjusted R-squared:  -0.007182 
# F-statistic: 0.4438 on 2 and 154 DF,  p-value: 0.6424


FC.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.3632391  0.1806987  -2.010   0.0462 *
# Age         -0.0011560  0.0281289  -0.041   0.9673  
# Age2        -0.0001213  0.0011386  -0.107   0.9153  
# Diagnosis   -0.0382264  0.0295170  -1.295   0.1973  
# Site         0.0597719  0.0304257   1.965   0.0513 .
# FD          -0.0272575  0.4125594  -0.066   0.9474  
# dvarsme     -0.0090740  0.5759492  -0.016   0.9875  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1789 on 150 degrees of freedom
# Multiple R-squared:  0.04656,	Adjusted R-squared:  0.008426 
# F-statistic: 1.221 on 6 and 150 DF,  p-value: 0.2986

Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.2448720  0.0280869  -8.718 4.09e-15 ***
# Age2        -0.0001679  0.0001777  -0.945    0.346    
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1797 on 155 degrees of freedom
# Multiple R-squared:  0.00573,	Adjusted R-squared:  -0.0006846 
# F-statistic: 0.8933 on 1 and 155 DF,  p-value: 0.3461



FC.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.3699276  0.0782456  -4.728 5.16e-06 ***
# Age2        -0.0001676  0.0001772  -0.946   0.3459    
# Diagnosis   -0.0381794  0.0293972  -1.299   0.1960    
# Site         0.0597796  0.0303244   1.971   0.0505 .  
# FD          -0.0276210  0.4110988  -0.067   0.9465    
# dvarsme     -0.0088698  0.5740208  -0.015   0.9877    
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1783 on 151 degrees of freedom
# Multiple R-squared:  0.04655,	Adjusted R-squared:  0.01498 
# F-statistic: 1.475 on 5 and 151 DF,  p-value: 0.2014


# --- Cubic term ---
Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age+Age2+Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.3716374  0.4852056   0.766    0.445
# Age         -0.1652363  0.1254458  -1.317    0.190
# Age2         0.0136991  0.0103155   1.328    0.186
# Age3        -0.0003660  0.0002705  -1.353    0.178
# 
# Residual standard error: 0.1798 on 153 degrees of freedom
# Multiple R-squared:  0.01749,	Adjusted R-squared:  -0.001774 
# F-statistic: 0.9079 on 3 and 153 DF,  p-value: 0.4388

FC.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# oefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept)  0.2813783  0.4868686   0.578   0.5642  
# Age         -0.1757471  0.1256801  -1.398   0.1641  
# Age2         0.0145342  0.0103465   1.405   0.1622  
# Age3        -0.0003868  0.0002715  -1.425   0.1562  
# Diagnosis   -0.0358314  0.0294641  -1.216   0.2259  
# Site         0.0623715  0.0303766   2.053   0.0418 *
# FD          -0.1034554  0.4146113  -0.250   0.8033  
# dvarsme     -0.0099895  0.5739807  -0.017   0.9861  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1783 on 149 degrees of freedom
# Multiple R-squared:  0.05938,	Adjusted R-squared:  0.01519 
# F-statistic: 1.344 on 7 and 149 DF,  p-value: 0.2336

Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -2.522e-01  2.133e-02 -11.827   <2e-16 ***
#   Age3        -8.685e-06  8.858e-06  -0.981    0.328    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1797 on 155 degrees of freedom
# Multiple R-squared:  0.006164,	Adjusted R-squared:  -0.0002475 
# F-statistic: 0.9614 on 1 and 155 DF,  p-value: 0.3284

FC.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -3.776e-01  7.630e-02  -4.950 1.97e-06 ***
# Age3        -8.624e-06  8.835e-06  -0.976   0.3306    
# Diagnosis   -3.794e-02  2.940e-02  -1.291   0.1988    
# Site         5.988e-02  3.032e-02   1.975   0.0501 .  
# FD          -2.988e-02  4.108e-01  -0.073   0.9421    
# dvarsme     -7.452e-03  5.739e-01  -0.013   0.9897    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1783 on 151 degrees of freedom
# Multiple R-squared:  0.04692,	Adjusted R-squared:  0.01536 
# F-statistic: 1.487 on 5 and 151 DF,  p-value: 0.1974

library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RegressionPlot_linearTerm_fc_byAgeGroup_n157_withNetworks_FINAL_ageNumeric_withCovariates.png", width = 6, height = 5, units = 'in', res = 800)
plot.fd
dev.off()






#---------------------------------------------------------------
#----- Framewise Displacement Value = 0.20 & and 0.5 pmask ------
#---------------------------------------------------------------
# ---- Create datasets by network -----
setwd("/Users/ss2569/Desktop/bolds1-6_FD020")
FCmean.byAge <- read.csv("fc_byAgeGroup_FD020_Mask050_n126_withNetworks_withCovariates.csv", header=TRUE)
head(FCmean.byAge)


FCmean.Difference = data.frame(Network = FCmean.byAge$Network, Parcel = FCmean.byAge$Parcel, Subject = FCmean.byAge$Subject, 
                               FCDifference = FCmean.byAge$FCDifference, Age = FCmean.byAge$age.Numeric, Diagnosis = FCmean.byAge$Diagnosis, 
                               Site = FCmean.byAge$Site, FD = FCmean.byAge$FD, dvarsme = FCmean.byAge$dvarsme)
levels(FCmean.Difference$Network)
# [1] "Auditory"           "Cingulo-Opercular " "Default"            "Dorsal_Attention"   "Frontoparietal"     "Language"           "PMM"                "Somatomotor"       
# [9] "Visual1"            "Visual2"           
str(FCmean.Difference)
head(FCmean.Difference)

FCmean.Language = FCmean.Difference[ which(FCmean.Difference$Network=="Language"),]
head(FCmean.Language)

FCmean.Posterior_Multimodal  = FCmean.Difference[ which(FCmean.Difference$Network=="PMM"),]
head(FCmean.Posterior_Multimodal)


# --- Language network
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.Language, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

scatter.smooth(x=mean.bySubj$Age, y=mean.bySubj$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj$Age, mean.bySubj$MeanFC) 
0.04430246

# --- Linear term --- 
FC.reg <- lm(MeanFC ~ Age, data = mean.bySubj)
summary(FC.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) 0.269220   0.080837   3.330  0.00114 **
#   Age         0.003299   0.006681   0.494  0.62231   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2448 on 124 degrees of freedom
# Multiple R-squared:  0.001963,	Adjusted R-squared:  -0.006086 
# F-statistic: 0.2439 on 1 and 124 DF,  p-value: 0.6223

FC.reg.dvars <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept)  0.301134   0.149595   2.013   0.0464 *
# Age          0.004003   0.006746   0.593   0.5541  
# Diagnosis    0.027849   0.044787   0.622   0.5352  
# Site        -0.032262   0.046165  -0.699   0.4860  
# FD          -0.791989   1.855937  -0.427   0.6703  
# dvarsme      1.346421   1.324608   1.016   0.3115  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2461 on 120 degrees of freedom
# Multiple R-squared:  0.02397,	Adjusted R-squared:  -0.0167 
# F-statistic: 0.5893 on 5 and 120 DF,  p-value: 0.7081



# --- Quadratic term --- 
Age = mean.bySubj$Age
Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.158521   0.259950   0.610    0.543
# Age          0.022462   0.043277   0.519    0.605
# Age2        -0.000769   0.001716  -0.448    0.655
# 
# Residual standard error: 0.2456 on 123 degrees of freedom
# Multiple R-squared:  0.00359,	Adjusted R-squared:  -0.01261 
# F-statistic: 0.2216 on 2 and 123 DF,  p-value: 0.8016


FC.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.1827414  0.2989027   0.611    0.542
# Age          0.0240168  0.0442171   0.543    0.588
# Age2        -0.0008017  0.0017504  -0.458    0.648
# Diagnosis    0.0264583  0.0450381   0.587    0.558
# Site        -0.0302192  0.0465320  -0.649    0.517
# FD          -0.9111316  1.8801601  -0.485    0.629
# dvarsme      1.3265764  1.3296969   0.998    0.320
# 
# Residual standard error: 0.2469 on 119 degrees of freedom
# Multiple R-squared:  0.02568,	Adjusted R-squared:  -0.02344 
# F-statistic: 0.5228 on 6 and 119 DF,  p-value: 0.7901


Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) 0.2914425  0.0444987   6.549 1.38e-09 ***
#   Age2        0.0001108  0.0002649   0.418    0.677    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2448 on 124 degrees of freedom
# Multiple R-squared:  0.001408,	Adjusted R-squared:  -0.006645 
# F-statistic: 0.1748 on 1 and 124 DF,  p-value: 0.6766

FC.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)  
# (Intercept)  0.3283412  0.1318437   2.490   0.0141 *
#  Age2         0.0001378  0.0002672   0.516   0.6069  
# Diagnosis    0.0279797  0.0448186   0.624   0.5336  
# Site        -0.0326759  0.0461754  -0.708   0.4805  
# FD          -0.7594838  1.8538450  -0.410   0.6828  
# dvarsme      1.3485826  1.3251697   1.018   0.3109  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2461 on 120 degrees of freedom
# Multiple R-squared:  0.02327,	Adjusted R-squared:  -0.01743 
# F-statistic: 0.5718 on 5 and 120 DF,  p-value: 0.7215

# --- Cubic term ---
Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age+Age2+Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.5016607  0.7446774  -0.674    0.502
# Age          0.1966895  0.1891735   1.040    0.301
# Age2        -0.0151857  0.0153344  -0.990    0.324
# Age3         0.0003758  0.0003973   0.946    0.346
# 
# Residual standard error: 0.2457 on 122 degrees of freedom
# Multiple R-squared:  0.01085,	Adjusted R-squared:  -0.01348 
# F-statistic: 0.446 on 3 and 122 DF,  p-value: 0.7206

FC.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.4336976  0.7667877  -0.566    0.573
# Age          0.1862502  0.1910040   0.975    0.331
# Age2        -0.0142412  0.0154916  -0.919    0.360
# Age3         0.0003507  0.0004017   0.873    0.384
# Diagnosis    0.0287733  0.0451610   0.637    0.525
# Site        -0.0308847  0.0465847  -0.663    0.509
# FD          -0.8921235  1.8821660  -0.474    0.636
# dvarsme      1.2466351  1.3341717   0.934    0.352
# 
# Residual standard error: 0.2471 on 118 degrees of freedom
# Multiple R-squared:  0.03194,	Adjusted R-squared:  -0.02549 
# F-statistic: 0.5562 on 7 and 118 DF,  p-value: 0.79



Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) 2.981e-01  3.362e-02   8.867 6.81e-15 ***
#   Age3        4.832e-06  1.298e-05   0.372     0.71    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2449 on 124 degrees of freedom
# Multiple R-squared:  0.001116,	Adjusted R-squared:  -0.006939 
# F-statistic: 0.1386 on 1 and 124 DF,  p-value: 0.7103


FC.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept)  3.370e-01  1.281e-01   2.631  0.00963 **
#   Age3         6.076e-06  1.308e-05   0.464  0.64314   
# Diagnosis    2.810e-02  4.485e-02   0.627  0.53214   
# Site        -3.298e-02  4.619e-02  -0.714  0.47662   
# FD          -7.357e-01  1.852e+00  -0.397  0.69198   
# dvarsme      1.349e+00  1.325e+00   1.017  0.31100   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2462 on 120 degrees of freedom
# Multiple R-squared:  0.02286,	Adjusted R-squared:  -0.01785 
# F-statistic: 0.5615 on 5 and 120 DF,  p-value: 0.7293




library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RegressionPlot_linearTerm_fc_byAgeGroup_n157_withNetworks_FINAL_ageNumeric_withCovariates.png", width = 6, height = 5, units = 'in', res = 800)
plot.fd
dev.off()


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^2), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()



# --- Posterior Multimodal network
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj.PMM <- ddply(FCmean.Posterior_Multimodal, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                         "MeanFC" = mean(FCDifference))
head(mean.bySubj.PMM, 44)
head(mean.bySubj.PMM)

scatter.smooth(x=mean.bySubj.PMM$Age, y=mean.bySubj.PMM$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj.PMM$Age, mean.bySubj.PMM$MeanFC) 
-0.1142652

# --- Linear term
attach(mean.bySubj.PMM)
FC.PMM.reg <- lm(MeanFC ~ Age, data = mean.bySubj.PMM)
summary(FC.PMM.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.017153   0.070148   0.245    0.807
# Age         -0.007425   0.005797  -1.281    0.203
# 
# Residual standard error: 0.2124 on 124 degrees of freedom
# Multiple R-squared:  0.01306,	Adjusted R-squared:  0.005097 
# F-statistic:  1.64 on 1 and 124 DF,  p-value: 0.2027

FC.PMM.reg.cov <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg.cov)

# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.063298   0.129008  -0.491   0.6246  
# Age         -0.006563   0.005818  -1.128   0.2616  
# Diagnosis    0.023374   0.038624   0.605   0.5462  
# Site         0.013227   0.039812   0.332   0.7403  
# FD          -3.093657   1.600537  -1.933   0.0556 .
# dvarsme     -1.312999   1.142325  -1.149   0.2527  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2122 on 120 degrees of freedom
# Multiple R-squared:  0.04674,	Adjusted R-squared:  0.007023 
# F-statistic: 1.177 on 5 and 120 DF,  p-value: 0.3246


# --- Quadratic term
Age2 <- Age^2
FC.PMM.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj.PMM)
summary(FC.PMM.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  2.652e-02  2.258e-01   0.117    0.907
# Age         -9.046e-03  3.758e-02  -0.241    0.810
# Age2         6.506e-05  1.490e-03   0.044    0.965
# 
# Residual standard error: 0.2133 on 123 degrees of freedom
# Multiple R-squared:  0.01307,	Adjusted R-squared:  -0.002976 
# F-statistic: 0.8146 on 2 and 123 DF,  p-value: 0.4452


FC.PMM.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.1039198  0.2579611  -0.403   0.6878  
# Age          0.0003041  0.0381605   0.008   0.9937  
# Age2        -0.0002751  0.0015106  -0.182   0.8558  
# Diagnosis    0.0228964  0.0388691   0.589   0.5569  
# Site         0.0139278  0.0401584   0.347   0.7293  
# FD          -3.1345361  1.6226291  -1.932   0.0558 .
# dvarsme     -1.3198075  1.1475644  -1.150   0.2524  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2131 on 119 degrees of freedom
# Multiple R-squared:  0.04701,	Adjusted R-squared:  -0.001042 
# F-statistic: 0.9783 on 6 and 119 DF,  p-value: 0.4431


FC.PMM.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj.PMM)
summary(FC.PMM.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.0270132  0.0386125  -0.700    0.485
# Age2        -0.0002892  0.0002299  -1.258    0.211
# 
# Residual standard error: 0.2125 on 124 degrees of freedom
# Multiple R-squared:  0.01261,	Adjusted R-squared:  0.004644 
# F-statistic: 1.583 on 1 and 124 DF,  p-value: 0.2107



FC.PMM.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.1020764  0.1136439  -0.898   0.3709  
# Age2        -0.0002632  0.0002303  -1.143   0.2554  
# Diagnosis    0.0229156  0.0386318   0.593   0.5542  
# Site         0.0138967  0.0398013   0.349   0.7276  
# FD          -3.1326161  1.5979393  -1.960   0.0523 .
# dvarsme     -1.3195289  1.1422426  -1.155   0.2503  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2122 on 120 degrees of freedom
# Multiple R-squared:  0.04701,	Adjusted R-squared:  0.007299 
# F-statistic: 1.184 on 5 and 120 DF,  p-value: 0.3212


Age3 <- Age^3
FC.PMM.reg3 <- lm(MeanFC ~ Age + Age2 + Age3, data = mean.bySubj.PMM)
summary(FC.PMM.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.6381516  0.6459113  -0.988    0.325
# Age          0.1663653  0.1640836   1.014    0.313
# Age2        -0.0144497  0.0133006  -1.086    0.279
# Age3         0.0003784  0.0003446   1.098    0.274
# 
# Residual standard error: 0.2131 on 122 degrees of freedom
# Multiple R-squared:  0.02273,	Adjusted R-squared:  -0.001299 
# F-statistic: 0.946 on 3 and 122 DF,  p-value: 0.4207

FC.PMM.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg3.cov)
# Coefficients:
#             Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.8022637  0.6602109  -1.215   0.2267  
# Age          0.1840930  0.1644561   1.119   0.2652  
# Age2        -0.0155002  0.0133384  -1.162   0.2475  
# Age3         0.0003973  0.0003458   1.149   0.2530  
# Diagnosis    0.0255189  0.0388840   0.656   0.5129  
# Site         0.0131739  0.0401099   0.328   0.7432  
# FD          -3.1130024  1.6205615  -1.921   0.0572 .
# dvarsme     -1.4103704  1.1487336  -1.228   0.2220  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2128 on 118 degrees of freedom
# Multiple R-squared:  0.05755,	Adjusted R-squared:  0.001641 
# F-statistic: 1.029 on 7 and 118 DF,  p-value: 0.4144

FC.PMM.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj.PMM)
summary(FC.PMM.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -4.327e-02  2.920e-02  -1.482    0.141
# Age3        -1.324e-05  1.127e-05  -1.175    0.242
# 
# Residual standard error: 0.2126 on 124 degrees of freedom
# Multiple R-squared:  0.011,	Adjusted R-squared:  0.003027 
# F-statistic:  1.38 on 1 and 124 DF,  p-value: 0.2424

FC.PMM.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -1.171e-01  1.104e-01  -1.060   0.2911  
# Age3        -1.234e-05  1.128e-05  -1.094   0.2760  
# Diagnosis    2.256e-02  3.867e-02   0.583   0.5607  
# Site         1.451e-02  3.982e-02   0.364   0.7163  
# FD          -3.175e+00  1.597e+00  -1.988   0.0491 *
# dvarsme     -1.321e+00  1.143e+00  -1.156   0.2501  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.2123 on 120 degrees of freedom
# Multiple R-squared:  0.04615,	Adjusted R-squared:  0.006411 
# F-statistic: 1.161 on 5 and 120 DF,  p-value: 0.3323



library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.PMM, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.PMM, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^2), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()

library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.PMM, aes(x=Age, y=FD)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^3), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()




#---------------------------------------------------------------
#----- Framewise Displacement Value = 0.20 & and 0.2 pmask ------
#---------------------------------------------------------------
# ---- Create datasets by network -----
setwd("/Users/ss2569/Desktop/bolds1-6_FD020")
FCmean.byAge <- read.csv("fc_byAgeGroup_FD020_Mask020_n126_withNetworks_withCovariates.csv", header=TRUE)
head(FCmean.byAge)


FCmean.Difference = data.frame(Network = FCmean.byAge$Network, Parcel = FCmean.byAge$Parcel, Subject = FCmean.byAge$Subject, 
                               FCDifference = FCmean.byAge$FCDifference, Age = FCmean.byAge$age.Numeric, Diagnosis = FCmean.byAge$Diagnosis, 
                               Site = FCmean.byAge$Site, FD = FCmean.byAge$FD, dvarsme = FCmean.byAge$dvarsme)
levels(FCmean.Difference$Network)
#"Frontoparietal" "Language"       "PMM"            "Visual1"        "Visual2"        
str(FCmean.Difference)
head(FCmean.Difference)

FCmean.Language = FCmean.Difference[ which(FCmean.Difference$Network=="Language"),]
head(FCmean.Language)

FCmean.Posterior_Multimodal  = FCmean.Difference[ which(FCmean.Difference$Network=="PMM"),]
head(FCmean.Posterior_Multimodal)

FCmean.V1  = FCmean.Difference[ which(FCmean.Difference$Network=="Visual1"),]
head(FCmean.V1)

FCmean.V2  = FCmean.Difference[ which(FCmean.Difference$Network=="Visual2"),]
head(FCmean.V2)



# --- Language network
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.Language, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

scatter.smooth(x=mean.bySubj$Age, y=mean.bySubj$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj$Age, mean.bySubj$MeanFC) 
0.06896535

# --- Linear term --- 
FC.reg <- lm(MeanFC ~ Age, data = mean.bySubj)
summary(FC.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.31238    0.22362  -1.397    0.165
# Age          0.01423    0.01848   0.770    0.443
# 
# Residual standard error: 0.6771 on 124 degrees of freedom
# Multiple R-squared:  0.004756,	Adjusted R-squared:  -0.00327 
# F-statistic: 0.5926 on 1 and 124 DF,  p-value: 0.4429


FC.reg.dvars <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg.dvars)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.32215    0.41544  -0.775    0.440
# Age          0.01564    0.01874   0.835    0.406
# Diagnosis   -0.09380    0.12438  -0.754    0.452
# Site         0.06338    0.12820   0.494    0.622
# FD          -4.44193    5.15413  -0.862    0.391
# dvarsme      0.60313    3.67857   0.164    0.870
# 
# Residual standard error: 0.6833 on 120 degrees of freedom
# Multiple R-squared:  0.01908,	Adjusted R-squared:  -0.02179 
# F-statistic: 0.4668 on 5 and 120 DF,  p-value: 0.8003


# --- Quadratic term --- 
Age = mean.bySubj$Age
Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.921163   0.717364  -1.284    0.202
# Age          0.119614   0.119427   1.002    0.319
# Age2        -0.004229   0.004734  -0.893    0.373
# 
# Residual standard error: 0.6777 on 123 degrees of freedom
# Multiple R-squared:  0.01117,	Adjusted R-squared:  -0.004908 
# F-statistic: 0.6947 on 2 and 123 DF,  p-value: 0.5012


FC.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -1.115860   0.826544  -1.350    0.180
# Age          0.149810   0.122272   1.225    0.223
# Age2        -0.005375   0.004840  -1.110    0.269
# Diagnosis   -0.103123   0.124542  -0.828    0.409
# Site         0.077077   0.128673   0.599    0.550
# FD          -5.240668   5.199135  -1.008    0.316
# dvarsme      0.470095   3.676960   0.128    0.898
# 
# Residual standard error: 0.6827 on 119 degrees of freedom
# Multiple R-squared:  0.02914,	Adjusted R-squared:  -0.01981 
# F-statistic: 0.5953 on 6 and 119 DF,  p-value: 0.7336


Age2 <- Age^2
FC.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj)
summary(FC.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.2133489  0.1231644  -1.732   0.0857 .
# Age2         0.0004557  0.0007332   0.622   0.5354  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.6777 on 124 degrees of freedom
# Multiple R-squared:  0.003106,	Adjusted R-squared:  -0.004934 
# F-statistic: 0.3863 on 1 and 124 DF,  p-value: 0.5354


FC.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.2076522  0.3664208  -0.567    0.572
# Age2         0.0004858  0.0007425   0.654    0.514
# Diagnosis   -0.0936332  0.1245602  -0.752    0.454
# Site         0.0617527  0.1283310   0.481    0.631
# FD          -4.2947343  5.1522174  -0.834    0.406
# dvarsme      0.6073638  3.6829197   0.165    0.869
# 
# Residual standard error: 0.6841 on 120 degrees of freedom
# Multiple R-squared:  0.01689,	Adjusted R-squared:  -0.02407 
# F-statistic: 0.4124 on 5 and 120 DF,  p-value: 0.8394


# --- Cubic term ---
Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age+Age2+Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -4.540126   2.032698  -2.234   0.0273 *
#   Age          1.074686   0.516375   2.081   0.0395 *
#   Age2        -0.083258   0.041857  -1.989   0.0489 *
#   Age3         0.002060   0.001084   1.900   0.0598 .
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.6706 on 122 degrees of freedom
# Multiple R-squared:  0.03959,	Adjusted R-squared:  0.01597 
# F-statistic: 1.676 on 3 and 122 DF,  p-value: 0.1756

# --- Best performing model
FC.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
# Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -4.554351   2.099243  -2.170   0.0320 *
# Age          1.054746   0.522914   2.017   0.0460 *
# Age2        -0.080340   0.042411  -1.894   0.0606 .
# Age3         0.001956   0.001100   1.779   0.0778 .
# Diagnosis   -0.090210   0.123638  -0.730   0.4671  
# Site         0.073364   0.127536   0.575   0.5662  
# FD          -5.134641   5.152825  -0.996   0.3211  
# dvarsme      0.024184   3.652576   0.007   0.9947  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.6765 on 118 degrees of freedom
# Multiple R-squared:  0.0545,	Adjusted R-squared:  -0.001591 
# F-statistic: 0.9716 on 7 and 118 DF,  p-value: 0.4552



Age3 <- Age^3
FC.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj)
summary(FC.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -1.847e-01  9.309e-02  -1.984   0.0495 *
#   Age3         1.929e-05  3.593e-05   0.537   0.5923  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.6779 on 124 degrees of freedom
# Multiple R-squared:  0.00232,	Adjusted R-squared:  -0.005726 
# F-statistic: 0.2883 on 1 and 124 DF,  p-value: 0.5923

FC.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj)
summary(FC.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -1.730e-01  3.562e-01  -0.486    0.628
# Age3         1.953e-05  3.637e-05   0.537    0.592
# Diagnosis   -9.353e-02  1.247e-01  -0.750    0.455
# Site         6.077e-02  1.284e-01   0.473    0.637
# FD          -4.202e+00  5.150e+00  -0.816    0.416
# dvarsme      6.039e-01  3.685e+00   0.164    0.870
# 
# Residual standard error: 0.6845 on 120 degrees of freedom
# Multiple R-squared:  0.01575,	Adjusted R-squared:  -0.02526 
# F-statistic: 0.3841 on 5 and 120 DF,  p-value: 0.8589




library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RegressionPlot_linearTerm_fc_byAgeGroup_n157_withNetworks_FINAL_ageNumeric_withCovariates.png", width = 6, height = 5, units = 'in', res = 800)
plot.fd
dev.off()


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^2), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^3), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-2,2), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()



# --- Posterior Multimodal network
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj.PMM <- ddply(FCmean.Posterior_Multimodal, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                         "MeanFC" = mean(FCDifference))
head(mean.bySubj.PMM, 44)
head(mean.bySubj.PMM)

scatter.smooth(x=mean.bySubj.PMM$Age, y=mean.bySubj.PMM$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj.PMM$Age, mean.bySubj.PMM$MeanFC) 
-0.09744763

# --- Linear term
attach(mean.bySubj.PMM)
FC.PMM.reg <- lm(MeanFC ~ Age, data = mean.bySubj.PMM)
summary(FC.PMM.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.17568    0.14577   1.205    0.230
# Age         -0.01314    0.01205  -1.090    0.278
# 
# Residual standard error: 0.4414 on 124 degrees of freedom
# Multiple R-squared:  0.009496,	Adjusted R-squared:  0.001508 
# F-statistic: 1.189 on 1 and 124 DF,  p-value: 0.2777


FC.PMM.reg.cov <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg.cov)

# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.096837   0.272361   0.356    0.723
# Age         -0.012492   0.012283  -1.017    0.311
# Diagnosis    0.006358   0.081543   0.078    0.938
# Site         0.026504   0.084051   0.315    0.753
# FD          -1.776134   3.379039  -0.526    0.600
# dvarsme     -0.172947   2.411666  -0.072    0.943
# 
# Residual standard error: 0.448 on 120 degrees of freedom
# Multiple R-squared:  0.01254,	Adjusted R-squared:  -0.0286 
# F-statistic: 0.3048 on 5 and 120 DF,  p-value: 0.9092



# --- Quadratic term
Age2 <- Age^2
FC.PMM.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj.PMM)
summary(FC.PMM.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.759946   0.465851   1.631    0.105
# Age         -0.114279   0.077555  -1.474    0.143
# Age2         0.004059   0.003074   1.320    0.189
# 
# Residual standard error: 0.4401 on 123 degrees of freedom
# Multiple R-squared:  0.02333,	Adjusted R-squared:  0.007452 
# F-statistic: 1.469 on 2 and 123 DF,  p-value: 0.2341


FC.PMM.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.671653   0.541262   1.241    0.217
# Age         -0.109662   0.080070  -1.370    0.173
# Age2         0.003892   0.003170   1.228    0.222
# Diagnosis    0.013111   0.081556   0.161    0.873
# Site         0.016585   0.084262   0.197    0.844
# FD          -1.197676   3.404650  -0.352    0.726
# dvarsme     -0.076598   2.407855  -0.032    0.975
# 
# Residual standard error: 0.447 on 119 degrees of freedom
# Multiple R-squared:  0.0249,	Adjusted R-squared:  -0.02427 
# F-statistic: 0.5064 on 6 and 119 DF,  p-value: 0.8025

FC.PMM.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj.PMM)
summary(FC.PMM.reg2)
# 
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.0836995  0.0803579   1.042    0.300
# Age2        -0.0004171  0.0004784  -0.872    0.385
# 
# Residual standard error: 0.4421 on 124 degrees of freedom
# Multiple R-squared:  0.006092,	Adjusted R-squared:  -0.001923 
# F-statistic: 0.7601 on 1 and 124 DF,  p-value: 0.385



FC.PMM.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.0068384  0.2403231   0.028    0.977
# Age2        -0.0003975  0.0004870  -0.816    0.416
# Diagnosis    0.0061644  0.0816949   0.075    0.940
# Site         0.0278026  0.0841680   0.330    0.742
# FD          -1.8901071  3.3791661  -0.559    0.577
# dvarsme     -0.1770792  2.4155032  -0.073    0.942
# 
# Residual standard error: 0.4487 on 120 degrees of freedom
# Multiple R-squared:  0.009529,	Adjusted R-squared:  -0.03174 
# F-statistic: 0.2309 on 5 and 120 DF,  p-value: 0.9484


Age3 <- Age^3
FC.PMM.reg3 <- lm(MeanFC ~ Age + Age2 + Age3, data = mean.bySubj.PMM)
summary(FC.PMM.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  1.1695677  1.3388220   0.874    0.384
# Age         -0.2223815  0.3401066  -0.654    0.514
# Age2         0.0130037  0.0275690   0.472    0.638
# Age3        -0.0002332  0.0007142  -0.327    0.745
# 
# Residual standard error: 0.4417 on 122 degrees of freedom
# Multiple R-squared:  0.02419,	Adjusted R-squared:  0.0001903 
# F-statistic: 1.008 on 3 and 122 DF,  p-value: 0.3918

FC.PMM.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  1.0932835  1.3923623   0.785    0.434
# Age         -0.2206257  0.3468324  -0.636    0.526
# Age2         0.0130848  0.0281302   0.465    0.643
# Age3        -0.0002399  0.0007293  -0.329    0.743
# Diagnosis    0.0115277  0.0820050   0.141    0.888
# Site         0.0170404  0.0845904   0.201    0.841
# FD          -1.2106774  3.4177090  -0.354    0.724
# dvarsme     -0.0219197  2.4226399  -0.009    0.993
# 
# Residual standard error: 0.4487 on 118 degrees of freedom
# Multiple R-squared:  0.02579,	Adjusted R-squared:  -0.032 
# F-statistic: 0.4463 on 7 and 118 DF,  p-value: 0.871

FC.PMM.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj.PMM)
summary(FC.PMM.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  5.355e-02  6.079e-02   0.881    0.380
# Age3        -1.568e-05  2.346e-05  -0.668    0.505
# 
# Residual standard error: 0.4427 on 124 degrees of freedom
# Multiple R-squared:  0.003588,	Adjusted R-squared:  -0.004447 
# F-statistic: 0.4465 on 1 and 124 DF,  p-value: 0.5052

FC.PMM.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.PMM)
summary(FC.PMM.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -2.346e-02  2.337e-01  -0.100    0.920
# Age3        -1.505e-05  2.386e-05  -0.631    0.529
# Diagnosis    6.233e-03  8.182e-02   0.076    0.939
# Site         2.856e-02  8.427e-02   0.339    0.735
# FD          -1.971e+00  3.380e+00  -0.583    0.561
# dvarsme     -1.726e-01  2.418e+00  -0.071    0.943
# 
# Residual standard error: 0.4492 on 120 degrees of freedom
# Multiple R-squared:  0.007322,	Adjusted R-squared:  -0.03404 
# F-statistic: 0.177 on 5 and 120 DF,  p-value: 0.9707



library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.PMM, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.PMM, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^2), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()

library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.PMM, aes(x=Age, y=FD)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^3), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()





# --- V1 network
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj.V1 <- ddply(FCmean.V1, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                         "MeanFC" = mean(FCDifference))
head(mean.bySubj.V1, 44)
head(mean.bySubj.V1)

scatter.smooth(x=mean.bySubj.V1$Age, y=mean.bySubj.V1$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj.V1$Age, mean.bySubj.V1$MeanFC) 
-0.08483549

# --- Linear term
attach(mean.bySubj.V1)
FC.V1.reg <- lm(MeanFC ~ Age, data = mean.bySubj.V1)
summary(FC.V1.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.32882    0.15233  -2.159   0.0328 *
#   Age         -0.01194    0.01259  -0.948   0.3449  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.4612 on 124 degrees of freedom
# Multiple R-squared:  0.007197,	Adjusted R-squared:  -0.0008094 
# F-statistic: 0.8989 on 1 and 124 DF,  p-value: 0.3449



FC.V1.reg.cov <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.V1)
summary(FC.V1.reg.cov)

# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.575975   0.277888  -2.073   0.0403 *
#   Age         -0.009882   0.012532  -0.789   0.4319  
# Diagnosis    0.072071   0.083197   0.866   0.3881  
# Site         0.042675   0.085756   0.498   0.6197  
# FD          -7.675210   3.447606  -2.226   0.0279 *
#   dvarsme     -3.865825   2.460603  -1.571   0.1188  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.4571 on 120 degrees of freedom
# Multiple R-squared:  0.05645,	Adjusted R-squared:  0.01714 
# F-statistic: 1.436 on 5 and 120 DF,  p-value: 0.2163



# --- Quadratic term
Age2 <- Age^2
FC.V1.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj.V1)
summary(FC.V1.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.528184   0.489873  -1.078    0.283
# Age          0.022577   0.081554   0.277    0.782
# Age2        -0.001385   0.003233  -0.428    0.669
# 
# Residual standard error: 0.4628 on 123 degrees of freedom
# Multiple R-squared:  0.008676,	Adjusted R-squared:  -0.007443 
# F-statistic: 0.5382 on 2 and 123 DF,  p-value: 0.5851


FC.V1.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.V1)
summary(FC.V1.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.907089   0.554624  -1.636   0.1046  
# Age          0.046091   0.082046   0.562   0.5753  
# Age2        -0.002242   0.003248  -0.690   0.4913  
# Diagnosis    0.068181   0.083570   0.816   0.4162  
# Site         0.048389   0.086342   0.560   0.5762  
# FD          -8.008422   3.488700  -2.296   0.0235 *
#   dvarsme     -3.921326   2.467297  -1.589   0.1146  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.4581 on 119 degrees of freedom
# Multiple R-squared:  0.06022,	Adjusted R-squared:  0.01283 
# F-statistic: 1.271 on 6 and 119 DF,  p-value: 0.276

FC.V1.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj.V1)
summary(FC.V1.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -0.3945852  0.0837916  -4.709 6.55e-06 ***
#   Age2        -0.0005007  0.0004988  -1.004    0.317    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.461 on 124 degrees of freedom
# Multiple R-squared:  0.008058,	Adjusted R-squared:  5.867e-05 
# F-statistic: 1.007 on 1 and 124 DF,  p-value: 0.3175



FC.V1.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.V1)
summary(FC.V1.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.6276669  0.2446615  -2.565   0.0115 *
#   Age2        -0.0004391  0.0004958  -0.886   0.3775  
# Diagnosis    0.0711005  0.0831696   0.855   0.3943  
# Site         0.0436742  0.0856874   0.510   0.6112  
# FD          -7.7173926  3.4401681  -2.243   0.0267 *
#   dvarsme     -3.8790935  2.4591087  -1.577   0.1173  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.4568 on 120 degrees of freedom
# Multiple R-squared:  0.05772,	Adjusted R-squared:  0.01846 
# F-statistic:  1.47 on 5 and 120 DF,  p-value: 0.2046


Age3 <- Age^3
FC.V1.reg3 <- lm(MeanFC ~ Age + Age2 + Age3, data = mean.bySubj.V1)
summary(FC.V1.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -2.4984123  1.3955507  -1.790   0.0759 .
# Age          0.5425353  0.3545176   1.530   0.1285  
# Age2        -0.0444098  0.0287372  -1.545   0.1248  
# Age3         0.0011217  0.0007445   1.507   0.1345  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.4604 on 122 degrees of freedom
# Multiple R-squared:  0.02678,	Adjusted R-squared:  0.002853 
# F-statistic: 1.119 on 3 and 122 DF,  p-value: 0.3441

FC.V1.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.V1)
summary(FC.V1.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -2.9998370  1.4119696  -2.125   0.0357 *
#   Age          0.5968567  0.3517165   1.697   0.0923 .
# Age2        -0.0478679  0.0285263  -1.678   0.0960 .
# Age3         0.0011906  0.0007396   1.610   0.1101  
# Diagnosis    0.0760400  0.0831598   0.914   0.3624  
# Site         0.0461295  0.0857816   0.538   0.5918  
# FD          -7.9438912  3.4658373  -2.292   0.0237 *
#   dvarsme     -4.1927183  2.4567556  -1.707   0.0905 .
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.455 on 118 degrees of freedom
# Multiple R-squared:  0.08041,	Adjusted R-squared:  0.02586 
# F-statistic: 1.474 on 7 and 118 DF,  p-value: 0.1831

FC.V1.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj.V1)
summary(FC.V1.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -4.205e-01  6.332e-02  -6.642 8.71e-10 ***
#   Age3        -2.401e-05  2.444e-05  -0.983    0.328    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.4611 on 124 degrees of freedom
# Multiple R-squared:  0.007726,	Adjusted R-squared:  -0.0002765 
# F-statistic: 0.9655 on 1 and 124 DF,  p-value: 0.3277


FC.V1.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.V1)
summary(FC.V1.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)   
# (Intercept) -6.500e-01  2.376e-01  -2.735  0.00718 **
#   Age3        -2.188e-05  2.427e-05  -0.902  0.36892   
# Diagnosis    7.029e-02  8.320e-02   0.845  0.39985   
# Site         4.475e-02  8.568e-02   0.522  0.60244   
# FD          -7.781e+00  3.436e+00  -2.264  0.02535 * 
#   dvarsme     -3.884e+00  2.459e+00  -1.579  0.11687   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.4567 on 120 degrees of freedom
# Multiple R-squared:  0.05795,	Adjusted R-squared:  0.0187 
# F-statistic: 1.476 on 5 and 120 DF,  p-value: 0.2026



library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.V1, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.V1, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^2), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()

library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.V1, aes(x=Age, y=FD)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^3), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()





# --- V2 network
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj.V2 <- ddply(FCmean.V2, .(Network, Subject, Age, Diagnosis, Site, FD, dvarsme), summarise,
                        "MeanFC" = mean(FCDifference))
head(mean.bySubj.V2, 44)
head(mean.bySubj.V2)

scatter.smooth(x=mean.bySubj.V2$Age, y=mean.bySubj.V2$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj.V2$Age, mean.bySubj.V2$MeanFC) 
-0.07425802

# --- Linear term
attach(mean.bySubj.V2)
FC.V2.reg <- lm(MeanFC ~ Age, data = mean.bySubj.V2)
summary(FC.V2.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.012304   0.045338  -0.271    0.787
# Age         -0.003107   0.003747  -0.829    0.409
# 
# Residual standard error: 0.1373 on 124 degrees of freedom
# Multiple R-squared:  0.005514,	Adjusted R-squared:  -0.002506 
# F-statistic: 0.6876 on 1 and 124 DF,  p-value: 0.4086


FC.V2.reg.cov <- lm(MeanFC ~ Age+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.V2)
summary(FC.V2.reg.cov)

# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)  0.017911   0.083733   0.214    0.831
# Age         -0.003595   0.003776  -0.952    0.343
# Diagnosis    0.010345   0.025069   0.413    0.681
# Site        -0.019035   0.025840  -0.737    0.463
# FD           0.977264   1.038825   0.941    0.349
# dvarsme     -0.618489   0.741424  -0.834    0.406
# 
# Residual standard error: 0.1377 on 120 degrees of freedom
# Multiple R-squared:  0.03134,	Adjusted R-squared:  -0.009022 
# F-statistic: 0.7765 on 5 and 120 DF,  p-value: 0.5685



# --- Quadratic term
Age2 <- Age^2
FC.V2.reg2 <- lm(MeanFC ~ Age + Age2, data = mean.bySubj.V2)
summary(FC.V2.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.0878073  0.1457376  -0.603    0.548
# Age          0.0099636  0.0242625   0.411    0.682
# Age2        -0.0005245  0.0009618  -0.545    0.587
# 
# Residual standard error: 0.1377 on 123 degrees of freedom
# Multiple R-squared:  0.007913,	Adjusted R-squared:  -0.008219 
# F-statistic: 0.4905 on 2 and 123 DF,  p-value: 0.6135



FC.V2.reg2.cov <- lm(MeanFC ~ Age+Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.V2)
summary(FC.V2.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.0274434  0.1673834  -0.164    0.870
# Age          0.0040723  0.0247612   0.164    0.870
# Age2        -0.0003071  0.0009802  -0.313    0.755
# Diagnosis    0.0098120  0.0252210   0.389    0.698
# Site        -0.0182523  0.0260576  -0.700    0.485
# FD           0.9316225  1.0528766   0.885    0.378
# dvarsme     -0.6260908  0.7446210  -0.841    0.402
# 
# Residual standard error: 0.1382 on 119 degrees of freedom
# Multiple R-squared:  0.03214,	Adjusted R-squared:  -0.01666 
# F-statistic: 0.6586 on 6 and 119 DF,  p-value: 0.6832


FC.V2.reg2 <- lm(MeanFC ~ Age2, data = mean.bySubj.V2)
summary(FC.V2.reg2)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.0288476  0.0249374  -1.157    0.250
# Age2        -0.0001343  0.0001485  -0.904    0.368
# 
# Residual standard error: 0.1372 on 124 degrees of freedom
# Multiple R-squared:  0.006552,	Adjusted R-squared:  -0.001459 
# F-statistic: 0.8178 on 1 and 124 DF,  p-value: 0.3676


FC.V2.reg2.cov <- lm(MeanFC ~ Age2+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.V2)
summary(FC.V2.reg2.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -0.0027556  0.0737486  -0.037    0.970
# Age2        -0.0001478  0.0001494  -0.989    0.325
# Diagnosis    0.0100700  0.0250699   0.402    0.689
# Site        -0.0186688  0.0258288  -0.723    0.471
# FD           0.9573358  1.0369737   0.923    0.358
# dvarsme     -0.6223595  0.7412519  -0.840    0.403
# 
# Residual standard error: 0.1377 on 120 degrees of freedom
# Multiple R-squared:  0.03192,	Adjusted R-squared:  -0.008419 
# F-statistic: 0.7913 on 5 and 120 DF,  p-value: 0.558


Age3 <- Age^3
FC.V2.reg3 <- lm(MeanFC ~ Age + Age2 + Age3, data = mean.bySubj.V2)
summary(FC.V2.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.9393385  0.4108659  -2.286   0.0240 *
#   Age          0.2346892  0.1043740   2.249   0.0263 *
#   Age2        -0.0191198  0.0084606  -2.260   0.0256 *
#   Age3         0.0004848  0.0002192   2.212   0.0288 *
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1355 on 122 degrees of freedom
# Multiple R-squared:  0.04616,	Adjusted R-squared:  0.0227 
# F-statistic: 1.968 on 3 and 122 DF,  p-value: 0.1223

FC.V2.reg3.cov <- lm(MeanFC ~ Age+Age2+Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.V2)
summary(FC.V2.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -0.9458656  0.4208798  -2.247   0.0265 *
# Age          0.2457811  0.1048396   2.344   0.0207 *
# Age2        -0.0203304  0.0085031  -2.391   0.0184 *
# Age3         0.0005225  0.0002205   2.370   0.0194 *
# Diagnosis    0.0132611  0.0247883   0.535   0.5937  
# Site        -0.0192439  0.0255698  -0.753   0.4532  
# FD           0.9599425  1.0330965   0.929   0.3547  
# dvarsme     -0.7451939  0.7323095  -1.018   0.3110  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1356 on 118 degrees of freedom
# Multiple R-squared:  0.07612,	Adjusted R-squared:  0.02131 
# F-statistic: 1.389 on 7 and 118 DF,  p-value: 0.2163

FC.V2.reg3 <- lm(MeanFC ~ Age3, data = mean.bySubj.V2)
summary(FC.V2.reg3)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept) -3.588e-02  1.884e-02  -1.904   0.0592 .
# Age3        -6.406e-06  7.274e-06  -0.881   0.3802  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1372 on 124 degrees of freedom
# Multiple R-squared:  0.006216,	Adjusted R-squared:  -0.001798 
# F-statistic: 0.7756 on 1 and 124 DF,  p-value: 0.3802



FC.V2.reg3.cov <- lm(MeanFC ~ Age3+Diagnosis+Site+FD+dvarsme, data = mean.bySubj.V2)
summary(FC.V2.reg3.cov)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept) -1.154e-02  7.168e-02  -0.161    0.872
# Age3        -6.771e-06  7.319e-06  -0.925    0.357
# Diagnosis    9.898e-03  2.509e-02   0.394    0.694
# Site        -1.833e-02  2.584e-02  -0.709    0.479
# FD           9.330e-01  1.037e+00   0.900    0.370
# dvarsme     -6.228e-01  7.416e-01  -0.840    0.403
# 
# Residual standard error: 0.1378 on 120 degrees of freedom
# Multiple R-squared:  0.03094,	Adjusted R-squared:  -0.009442 
# F-statistic: 0.7662 on 5 and 120 DF,  p-value: 0.5759


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.V2, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.V2, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^2), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()

head(mean.bySubj.V2)
library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(mean.bySubj.V2, aes(x=Age, y=MeanFC)) + geom_point() +
  geom_smooth(method=lm, formula = y ~ x + I(x^3), size = 1, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(-0.3,0.9), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FC")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 14, label.y = 0.8,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()


