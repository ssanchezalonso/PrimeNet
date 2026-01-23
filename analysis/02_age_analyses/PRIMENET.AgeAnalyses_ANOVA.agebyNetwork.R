#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
library(gdata)
library(R.matlab)
library(ggplot2)
library(ggpubr)
library(nlme)
library(lme4)
library("gplots")
#---------------------------------------------------------------
#-----------  ONE-WAY ANOVA ACROSS AGE BY NETWORK --------------
#---------------------------------------------------------------

# ---- Create datasets by network -----
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
#FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL_ageNumeric.csv", header=TRUE)
FCmean.byAge$Subject = as.factor(FCmean.byAge$Subject)
head(FCmean.byAge)

FCmean.Difference = data.frame(Network = FCmean.byAge$Network, Parcel = FCmean.byAge$Parcel, Subject = FCmean.byAge$Subject, 
                               FCDifference = FCmean.byAge$FCDifference, Age = FCmean.byAge$age.Numeric)
levels(FCmean.Difference$Network)
# [1] "Auditory"              "Cingulo-Opercular"     "Default"               "Dorsal_Attention "     "Frontoparietal"        "Language"             
# [7] "Posterior_Multimodal " "Somatomotor"           "Visual1"               "Visual2"              
str(FCmean.Difference)

FCmean.Auditory = FCmean.Difference[ which(FCmean.Difference$Network=="Auditory"),]
head(FCmean.Auditory)

FCmean.CinguloOpercular = FCmean.Difference[ which(FCmean.Difference$Network=="Cingulo-Opercular"),]
head(FCmean.CinguloOpercular)

FCmean.Default = FCmean.Difference[ which(FCmean.Difference$Network=="Default"),]
head(FCmean.Default)

FCmean.Dorsal_Attention  = FCmean.Difference[ which(FCmean.Difference$Network=="Dorsal_Attention "),]
head(FCmean.Dorsal_Attention)

FCmean.Frontoparietal = FCmean.Difference[ which(FCmean.Difference$Network=="Frontoparietal"),]
head(FCmean.Frontoparietal)

FCmean.Language = FCmean.Difference[ which(FCmean.Difference$Network=="Language"),]
head(FCmean.Language)

FCmean.Posterior_Multimodal  = FCmean.Difference[ which(FCmean.Difference$Network=="Posterior_Multimodal "),]
head(FCmean.Posterior_Multimodal)

FCmean.Somatomotor = FCmean.Difference[ which(FCmean.Difference$Network=="Somatomotor"),]
head(FCmean.Somatomotor)

FCmean.Visual1 = FCmean.Difference[ which(FCmean.Difference$Network=="Visual1"),]
head(FCmean.Visual1)

FCmean.Visual2 = FCmean.Difference[ which(FCmean.Difference$Network=="Visual2"),]
head(FCmean.Visual2)



# ---- Plot for Language Network --------
ggboxplot(FCmean.Language, x = "Age", y = "FCDifference", 
          color = "Age", palette = c("#00AFBB", "#E7B800", "#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"),
          # order = c("ctrl", "trt1", "trt2"),
          ylab = "Mean FC", xlab = "Age")


ggline(FCmean.Language, x = "Age", y = "FCDifference", 
       add = c("mean_se", "jitter"), 
       #order = c("ctrl", "trt1", "trt2"),
       ylab = "Mean FC", xlab = "Age")

# Box plot
#png("fc_byAgeGroup_n157_LanguageNet_Boxplot.png", width = 8, height = 4, units = 'in', res = 800)
boxplot(FCDifference ~ Age, data = FCmean.Language,
        xlab = "Age", ylab = "Mean FC",
        frame = FALSE, col = c("#00AFBB", "#E7B800", "#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"))
#dev.off()


# plotmeans
png("fc_byAgeGroup_n157_LanguageNet_plotMeans.png", width = 8, height = 4, units = 'in', res = 800)

plotmeans(FCDifference ~ Age, data = FCmean.Language, frame = FALSE,
          xlab = "Age", ylab = "Mean FC",
          main="Mean FC with 95% CI - Language Network", cex.main=1.25, cex.lab=1.5, cex.axis=1,
          col="#009998", lwd=3, barcol ="black", barwidth=2,  n.label=FALSE) 

dev.off()


#---------------------------------------------------------------
#----------------------  ANOVAS by NETWORK ---------------------
#---------------------------------------------------------------
# FCmean.Auditory
# FCmean.Dorsal_Attention
# FCmean.CinguloOpercular
# FCmean.Default
# FCmean.Dorsal_Attention
# FCmean.Frontoparietal
# FCmean.Language
# FCmean.Posterior_Multimodal
# FCmean.Somatomotor
# FCmean.Visual1
# FCmean.Visual2
# 

str(FCmean.Auditory)
# ---- ANOVA -----
# Compute the analysis of variance
aud.aov <- aov(FCDifference ~ Age+Error(Subject), data = FCmean.Auditory)
summary(aud.aov)

# ---- Age as factor
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Age          11   7.61  0.6921   4.386 2.09e-06 ***
#   Residuals   773 121.97  0.1578                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


# ---- Age as numeric with random intercepts
# Error: Subject
# Df Sum Sq Mean Sq
# Age  1  1.234   1.234
# 
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Age         1   0.19  0.1851   1.129  0.288
# Residuals 782 128.17  0.1639     


co.aov <- aov(FCDifference ~ Age+Error(Subject) , data = FCmean.CinguloOpercular)
summary(co.aov)

# ---- Age as factor
# Df Sum Sq Mean Sq F value Pr(>F)
# Age           11    4.3  0.3889   1.376  0.178
# Residuals   2029  573.6  0.2827 

# ---- Age as numeric with subject as random effect
# Error: Subject
# Df Sum Sq Mean Sq
# Age  1 0.1302  0.1302
# 
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Age          1    0.1 0.06376   0.225  0.635
# Residuals 2038  577.7 0.28348      

dmn.aov <- aov(FCDifference ~ Age+Error(Subject), data = FCmean.Default)
summary(dmn.aov)
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Age           11    9.9  0.9010   4.595 5.42e-07 ***
#   Residuals   5169 1013.5  0.1961                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# Age as numeric
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Age          1    0.3  0.3043   1.542  0.214
# Residuals 5178 1021.8  0.1973         

att.aov <- aov(FCDifference ~ Age+Error(Subject), data = FCmean.Dorsal_Attention)
summary(att.aov)

# Age as factor
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Age           11    4.1  0.3728   3.307 0.000167 ***
#   Residuals   1401  157.9  0.1127                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# Age as numeric
# Error: Within
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Age          1   1.35  1.3546   11.91 0.000574 ***
#   Residuals 1410 160.35  0.1137                


ftp.aov <- aov(FCDifference ~ Age+Error(Subject), data = FCmean.Frontoparietal)
summary(ftp.aov)
# Age as factor
# Df Sum Sq Mean Sq F value Pr(>F)  
# Age           11   4.85  0.4407   1.983 0.0266 *
#   Residuals   1401 311.30  0.2222                 
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# Age as numeric
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Age          1   0.06 0.06344   0.283  0.595
# Residuals 1410 316.01 0.22412 


lang.aov <- aov(FCDifference ~ Age+Error(Subject), data = FCmean.Language)
summary(lang.aov)
# Age as factor
# Age           11   6.46  0.5871   3.683 3.38e-05 ***
#   Residuals   1715 273.40  0.1594                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# Age as numeric
# Error: Within
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Age          1   2.48  2.4796   15.44 8.87e-05 ***
#   Residuals 1724 276.94  0.1606                     
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

pmm.aov <- aov(FCDifference ~ Age+Error(Subject), data = FCmean.Posterior_Multimodal)
summary(pmm.aov)
# Age as factor
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Age           11   5.46  0.4962    3.06 0.000465 ***
#   Residuals   1244 201.72  0.1622                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


# Age as numeric
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)  
# Age          1   0.82  0.8194   4.975 0.0259 *
# Residuals 1253 206.36  0.1647                 
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

stm.aov <- aov(FCDifference ~ Age+Error(Subject), data = FCmean.Somatomotor)
summary(stm.aov)
# Age as factor
# Df Sum Sq Mean Sq F value Pr(>F)
# Age           11   1.67  0.1518   0.843  0.597
# Residuals   1244 224.08  0.1801    

# Age as numeric
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Age          1   0.23  0.2346   1.303  0.254
# Residuals 1253 225.51  0.1800   


v1.aov <- aov(FCDifference ~ Age+Error(Subject), data = FCmean.Visual1)
summary(v1.aov)
# Age as factor
# Df Sum Sq Mean Sq F value Pr(>F)  
# Age          11   1.43 0.12989   1.736 0.0612 .
# Residuals   930  69.58 0.07482                 
# ---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# Age as numeric
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)
# Age         1   0.17 0.16888   2.238  0.135
# Residuals 939  70.84 0.07545           

v2.aov <- aov(FCDifference ~ Age+Error(Subject), data = FCmean.Visual2)
summary(v2.aov)
# Age as factor
# Df Sum Sq Mean Sq F value Pr(>F)    
# Age           11   27.4   2.488   22.61 <2e-16 ***
#   Residuals   8152  897.1   0.110                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# # age as numeric
# Error: Within
# Df Sum Sq Mean Sq F value Pr(>F)    
# Age          1    8.3   8.343   74.54 <2e-16 ***
#   Residuals 8161  913.4   0.112                   
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

head(FCmean.Visual2)



#---------------------------------------------------------------
#------  Dataset averaging across subjects  --------------------
#--------------------------------------------------------------- 
# FCmean.Auditory
# FCmean.Dorsal_Attention
# FCmean.CinguloOpercular
# FCmean.Default
# FCmean.Frontoparietal
# FCmean.Language
# FCmean.Posterior_Multimodal
# FCmean.Somatomotor
# FCmean.Visual1
# FCmean.Visual2
# 

# --- Calculate mean per subject if needed
library(plotrix) #std.error(x,na.rm)
Auditory.mean.bySubj <- ddply(FCmean.Auditory, .(Network, Subject, Age), summarise,
                              "MeanFC" = mean(FCDifference))
Auditory.mean.bySubj
str(Auditory.mean.bySubj)

mean.aud.aov <- aov(MeanFC ~ Age, data = Auditory.mean.bySubj)
summary(mean.aud.aov)
# Df Sum Sq Mean Sq F value Pr(>F)
# Age           1  0.019 0.01937   0.203  0.653
# Residuals   155 14.785 0.09539


Attention.mean.bySubj <- ddply(FCmean.Dorsal_Attention, .(Network, Subject, Age), summarise,
                              "MeanFC" = mean(FCDifference))
Attention.mean.bySubj
mean.att.aov <- aov(MeanFC ~ Age, data = Attention.mean.bySubj)
summary(mean.att.aov)
# Age           1  0.165 0.16458    3.51 0.0629 .
# Residuals   155  7.269 0.04689                 
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


CO.mean.bySubj <- ddply(FCmean.CinguloOpercular, .(Network, Subject, Age), summarise,
                               "MeanFC" = mean(FCDifference))
CO.mean.bySubj
mean.co.aov <- aov(MeanFC ~ Age, data = CO.mean.bySubj)
summary(mean.co.aov)
# Df Sum Sq  Mean Sq F value Pr(>F)
# Age           1  0.003 0.003498   0.129   0.72
# Residuals   155  4.198 0.027086 


default.mean.bySubj <- ddply(FCmean.Default, .(Network, Subject, Age), summarise,
                        "MeanFC" = mean(FCDifference))
default.mean.bySubj
mean.df.aov <- aov(MeanFC ~ Age, data = default.mean.bySubj)
summary(mean.df.aov)
# Df Sum Sq Mean Sq F value Pr(>F)
# Age           1 0.0136 0.01356   0.832  0.363
# Residuals   155 2.5270 0.01630  


ftp.mean.bySubj <- ddply(FCmean.Frontoparietal, .(Network, Subject, Age), summarise,
                             "MeanFC" = mean(FCDifference))
ftp.mean.bySubj
mean.ftp.aov <- aov(MeanFC ~ Age, data = ftp.mean.bySubj)
summary(mean.ftp.aov)
# Df Sum Sq  Mean Sq F value Pr(>F)
# Age           1  0.006 0.005506   0.213  0.645
# Residuals   155  4.015 0.025903 



lang.mean.bySubj <- ddply(FCmean.Language, .(Network, Subject, Age), summarise,
                         "MeanFC" = mean(FCDifference))
lang.mean.bySubj
mean.lang.aov <- aov(MeanFC ~ Age, data = lang.mean.bySubj)
summary(mean.lang.aov)

head(FCmean.Language)
scatterLang <- lm(FCDifference~Age,data=FCmean.Language) 
summary(scatterLang)

with(FCmean.Language, plot(Age, FCDifference))
abline(scatterLang)
dev.off()      

scatter.smooth(x=FCmean.Language$Age, y=FCmean.Language$FCDifference, main="MeanFC ~ Age")  # scatterplot
cor(FCmean.Language$FCDifference, FCmean.Language$Age) 
#0.09775918      
       

pmm.mean.bySubj <- ddply(FCmean.Posterior_Multimodal, .(Network, Subject, Age), summarise,
                          "MeanFC" = mean(FCDifference))
pmm.mean.bySubj
mean.pmm.aov <- aov(MeanFC ~ Age, data = pmm.mean.bySubj)
summary(mean.pmm.aov)
# Df Sum Sq Mean Sq F value Pr(>F)
# Age           1  0.100 0.09965   2.706  0.102
# Residuals   155  5.709 0.03683          

# FCmean.Posterior_Multimodal
# FCmean.Somatomotor
# FCmean.Visual1
# FCmean.Visual2
# 
#---------------------------------------------------------------
#-----------------  ANOVA with Age as random effects  ----------
#--------------------------------------------------------------- 

# ---- ANOVA -----
# Compute the analysis of variance
aud.0 <- lm(FCDifference ~ 1, data = FCmean.Auditory)
aud.1<- lme(FCDifference ~ 1, random= ~1|Age, data = FCmean.Auditory)
anova(aud.1, aud.0)
# Model df      AIC      BIC    logLik   Test  L.Ratio p-value
# aud.1     1  5 601.4837 624.8058 -295.7419                        
# aud.0     2  2 824.3209 833.6497 -410.1604 1 vs 2 228.8372  <.0001

scatter.smooth(x=mean.byAud$Age, y=mean.byAud$MeanFC, main="CIS ~ Age")  # scatterplot
cor(mean.byAud$MeanFC, mean.byAud$Age) #  0.02733911
#0.03617342

# -- Do I need to include Subject???
co.0 <- lm(FCDifference ~ 1, data = FCmean.CinguloOpercular)
co.1<- lme(FCDifference ~ 1, random= ~1|Age, data = FCmean.CinguloOpercular)
anova(co.1, co.0)
# Model df      AIC      BIC    logLik   Test   L.Ratio p-value
# co.1     1  3 3229.527 3246.389 -1611.764                         
# co.0     2  2 3227.917 3239.159 -1611.959 1 vs 2 0.3898324  0.5324

library(ggplot2)
dev.new(width=6, height=3)
qplot(Age, FCDifference, data=FCmean.CinguloOpercular) + facet_wrap(~Subject, nrow=2) + geom_smooth(method='lm')


dmn.0 <- lm(FCDifference ~ 1, data = FCmean.Default)
dmn.1<- lme(FCDifference ~ 1, random= ~1|Age, data = FCmean.Default)
anova(dmn.1, dmn.0)
# Model df      AIC      BIC    logLik   Test  L.Ratio p-value
# dmn.1     1  5 6198.746 6231.508 -3094.373                        
# dmn.0     2  2 6312.420 6325.526 -3154.210 1 vs 2 119.6749  <.0001     


att.0 <- lm(FCDifference ~ 1, data = FCmean.Dorsal_Attention)
att.1<- lme(FCDifference ~ 1, random= ~1|Age, data = FCmean.Dorsal_Attention)
anova(att.1, att.0)
anova(att.1)
# Model df      AIC      BIC    logLik   Test  L.Ratio p-value
# att.1     1  5 650.3630 676.6269 -320.1815                        
# att.0     2  2 961.3348 971.8403 -478.6674 1 vs 2 316.9718  <.0001


ftp.0 <- lm(FCDifference ~ 1, data = FCmean.Frontoparietal)
ftp.1<- lme(FCDifference ~ 1, random= ~1|Age, data = FCmean.Frontoparietal)
anova(ftp.1, ftp.0)
# Model df      AIC      BIC    logLik   Test   L.Ratio p-value
# ftp.1     1  5 1911.095 1937.359 -950.5477                         
# ftp.0     2  2 1905.207 1915.712 -950.6033 1 vs 2 0.1110895  0.9905


lang.0 <- lm(FCDifference ~ 1, data = FCmean.Language)
lang.1<- lme(FCDifference ~ 1, random= ~1|Age, data = FCmean.Language)
anova(lang.1, lang.0)
# Model df      AIC      BIC    logLik   Test  L.Ratio p-value
# lang.1     1  5 1514.636 1541.904 -752.3182                        
# lang.0     2  2 1769.548 1780.456 -882.7742 1 vs 2 260.9121  <.0001
library(lme4)
library(lmerTest)
model = lmer(FCDifference ~ 1 + (1|Age),data=FCmean.Language,REML=TRUE)
rand(model)


pmm.0 <- lm(FCDifference ~ 1, data = FCmean.Posterior_Multimodal)
pmm.1<- lme(FCDifference ~ 1, random=  ~1 |Age, data = FCmean.Posterior_Multimodal) # non convergence
anova(pmm.1, pmm.0)

pmm.subject<- lme(FCDifference ~ Parcel*Age, random= ~1|Subject, data = FCmean.Posterior_Multimodal)
anova(pmm.subject)
# 
# Model df      AIC      BIC    logLik   Test  L.Ratio p-value
# pmm.1     1  3 1306.159 1321.564 -650.0795                        
# pmm.0     2  2 1312.047 1322.317 -654.0234 1 vs 2 7.887825   0.005


stm.0 <- lm(FCDifference ~ 1, data = FCmean.Somatomotor)
stm.1<- lme(FCDifference ~ 1, random= ~1|Age, data = FCmean.Somatomotor) # non convergence
anova(stm.1, stm.0)

# Model df      AIC      BIC    logLik   Test  L.Ratio p-value
# stm.1     1  3 1418.005 1433.410 -706.0027                        
# stm.0     2  2 1419.787 1430.057 -707.8935 1 vs 2 3.781612  0.0518     


v1.0 <- lm(FCDifference ~ 1, data = FCmean.Visual1)
v1.1<- lme(FCDifference ~ 1, random= ~1+Age|Subject, data = FCmean.Visual1) # non convergence
anova(v1.1, v1.0)
# Model df      AIC      BIC     logLik   Test  L.Ratio p-value
# v1.1     1  3 200.0571 214.5980  -97.02857                        
# v1.0     2  2 249.6721 259.3659 -122.83602 1 vs 2 51.61491  <.0001


v2.0 <- lm(FCDifference ~ 1, data = FCmean.Visual2)
v2.1<- lme(FCDifference ~ 1, random= ~1|Age, data = FCmean.Visual2)
anova(v2.1, v2.0)
# Model df      AIC      BIC    logLik   Test  L.Ratio p-value
# v2.1     1  5 3089.860 3124.896 -1539.930                        
# v2.0     2  2 5398.222 5412.237 -2697.111 1 vs 2 2314.363  <.0001



# --- Posthocs only for factors. If it is numeric, you don't care about the levels
#---------------------------------------------------------------
#----------------------  Tukey tests by NETWORK ----------------
#---------------------------------------------------------------
# ---- Posthoc tests -----
aud.results = TukeyHSD(aud.aov, "Age")
aud.posthoc = as.data.frame(aud.results$Age)

# diff: difference between means of the two groups
# lwr, upr: the lower and the upper end point of the confidence interval at 95% (default)
# p adj: p-value after adjustment for the multiple comparisons.
write.csv(aud.posthoc, file="aud.tukey.csv")

dmn.results = TukeyHSD(dmn.aov, "Age")
dmn.posthoc = as.data.frame(dmn.results$Age)
write.csv(dmn.posthoc, file="dmn.tukey.csv")


att.results = TukeyHSD(att.aov, "Age")
att.posthoc = as.data.frame(att.results$Age)
write.csv(att.posthoc, file="att.tukey.csv")


ftp.results = TukeyHSD(ftp.aov, "Age")
ftp.posthoc = as.data.frame(ftp.results$Age)
write.csv(ftp.posthoc, file="ftp.tukey.csv")

lang.results = TukeyHSD(lang.aov, "Age")
lang.posthoc = as.data.frame(lang.results$Age)
write.csv(lang.posthoc, file="lang.tukey.csv")


pmm.results = TukeyHSD(pmm.aov, "Age")
pmm.posthoc = as.data.frame(pmm.results$Age)
write.csv(pmm.posthoc, file="pmm.tukey.csv")


v2.results = TukeyHSD(v2.aov, "Age")
v2.posthoc = as.data.frame(v2.results$Age)
write.csv(v2.posthoc, file="v2.tukey.csv")








#---------------------------------------------------------------
#----------------------  OLD CODE ------------------------------
#---------------------------------------------------------------
# pairwise.t.test(FCmean.Language$FCDifference, FCmean.Language$Age,p.adjust.method = "BH") # Benjamini-Hochberg method.
# #        6       7       8       9       10  
# # 7             
# # 8  0.05850    
# # 9  0.01005    
# # 10            
# # 11 0.00028 0.00522 0.02458         0.00522 
# # 12 0.00566 0.05850                 0.05850 
# # 13 0.05850                 
# # 14 0.03461                 
# # 15 0.00522 0.04972                 0.05222 
# # 16 0.00928                  
# # 17 0.02786                  
# 
# 
# 
# pairwise.t.test(FCmean.Language$FCDifference, FCmean.Language$Age, paired=FALSE, p.adjust.method = "bonferroni")
# 
#      6       7       10    
# 7                   -       
# 8                   -       
# 9                   -       
# 10                  -       
# 11 0.00028 0.01489 0.02088 
# 12 0.02829 
# 13         
# 14         
# 15 0.01911 
# 16 0.05568 
# 17         


# ----- Movie  
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
FCmean.byAge$Age = as.factor(FCmean.byAge$Age)
head(FCmean.byAge)

df = data.frame(Network = FCmean.byAge$Network, Subject = FCmean.byAge$Subject, FCMovie = FCmean.byAge$FCMovie, Age = FCmean.byAge$Age)
FCMovie.Language = df[ which(Network=="Language"),]
head(FCMovie.Language)

library(nlme)
fit <- lme(FCMovie~Age, random=~1|Subject, data=FCmean.Language, control=(msMaxIter=1000))
result = anova(fit)
result


fit <- aov(FCMovie ~ Age, data=FCmean.Language)
fit

head(FCMovie.Language)
pairwise.t.test(FCMovie.Language$FCMovie, FCMovie.Language$Age, paired=FALSE, p.adjust.method = "bonferroni")

#       6      7      8      9      10     11     12     13     14     15     16    
# 7  1.0000 -      -      -      -      -      -      -      -      -      -     
# 8  1.0000 1.0000 -      -      -      -      -      -      -      -      -     
# 9  1.0000 0.4163 1.0000 -      -      -      -      -      -      -      -     
# 10 1.0000 1.0000 1.0000 1.0000 -      -      -      -      -      -      -     
# 11 0.1627 0.0073 0.0167 1.0000 0.6683 -      -      -      -      -      -     
# 12 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 -      -      -      -      -     
# 13 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 -      -      -      -     
# 14 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 -      -      -     
# 15 1.0000 0.8370 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 -      -     
# 16 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 -     
# 17 0.5103 0.0839 0.2047 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000


# ----- Rest  
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
FCmean.byAge$Age = as.factor(FCmean.byAge$Age)
head(FCmean.byAge)

df = data.frame(Network = FCmean.byAge$Network, Subject = FCmean.byAge$Subject, FCRest = FCmean.byAge$FCRest, Age = FCmean.byAge$Age)
FCRest.Language = df[ which(df$Network=="Language"),]
head(FCRest.Language)

library(nlme)
fit <- lme(FCRest~Age, random=~1|Subject, data=FCRest.Language, control=(msMaxIter=1000))
result = anova(fit)
result


fit <- aov(FCRest ~ Age, data=FCRest.Language)
fit

head(FCRest.Language)
pairwise.t.test(FCRest.Language$FCRest, FCRest.Language$Age, paired=FALSE, p.adjust.method = "bonferroni")

 #       6    7    8    9    10   11   12   13   14   15   16  
#   7  1.00 -    -    -    -    -    -    -    -    -    -   
#   8  0.27 1.00 -    -    -    -    -    -    -    -    -   
#   9  1.00 1.00 1.00 -    -    -    -    -    -    -    -   
#   10 1.00 1.00 1.00 1.00 -    -    -    -    -    -    -   
#   11 0.54 1.00 1.00 1.00 1.00 -    -    -    -    -    -   
#   12 0.95 1.00 1.00 1.00 1.00 1.00 -    -    -    -    -   
#   13 1.00 1.00 1.00 1.00 1.00 1.00 1.00 -    -    -    -   
#   14 1.00 1.00 1.00 1.00 1.00 1.00 1.00 1.00 -    -    -   
#   15 1.00 1.00 1.00 1.00 1.00 1.00 1.00 1.00 1.00 -    -   
#   16 0.37 1.00 1.00 1.00 1.00 1.00 1.00 1.00 1.00 1.00 -   
#   17 1.00 1.00 1.00 1.00 1.00 1.00 1.00 1.00 1.00 1.00 1.00
# 


#---------------------------------------------------------------
#----------------------  PMM NETWORK ----------------------
#---------------------------------------------------------------

# ---- Visualization -----
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
FCmean.byAge$Age = as.factor(FCmean.byAge$Age)
levels(FCmean.byAge$Network)

FCmean.Difference = data.frame(Network = FCmean.byAge$Network, Subject = FCmean.byAge$Subject, FCDifference = FCmean.byAge$FCDifference, Age = FCmean.byAge$Age)
FCmean.PMM = FCmean.Difference[ which(FCmean.Difference$Network=="Posterior_Multimodal "),]
head(FCmean.PMM)

library(dplyr)
group_by(FCmean.PMM, Age) %>%
  summarise(
    count = n(),
    mean = mean(FCDifference, na.rm = TRUE),
    sd = sd(FCDifference, na.rm = TRUE)
  )

library(ggpubr)
ggboxplot(FCmean.PMM, x = "Age", y = "FCDifference", 
          color = "Age", palette = c("#00AFBB", "#E7B800", "#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"),
          # order = c("ctrl", "trt1", "trt2"),
          ylab = "Mean FC", xlab = "Age")


library("ggpubr")
ggline(FCmean.PMM, x = "Age", y = "FCDifference", 
       add = c("mean_se", "jitter"), 
       #order = c("ctrl", "trt1", "trt2"),
       ylab = "Mean FC", xlab = "Age")

# Box plot
png("fc_byAgeGroup_n157_PMMNet_Boxplot.png", width = 8, height = 4, units = 'in', res = 800)
boxplot(FCDifference ~ Age, data = FCmean.PMM,
        xlab = "Age", ylab = "Mean FC",
        frame = FALSE, col = c("#00AFBB", "#E7B800", "#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"))
dev.off()


# plotmeans
library("gplots")
png("fc_byAgeGroup_n157_PMMNet_plotMeans.png", width = 8, height = 4, units = 'in', res = 800)

plotmeans(FCDifference ~ Age, data = FCmean.PMM, frame = FALSE,
          xlab = "Age", ylab = "Mean FC",
          main="Mean FC with 95% CI - PMM Network", cex.main=1.25, cex.lab=1.5, cex.axis=1,
          col="#C45C33", lwd=3, barcol ="black", barwidth=2,  n.label=FALSE) 

dev.off()


# ---- ANOVA -----
# Compute the analysis of variance
pmm.aov <- aov(FCDifference ~ Age, data = FCmean.PMM)
summary(pmm.aov)

#                 Df Sum Sq Mean Sq F value   Pr(>F)    
# Age           11   5.46  0.4962    3.06 0.000465 ***
# Residuals   1244 201.72  0.1622                     
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


# ---- Posthoc tests -----
TukeyHSD(pmm.aov)

# diff: difference between means of the two groups
# lwr, upr: the lower and the upper end point of the confidence interval at 95% (default)
# p adj: p-value after adjustment for the multiple comparisons.


# diff           lwr          upr     p adj
# 11-6   0.230471885  0.0433594323  0.417584337 0.0033773
# 11-7   0.187703356  0.0339228280  0.341483884 0.0039066
# 11-8   0.140481333  0.0006317426  0.280330924 0.0477808
# 11-10  0.194241237  0.0378846412  0.350597832 0.0029373
# 17-11 -0.184250930 -0.3647959748 -0.003705885 0.0405812





#---------------------------------------------------------------
#-----------  ONE-WAY ANOVA ACROSS AGE BY PARCEL --------------
#---------------------------------------------------------------

#---------------------------------------------------------------
#----------------------  LANGUAGE NETWORK ----------------------
#---------------------------------------------------------------

# ---- Visualization -----
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
FCmean.byAge$Age = as.factor(FCmean.byAge$Age)
head(FCmean.byAge)

FCmean.Difference = data.frame(Network = FCmean.byAge$Network, Parcel = FCmean.byAge$Parce, Subject = FCmean.byAge$Subject, FCDifference = FCmean.byAge$FCDifference, Age = FCmean.byAge$Age)
FCmean.Lang = FCmean.Difference[ which(FCmean.Difference$Network=="Language"),]
levels(FCmean.Lang$Parcel)
FCmean.Lang$Parcel = droplevels(FCmean.Lang$Parcel)
# [1] "Language_1 "  "Language_10 " "Language_11 " "Language_12 " "Language_18 " "Language_20 " "Language_21 " "Language_5 "  "Language_6 "  "Language_7 "  "Language-8 " 

# ---- ANOVA -----
# Compute the analysis of variance
FCmean.Lang1 = FCmean.Lang[ which(FCmean.Lang$Parcel=="Language_1 "),]
aov1 <- aov(FCDifference ~ Age, data = FCmean.Lang1)
summary(aov1)
# Df Sum Sq Mean Sq F value Pr(>F)
# Age          11  0.336 0.03057   0.394  0.956
# Residuals   145 11.239 0.07751     


FCmean.Lang10 = FCmean.Lang[ which(FCmean.Lang$Parcel=="Language_10 "),]
aov10 <- aov(FCDifference ~ Age, data = FCmean.Lang10)
summary(aov10)
# Df Sum Sq Mean Sq F value Pr(>F)
# Age          11  0.792  0.0720    0.71  0.727
# Residuals   145 14.697  0.1014   


FCmean.Lang11 = FCmean.Lang[ which(FCmean.Lang$Parcel=="Language_11 "),]
aov11 <- aov(FCDifference ~ Age, data = FCmean.Lang11)
summary(aov11)
# Df Sum Sq Mean Sq F value Pr(>F)
# Age          11  1.528  0.1389   0.646  0.786
# Residuals   145 31.162  0.2149 

FCmean.Lang12 = FCmean.Lang[ which(FCmean.Lang$Parcel=="Language_12 "),]
aov12 <- aov(FCDifference ~ Age, data = FCmean.Lang12)
summary(aov12)
# Df Sum Sq Mean Sq F value Pr(>F)
# Age          11  2.024  0.1840   1.444  0.159
# Residuals   145 18.481  0.1275  


FCmean.Lang18 = FCmean.Lang[ which(FCmean.Lang$Parcel=="Language_18 "),]
aov18 <- aov(FCDifference ~ Age, data = FCmean.Lang18)
summary(aov18)
#Df Sum Sq Mean Sq F value Pr(>F)
# Age          11   2.62  0.2382   1.448  0.157
# Residuals   145  23.84  0.1644  


FCmean.Lang20 = FCmean.Lang[ which(FCmean.Lang$Parcel=="Language_20 "),]
aov20 <- aov(FCDifference ~ Age, data = FCmean.Lang20)
summary(aov20)
# Df Sum Sq Mean Sq F value Pr(>F)
# Age          11  1.264  0.1149   0.875  0.566
# Residuals   145 19.027  0.1312  

FCmean.Lang21 = FCmean.Lang[ which(FCmean.Lang$Parcel=="Language_21 "),]
aov21 <- aov(FCDifference ~ Age, data = FCmean.Lang21)
summary(aov21)
# Df Sum Sq Mean Sq F value Pr(>F)
# Age          11  0.729 0.06627   0.751  0.688
# Residuals   145 12.794 0.08823  


FCmean.Lang5 = FCmean.Lang[ which(FCmean.Lang$Parcel=="Language_5 "),]
aov5 <- aov(FCDifference ~ Age, data = FCmean.Lang5)
summary(aov5)
# Df Sum Sq Mean Sq F value Pr(>F)
# Age          11   2.28  0.2075   0.905  0.537
# Residuals   145  33.24  0.2293     
TukeyHSD(aov5)


FCmean.Lang6 = FCmean.Lang[ which(FCmean.Lang$Parcel=="Language_6 "),]
aov6 <- aov(FCDifference ~ Age, data = FCmean.Lang6)
summary(aov6)
# Df Sum Sq Mean Sq F value Pr(>F)
# Age          11  1.207  0.1097   0.771  0.668
# Residuals   145 20.621  0.1422     
TukeyHSD(aov6)


FCmean.Lang7 = FCmean.Lang[ which(FCmean.Lang$Parcel=="Language_7 "),]
aov7 <- aov(FCDifference ~ Age, data = FCmean.Lang7)
summary(aov7)
# Df Sum Sq Mean Sq F value Pr(>F)
# Age          11  2.334  0.2122   1.018  0.434
# Residuals   145 30.231  0.2085  
TukeyHSD(aov7)

FCmean.Lang8 = FCmean.Lang[ which(FCmean.Lang$Parcel=="Language-8 "),]
aov8 <- aov(FCDifference ~ Age, data = FCmean.Lang8)
summary(aov8)
# Df Sum Sq Mean Sq F value Pr(>F)
# Age          11   2.87  0.2612   1.035  0.419
# Residuals   145  36.59  0.2523      


# ---- Posthoc tests -----
TukeyHSD(aov8)


# diff: difference between means of the two groups
# lwr, upr: the lower and the upper end point of the confidence interval at 95% (default)
# p adj: p-value after adjustment for the multiple comparisons.


# diff           lwr          upr     p adj
# 11-6   0.230471885  0.0433594323  0.417584337 0.0033773
# 11-7   0.187703356  0.0339228280  0.341483884 0.0039066
# 11-8   0.140481333  0.0006317426  0.280330924 0.0477808
# 11-10  0.194241237  0.0378846412  0.350597832 0.0029373
# 17-11 -0.184250930 -0.3647959748 -0.003705885 0.0405812


pairwise.t.test(FCmean.PMM$FCDifference, FCmean.PMM$Age,p.adjust.method = "BH") # Benjamini-Hochberg method.
#         6      7      8      9      10     11     12     13     14     15     16    
#   7  0.6113 -      -      -      -      -      -      -      -      -      -     
#   8  0.3275 0.5201 -      -      -      -      -      -      -      -      -     
#   9  0.3729 0.5501 0.9736 -      -      -      -      -      -      -      -     
#   10 0.6618 0.9736 0.4466 0.5501 -      -      -      -      -      -      -     
#   11 0.0015 0.0015 0.0136 0.0269 0.0015 -      -      -      -      -      -     
#   12 0.1221 0.2166 0.4113 0.4113 0.2092 0.4466 -      -      -      -      -     
#   13 0.3729 0.5501 0.9736 0.9736 0.5501 0.0487 0.4440 -      -      -      -     
#   14 0.2180 0.3324 0.5501 0.5501 0.3196 0.3724 0.8485 0.5634 -      -      -     
#   15 0.2166 0.3275 0.5501 0.5501 0.3196 0.3729 0.8714 0.5501 0.9736 -      -     
#   16 0.1668 0.2546 0.4337 0.4337 0.2264 0.5501 0.9736 0.4466 0.8250 0.8444 -     
#   17 0.6113 0.9736 0.5634 0.6152 0.9641 0.0136 0.2991 0.6113 0.3875 0.3729 0.3196



pairwise.t.test(FCmean.PMM$FCDifference, FCmean.PMM$Age, paired=FALSE, p.adjust.method = "bonferroni")

#         6      7      8      9      10     11     12     13     14     15     16    
#   7  1.0000 -      -      -      -      -      -      -      -      -      -     
#   8  1.0000 1.0000 -      -      -      -      -      -      -      -      -     
#   9  1.0000 1.0000 1.0000 -      -      -      -      -      -      -      -     
#   10 1.0000 1.0000 1.0000 1.0000 -      -      -      -      -      -      -     
#   11 0.0039 0.0045 0.0682 0.1614 0.0033 -      -      -      -      -      -     
#   12 0.9767 1.0000 1.0000 1.0000 1.0000 1.0000 -      -      -      -      -     
#   13 1.0000 1.0000 1.0000 1.0000 1.0000 0.3410 1.0000 -      -      -      -     
#   14 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 -      -      -     
#   15 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 -      -     
#   16 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000 -     
#   17 1.0000 1.0000 1.0000 1.0000 1.0000 0.0566 1.0000 1.0000 1.0000 1.0000 1.0000


#---------------------------------------------------------------
#----------------------  AUDITORY NETWORK ----------------------
#---------------------------------------------------------------

# ---- Visualization -----
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
FCmean.byAge$Age = as.factor(FCmean.byAge$Age)
head(FCmean.byAge)

FCmean.Difference = data.frame(Network = FCmean.byAge$Network, Subject = FCmean.byAge$Subject, FCDifference = FCmean.byAge$FCDifference, Age = FCmean.byAge$Age)
FCmean.Auditory = FCmean.Difference[ which(FCmean.Difference$Network=="Auditory"),]
head(FCmean.Auditory)

library(ggpubr)
ggboxplot(FCmean.Auditory, x = "Age", y = "FCDifference", 
          color = "Age", palette = c("#00AFBB", "#E7B800", "#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"),
          # order = c("ctrl", "trt1", "trt2"),
          ylab = "Mean FC", xlab = "Age")

library("gplots")
png("fc_byAgeGroup_n157_AuditoryNet_plotMeans.png", width = 8, height = 4, units = 'in', res = 800)

plotmeans(FCDifference ~ Age, data = FCmean.Auditory, frame = FALSE,
          xlab = "Age", ylab = "Mean FC",
          main="Mean FC with 95% CI - Auditory Network", cex.main=1.25, cex.lab=1.5, cex.axis=1,
          col="#009998", lwd=3, barcol ="black", barwidth=2,  n.label=FALSE) 

dev.off()



# ---- ANOVA -----
# Compute the analysis of variance
aud.aov <- aov(FCDifference ~ Age, data = FCmean.Auditory)
summary(aud.aov)

# Df Sum Sq Mean Sq F value   Pr(>F)    
# Age          11   7.61  0.6921   4.386 2.09e-06 ***
#   Residuals   773 121.97  0.1578                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


# ---- Posthoc tests -----
TukeyHSD(aud.aov)
# $Age
# diff         lwr          upr     p adj
# 8-6    0.2919233603  0.06554565  0.518301074 0.0015763
# 9-6    0.3134358011  0.07078919  0.556082411 0.0015293
# 10-6   0.3944120390  0.15176543  0.637058649 0.0000084
# 11-6   0.2983667588  0.06461859  0.532114927 0.0018853
# 13-6   0.2978075919  0.04528288  0.550332301 0.0066713
# 14-6   0.3889677417  0.10599560  0.671939884 0.0004700
# 10-7   0.2200043840  0.01716234  0.422846432 0.0204104
# 15-10 -0.2903183400 -0.54248409 -0.038152586 0.0094007


#---------------------------------------------------------------
#----------------------  C.OPERCULAR NETWORK -------------------
#---------------------------------------------------------------

# ---- Visualization -----
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
FCmean.byAge$Age = as.factor(FCmean.byAge$Age)
head(FCmean.byAge)
levels(FCmean.byAge$Network)

FCmean.Difference = data.frame(Network = FCmean.byAge$Network, Subject = FCmean.byAge$Subject, FCDifference = FCmean.byAge$FCDifference, Age = FCmean.byAge$Age)
FCmean.Auditory = FCmean.Difference[ which(FCmean.Difference$Network=="Auditory"),]
head(FCmean.Auditory)

library(ggpubr)
ggboxplot(FCmean.Auditory, x = "Age", y = "FCDifference", 
          color = "Age", palette = c("#00AFBB", "#E7B800", "#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"),
          # order = c("ctrl", "trt1", "trt2"),
          ylab = "Mean FC", xlab = "Age")

library("gplots")
png("fc_byAgeGroup_n157_AuditoryNet_plotMeans.png", width = 8, height = 4, units = 'in', res = 800)

plotmeans(FCDifference ~ Age, data = FCmean.Auditory, frame = FALSE,
          xlab = "Age", ylab = "Mean FC",
          main="Mean FC with 95% CI - Auditory Network", cex.main=1.25, cex.lab=1.5, cex.axis=1,
          col="#009998", lwd=3, barcol ="black", barwidth=2,  n.label=FALSE) 

dev.off()



# ---- ANOVA -----
# Compute the analysis of variance
aud.aov <- aov(FCDifference ~ Age, data = FCmean.Auditory)
summary(aud.aov)

# Df Sum Sq Mean Sq F value   Pr(>F)    
# Age          11   7.61  0.6921   4.386 2.09e-06 ***
#   Residuals   773 121.97  0.1578                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


# ---- Posthoc tests -----
TukeyHSD(aud.aov)
# $Age
# diff         lwr          upr     p adj
# 8-6    0.2919233603  0.06554565  0.518301074 0.0015763
# 9-6    0.3134358011  0.07078919  0.556082411 0.0015293
# 10-6   0.3944120390  0.15176543  0.637058649 0.0000084
# 11-6   0.2983667588  0.06461859  0.532114927 0.0018853
# 13-6   0.2978075919  0.04528288  0.550332301 0.0066713
# 14-6   0.3889677417  0.10599560  0.671939884 0.0004700
# 10-7   0.2200043840  0.01716234  0.422846432 0.0204104
# 15-10 -0.2903183400 -0.54248409 -0.038152586 0.0094007