# Analyses included:
# - QUANTIFY EFFECTS OF Age on  HEAD MOTION PARAMETER: Raw Data- Q
# - QUANTIFY EFFECTS OF Age on  HEAD MOTION PARAMETERS: FD=0.5 - Q
# - QUANTIFY EFFECTS OF Task on  HEAD MOTION PARAMETERS
# - QUANTIFY EFFECTS OF Age on Behavioral scores - Q
# - QUANTIFY EFFECTS OF AGE ON DIAGNOSIS - Q
# - Include covariates in FC by Network file
# - Plot Age times FC for LN/PMM - Q
# - Set diagonal of FC matrixes to 1
# - Select only specific rows from data frame
# - Calculate correlation between matrices
# - Ttest for diagnosis/healthy group and age
# - Calculate raw FD/DVARS per age group

# --- COMMENTS
# rerun df with outliers removed - DONE
# Add SE of the mean / SD  - DONE
# Omit the group that is missing values (19 yo) - DONE
# Repeat same process for dvars - DONE
# PLot movie data: SE/SD + with/without outliers: SE without outliers, SE with outliers, SD without oultiers, SD with outliers * FD/DVars ==> 8 plots
# Plot percent frames retained at original threshold at .5 (dvarsme) with the outliers removed
# Run ANOVA with factors of age and fd, dvars, dvarsme as insdependent variables in three models

# Analyze the data with FD threhsold = 0.25
# Replot percent frames retained with an df threshold of 0.25 and rerun analysis 
# Repeat ANOVA for dvarsme after resetting the threshold

# List of plots for Rest/Movie
# FD: SE with outliers
# FD: SE without outliers 
# FD: SD with outliers 
# FD: SD without outlier 
# Dvars: SE with outliers
# Dvars: SE without outliers
# Dvars: SD with outliers
# Dvars: SD without outlier




#---------------------------------------------------------------------------
#------ QUANTIFY EFFECTS OF Age on  HEAD MOTION PARAMETERS : Raw Data  -----
#---------------------------------------------------------------------------
# - These results are reported in the supplementary materials along with the plots
# - These are likelihood ration tests to quantify the effects of age as a random effect on head motion parameters
# Problem: Random effects cannot be included as continuous variables. Inclusion of age as a categorical variable
# in random effects lead to overfit

# ----------------------- ANOVAs: REST --------------------------
# Age is a random effect variable because we are not exhausting all levels of the variable and threfore it is not representative
# of the population
# ----
# Load dataset for REST
library(plyr)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
df1 <-read.csv(("rest1_movie1_June2019_selection_n157.csv"),header=TRUE)
nrow(df1)

# Remove outliers
#df<-df1[!(df1$fd1_rounded>=0.5),]
#max(df$fd1_rounded)
df = df1
colnames(df)

df_new <- data.frame(df$ID, df$fd1, as.numeric(df$Basic_Demos.Age), df$dvarsme1, df$rest1_mov)
str(df_new)
colnames(df_new) = c("ID", "fd1", "Age", "dvars", "mov")
nrow(df_new) 
str(df_new)
head(df_new)


# ------ Test significance of random effects
library(lme4)
library(lmerTest)

# Dataset with outliers
# --- Compute the analysis of variance for fd1
fd1.0 <- lm(fd1 ~ 1, data = df_new)
#fd1.1 <- lmer(fd1 ~  (1 | Age), data = df_new) # Failure to converge
fd1.1lme <- lme(fd1 ~ 1, random= ~1|Age, data = df_new)
summary(fd1.1lme)
anova(fd1.1lme, fd1.0)

# Model df       AIC       BIC   logLik   Test      L.Ratio p-value
# fd1.1lme     1  3 -36.53933 -27.38976 21.26967                            
# fd1.0        2  2 -38.53933 -32.43962 21.26967 1 vs 2 4.834206e-08  0.9998

# regression
fd1.reg <- lm(fd1 ~ Age, data = df_new)
summary(fd1.reg)
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  0.462617   0.056057   8.253 6.29e-14 ***
# Age         -0.020782   0.004808  -4.322 2.75e-05 ***
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.1969 on 155 degrees of freedom
# Multiple R-squared:  0.1076,	Adjusted R-squared:  0.1018 
# F-statistic: 18.68 on 1 and 155 DF,  p-value: 2.752e-05

# anova
fd1.aov <- aov(fd1 ~ Age, data = df_new)
summary(fd1.aov)
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Age           1  0.724  0.7241   18.68 2.75e-05 ***
# Residuals   155  6.008  0.0388                     
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

library(ggplot2)
library(ggpubr)
library(extrafont)

nrow(df_new) # 157


plot = ggplot(df_new, aes(x=Age, y=fd1)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(0,0.6), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
#plot+ stat_cor(method = "pearson", label.x = 14, label.y = 0.26)
plot.fd = plot + stat_cor(method = "pearson", label.x = 12, label.y = 0.6,  size = 4.5)
plot.fd

png("RawData_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()

scatter.smooth(x=df_new$Age, y=df_new$fd1, main="fd1 ~ Age")  # scatterplot
cor(df_new$Age, df_new$fd1) 
-0.3219882

cor.test(df_new$Age, df_new$fd1, method=c("pearson"))
# Pearson's product-moment correlation
# 
# data:  df_new$Age and df_new$fd
# t = -4.3221, df = 155, p-value = 2.752e-05
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
# -0.4609196 -0.1805987
# sample estimates:
#   cor 
# -0.3279594 

cor.test(df_new$Age, df_new$fd1, method=c("spearman"),  exact=FALSE)
# Spearman's rank correlation rho
# 
# data:  df_new$Age and df_new$fd1
# S = 948560, p-value = 4.93e-10
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# -0.4707294 


# --- Compute the analysis of variance for dvarsme
#dvars.1 <- lmer(dvars ~  (1 | Age), data = df_new)
dvars.0 <- lm(dvars ~ 1, data = df_new)
dvars.1lme <- lme(dvars ~ 1, random= ~1|Age, data = df_new)
summary(dvars.1lme)
anova(dvars.1lme, dvars.0)

# Model df       AIC       BIC   logLik   Test      L.Ratio p-value
# dvars.1lme     1  3 -306.9229 -297.7734 156.4615                            
# dvars.0        2  2 -308.9229 -302.8232 156.4615 1 vs 2 3.400373e-09       1

# anova
dvars.aov <- aov(dvars ~ Age, data = df_new)
summary(dvars.aov)
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Age           1 0.0969 0.09688   13.74 0.000291 ***
# Residuals   155 1.0928 0.00705                     
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

nrow(df_new) # 157x

plot = ggplot(df_new, aes(x=Age, y=dvars)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE) + 
  scale_y_continuous(limits = c(0.9,1.3), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean Dvars")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 1.3,  size = 4.5)
plot.dvars
#plot

png("FDRaw_Rest_Dvars_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()

scatter.smooth(x=df_new$Age, y=df_new$dvars, main="dvars ~ Age")  # scatterplot
cor(df_new$Age, df_new$dvars) 
#-0.2821737
cor.test(df_new$Age, df_new$dvars, method=c("pearson"))
# Pearson's product-moment correlation
# 
# data:  df_new$Age and df_new$dvars
# t = -3.707, df = 155, p-value = 0.0002914
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
# -0.4230996 -0.1347599
# sample estimates:
# cor 
# -0.2853742 
cor.test(df_new$Age, df_new$dvars, method=c("spearman"),  exact=FALSE)
# Spearman's rank correlation rho
# 
# data:  df_new$Age and df_new$dvars
# S = 832800, p-value = 0.000215
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
# rho 
# -0.2912506


# --- Compute the analysis of variance for mov
mov.0 <- lm(mov ~ 1, data = df_new)
mov.lme <- lme(mov ~ 1, random= ~1|Age, data = df_new)
anova(mov.lme)
anova(mov.lme, mov.0)
# Model df      AIC      BIC    logLik   Test      L.Ratio p-value
# mov.lme     1  3 1144.685 1153.834 -569.3422                            
# mov.0       2  2 1142.685 1148.784 -569.3422 1 vs 2 1.274768e-07  0.9997

# anova
mov.aov <- aov(mov ~ Age, data = df_new)
summary(mov.aov)
# Df Sum Sq Mean Sq F value   Pr(>F)    
# Age           1   1124  1124.4   14.58 0.000194 ***
# Residuals   155  11955    77.1                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

scatter.smooth(x=df_new$Age, y=df_new$mov, main="mov ~ Age")  # scatterplot
cor(df_new$Age, df_new$mov) 
#0.2932031
cor.test(df_new$Age, df_new$mov, method=c("pearson"))
# Pearson's product-moment correlation
# 
# data:  df_new$Age and df_new$mov
# t = 3.8182, df = 155, p-value = 0.000194
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
# 0.1431389 0.4300887
# sample estimates:
# cor 
# 0.2932031 
cor.test(df_new$Age, df_new$mov, method=c("spearman"),  exact=FALSE)
# Spearman's rank correlation rho
# 
# data:  df_new$Age and df_new$mov
# S = 404060, p-value = 1.448e-06
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
# rho 
# 0.3735126 


# ----------------------- ANOVAs: MOVIE --------------------------
library(plyr)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
df1 <-read.csv(("rest1_movie1_June2019_selection_n157.csv"),header=TRUE)
colnames(df1)
# Remove outliers
#df<-df1[!(df1$fd3_rounded>=0.5),]
#max(df$fd3_rounded)
df <- df1
str(df)

df_new <- data.frame(df$ID, df$fd3,as.numeric(df$Basic_Demos.Age), df$dvarsme3, df$movie1_mov)
str(df_new)
colnames(df_new) = c("ID", "fd3", "Age", "dvars", "mov")
nrow(df_new) 

# Compute the analysis of variance for fd3
fd3.0 <- lm(fd3 ~ 1, data = df_new)
fd3.1<- lme(fd3 ~ 1, random= ~1|Age, data = df_new)
anova(fd3.1)
# numDF denDF  F-value p-value
# (Intercept)     1    92 190.6451  <.0001
#summary(fd1.lmer)
anova(fd3.1, fd3.0)
# Model df      AIC      BIC    logLik   Test      L.Ratio p-value
# fd3.1     1  3 19.34417 28.49374 -6.672084                            
# fd3.0     2  2 17.34417 23.44388 -6.672084 1 vs 2 3.454595e-08  0.9999


nrow(df_new) # 157
df_new <- na.omit(df_new) 

library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(df_new, aes(x=Age, y=fd3)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ #coord_cartesian(ylim=c(0,0.30)) +
  scale_y_continuous(limits = c(0,0.8), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
#plot+ stat_cor(method = "pearson", label.x = 14, label.y = 0.26)
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 0.8, size = 4.5)
plot.dvars

png("RawData_movie_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()

scatter.smooth(x=df_new$Age, y=df_new$fd3, main="fd3 ~ Age")  # scatterplot
df_new <- na.omit(df_new) 
cor(df_new$fd3, df_new$Age) 
#-0.2587283
cor.test(df_new$Age, df_new$fd3, method=c("pearson"))
# 
# Pearson's product-moment correlation
# 
# data:  df_new$Age and df_new$fd3
# t = -3.3347, df = 155, p-value = 0.001068
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
# -0.3991887 -0.1064023
# sample estimates:
# cor 
# -0.2587283 
cor.test(df_new$Age, df_new$fd3, method=c("spearman"),  exact=FALSE)
# Spearman's rank correlation rho
# 
# data:  df_new$Age and df_new$fd3
# S = 857250, p-value = 2.561e-05
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
# rho 
# -0.3291612 

# Compute the analysis of variance for dvars
dvars.0 <- lm(dvars ~ 1, data = df_new)
dvars.1<- lme(dvars ~ 1, random= ~1|Age, data = df_new)
anova(dvars.1)
# numDF denDF F-value p-value
# (Intercept)     1    92 12815.1  <.0001

anova(dvars.1, dvars.0 )
# Model df       AIC       BIC   logLik   Test      L.Ratio p-value
# dvars.1     1  3 -209.4772 -200.3277 107.7386                            
# dvars.0     2  2 -211.4772 -205.3775 107.7386 1 vs 2 4.200359e-09  0.9999       

nrow(df_new) # 156

plot = ggplot(df_new, aes(x=Age, y=dvars)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE) + # coord_cartesian(ylim=c(0.8,1.05)) +
  scale_y_continuous(limits = c(0.9,1.3), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean Dvars")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 1.3,  size = 4.5)
plot.dvars
#plot

png("RawData_movie_Dvars_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()


scatter.smooth(x=df_new$Age, y=df_new$dvars, main="dvars ~ Age")  # scatterplot
cor(df_new$dvars, df_new$Age) 
#-0.19028
cor.test(df_new$Age, df_new$dvars, method=c("pearson"))
# Pearson's product-moment correlation
# 
# data:  df_new$Age and df_new$dvars
# t = -2.4131, df = 155, p-value = 0.01699
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
# -0.33687745 -0.03467534
# sample estimates:
# cor 
# -0.19028 
cor.test(df_new$Age, df_new$dvars, method=c("spearman"),  exact=FALSE)
# Spearman's rank correlation rho
# 
# data:  df_new$Age and df_new$dvars
# S = 762320, p-value = 0.02255
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#        rho 
# -0.1819703 


# Compute the analysis of variance for percFrames
mov.0 <- lm(mov ~ 1, data = df_new)
mov.1 <- lmer(mov ~  (1 | Age), data = df_new)

#summary(fd1.lmer)
anova(mov.1, mov.0 )
# Models:
# mov.0: mov ~ 1
# mov.1: mov ~ (1 | Age)
# npar    AIC    BIC  logLik deviance Chisq Df Pr(>Chisq)
# mov.0    2 1182.8 1188.9 -589.41   1178.8                    
# mov.1    3 1184.8 1194.0 -589.41   1178.8     0  1          1
summary(mov.1)
# Random effects:
# Groups   Name        Variance Std.Dev.
# Age      (Intercept)   0.7467  0.8641 
# Residual             106.7652 10.3327   

scatter.smooth(x=df_new$Age, y=df_new$mov, main="mov ~ Age")  # scatterplot
cor(df_new$mov, df_new$Age) 
#0.2321109
cor.test(df_new$Age, df_new$mov, method=c("pearson"))

# Pearson's product-moment correlation
# 
# data:  df_new$Age and df_new$mov
# t = 2.9709, df = 155, p-value = 0.003443
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
# 0.07832033 0.37511101
# sample estimates:
# cor 
# 0.2321109 
cor.test(df_new$Age, df_new$mov, method=c("spearman"),  exact=FALSE)
# Spearman's rank correlation rho
# 
# data:  df_new$Age and df_new$mov
# S = 510050, p-value = 0.008559
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
# rho 
# 0.2091777 


#---------------------------------------------------------------------------
#------ QUANTIFY EFFECTS OF Age on  HEAD MOTION PARAMETERS: FD=0.5  --------
#---------------------------------------------------------------------------
# Merge CBIC and RU results for bold 1 (rest)
setwd("/Users/ss2569/Desktop/bold1_rest")
rest_CBIC <-read.csv(("CBIC.bold1.bstats.use.header.csv"),header=TRUE)
rest_RU <-read.csv(("RU.bold1.bstats.use.header.csv"),header=TRUE)

rest.FD05 = rbind(rest_CBIC, rest_RU)
head(rest.FD05)
str(rest.FD05)

# Creata dataframe with dvarsme or fd
rest.df = data.frame(rest.FD05$dvarsme, rest.FD05$SubjectID)
colnames(rest.df) <- c("dvarsme", "ID")
head(rest.df)

# rest.df = data.frame(rest.FD05$fd, rest.FD05$SubjectID)
# colnames(rest.df) <- c("fd", "ID")
# head(rest.df)

rest.df$age[rest.df$ID=="sub-NDARAE012DGA"]<-6.9
rest.df$age[rest.df$ID=="sub-NDARAG340ERT"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARAV610EY3"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARBE123PWH"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARBG188RA5"]<-12.9
rest.df$age[rest.df$ID=="sub-NDARBK082PDD"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARBK638HLZ"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARBU928LV0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARCA153NKE"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARCA690EBC"]<-12.3
rest.df$age[rest.df$ID=="sub-NDARCF052AE0"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARCG159AAP"]<-10
rest.df$age[rest.df$ID=="sub-NDARCG808HDJ"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARCL590LPD"]<-12
rest.df$age[rest.df$ID=="sub-NDARCM135DVC"]<-7.8
rest.df$age[rest.df$ID=="sub-NDARCM302VJ1"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARCR582GKJ"]<-15.6
rest.df$age[rest.df$ID=="sub-NDARCU118LMX"]<-9.2
rest.df$age[rest.df$ID=="sub-NDARCW933FD5"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARCW963FP9"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARDC704GKW"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARDH086ZKK"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARDL511UND"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARDR067YMC"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARDV245WJG"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARDY150ZP9"]<-12.4
rest.df$age[rest.df$ID=="sub-NDAREC964CRA"]<-8.4
rest.df$age[rest.df$ID=="sub-NDAREE675XRY"]<-11.5
rest.df$age[rest.df$ID=="sub-NDAREK801BPB"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARFG851ZNZ"]<-15.9
rest.df$age[rest.df$ID=="sub-NDARFM619GTV"]<-16.4
rest.df$age[rest.df$ID=="sub-NDARFM749LF3"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARFV780ABD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARFW972KFQ"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARFY009MNL"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARGB000CW8"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARGB441VVD"]<-19.5
rest.df$age[rest.df$ID=="sub-NDARGE536BGD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARGJ395FKP"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARGK041TPB"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARGL800LDW"]<-5.2
rest.df$age[rest.df$ID=="sub-NDARGM196JMM"]<-9.1
rest.df$age[rest.df$ID=="sub-NDARGX443CEU"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARGZ038DRL"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARHB764VZ2"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARHC825ZFZ"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARHD931FNA"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARHR372GJ7"]<-14.9
rest.df$age[rest.df$ID=="sub-NDARHU896TWV"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARHW270BD0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARHX963YU1"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARJC010YYF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARJE686DJL"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARJF517HC8"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARJL303FKR"]<-13.5
rest.df$age[rest.df$ID=="sub-NDARJP444DZM"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARJV268PNW"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARJV377HG4"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARJX258XF0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARJZ679KXJ"]<-13.2
rest.df$age[rest.df$ID=="sub-NDARKF909WM5"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARKN509RP9"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARKP815KPZ"]<-6.3
rest.df$age[rest.df$ID=="sub-NDARKY667THK"]<-18.1
rest.df$age[rest.df$ID=="sub-NDARLF446MT5"]<-9
rest.df$age[rest.df$ID=="sub-NDARLL720BGU"]<-6.6
rest.df$age[rest.df$ID=="sub-NDARLM196YRG"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARLR030EW6"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARLY483UNZ"]<-15.5
rest.df$age[rest.df$ID=="sub-NDARLZ701LJ3"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARMA449JDZ"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARMA449YB6"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARMH249AWF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARMK825WAX"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARMM137PT6"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARMT784NED"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARMU053YEU"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARMV319CAT"]<-20.5
rest.df$age[rest.df$ID=="sub-NDARMV605LGH"]<-14.4
rest.df$age[rest.df$ID=="sub-NDARMW178UDD"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARND348HB3"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARNE758RD6"]<-11
rest.df$age[rest.df$ID=="sub-NDARNF873FCV"]<-17.1
rest.df$age[rest.df$ID=="sub-NDARNH147WGN"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARNL134VF0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARNR734JZH"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARNT541VT2"]<-13.9
rest.df$age[rest.df$ID=="sub-NDARPC817XZ5"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARPE056ACA"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARPF937BDQ"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARPL215MTH"]<-10.3
rest.df$age[rest.df$ID=="sub-NDARPW577WJ7"]<-9.9
rest.df$age[rest.df$ID=="sub-NDARPW786GC4"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARRC295CHW"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARRD326KB9"]<-13
rest.df$age[rest.df$ID=="sub-NDARRG199RU4"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARRJ989YPA"]<-18.3
rest.df$age[rest.df$ID=="sub-NDARRK213WCF"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARRK882CLT"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARRP818DWL"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARRU979UBW"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARRV480PU1"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARRW680PHD"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARRW940BL6"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARRY006EMB"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARRY280KNW"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARTE785ZMJ"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARTG679NKQ"]<-16.7
rest.df$age[rest.df$ID=="sub-NDARTH473LF8"]<-11.4
rest.df$age[rest.df$ID=="sub-NDARTK933KL9"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARTU777GVV"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARTW889JN9"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARTX659HAF"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARUC851WHU"]<-17.7
rest.df$age[rest.df$ID=="sub-NDARUG323DM3"]<-6.5
rest.df$age[rest.df$ID=="sub-NDARUJ779NM0"]<-11.5
rest.df$age[rest.df$ID=="sub-NDARUL456EER"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARUM791WPF"]<-20.3
rest.df$age[rest.df$ID=="sub-NDARUP249AMD"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARUR987CDM"]<-12.7
rest.df$age[rest.df$ID=="sub-NDARUT470BM4"]<-15
rest.df$age[rest.df$ID=="sub-NDARUV041YCY"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARUW816MP3"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARVB151GXF"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARVC195NLH"]<-17
rest.df$age[rest.df$ID=="sub-NDARVC711ZK0"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARVT488RXJ"]<-17.6
rest.df$age[rest.df$ID=="sub-NDARWA622HHZ"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARWG798MJG"]<-13.6
rest.df$age[rest.df$ID=="sub-NDARWH725TXP"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARWN523GVF"]<-10.5
rest.df$age[rest.df$ID=="sub-NDARWP595TE6"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARWR247CE1"]<-16.5
rest.df$age[rest.df$ID=="sub-NDARWR678HLF"]<-16.1
rest.df$age[rest.df$ID=="sub-NDARXB692PXC"]<-5.9
rest.df$age[rest.df$ID=="sub-NDARXD502MC1"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARXE193CZ1"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXF203DCD"]<-13.8
rest.df$age[rest.df$ID=="sub-NDARXH597ML1"]<-10.9
rest.df$age[rest.df$ID=="sub-NDARXR346UT5"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARXR637JER"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARXU018RGY"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARXV294YRJ"]<-17.2
rest.df$age[rest.df$ID=="sub-NDARXY532ZTT"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXZ902NFM"]<-11.1
rest.df$age[rest.df$ID=="sub-NDARYA503XVQ"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARYA955CY1"]<-15.4
rest.df$age[rest.df$ID=="sub-NDARYH697TPA"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARYL124VM6"]<-5.8
rest.df$age[rest.df$ID=="sub-NDARYL758JGG"]<-14.6
rest.df$age[rest.df$ID=="sub-NDARYM277DEA"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARYR829KD8"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARYU120NDA"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARZE963MEU"]<-15.3
rest.df$age[rest.df$ID=="sub-NDARZJ016GL0"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARZM903TNL"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(rest.df, file = "dvarsme_FD05_RU_CBIC_bold1.bstats.use.header.csv")
tail(rest.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(rest.df)

# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
library(plyr)
mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
                     "MeanDvars" = mean(dvarsme))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "Dvars_means_FD05_RU_CBIC_bold1.bstats.use.header.csv")

# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# library(plyr)
# mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
#                      "MeanFD" = mean(fd))
# head(mean.bySubj, 44)
# str(mean.bySubj)
# #write.csv(mean.bySubj, file = "FD_means_FD05_RU_CBIC_bold1.bstats.use.header.csv")
# 


# Merge CBIC And RU results for bold 6 (movie)
setwd("/Users/ss2569/Desktop/bold6_movie")
movie_CBIC <-read.csv(("CBIC.bold6.bstats.use.header.csv"),header=TRUE)
movie_RU <-read.csv(("RU.bold6.bstats.use.header.csv"),header=TRUE)
movie.FD05 = rbind(movie_CBIC, movie_RU)
head(movie.FD05)
str(movie.FD05)

movie.df = data.frame(movie.FD05$dvarsme, movie.FD05$SubjectID)
colnames(movie.df) <- c("dvarsme", "ID")
head(movie.df)

# movie.df = data.frame(movie.FD05$fd, movie.FD05$SubjectID)
# colnames(movie.df) <- c("fd", "ID")
# head(movie.df)

movie.df$age[movie.df$ID=="sub-NDARAE012DGA"]<-6.9
movie.df$age[movie.df$ID=="sub-NDARAG340ERT"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARAV610EY3"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARBE123PWH"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARBG188RA5"]<-12.9
movie.df$age[movie.df$ID=="sub-NDARBK082PDD"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARBK638HLZ"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARBU928LV0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARCA153NKE"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARCA690EBC"]<-12.3
movie.df$age[movie.df$ID=="sub-NDARCF052AE0"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARCG159AAP"]<-10
movie.df$age[movie.df$ID=="sub-NDARCG808HDJ"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARCL590LPD"]<-12
movie.df$age[movie.df$ID=="sub-NDARCM135DVC"]<-7.8
movie.df$age[movie.df$ID=="sub-NDARCM302VJ1"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARCR582GKJ"]<-15.6
movie.df$age[movie.df$ID=="sub-NDARCU118LMX"]<-9.2
movie.df$age[movie.df$ID=="sub-NDARCW933FD5"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARCW963FP9"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARDC704GKW"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARDH086ZKK"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARDL511UND"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARDR067YMC"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARDV245WJG"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARDY150ZP9"]<-12.4
movie.df$age[movie.df$ID=="sub-NDAREC964CRA"]<-8.4
movie.df$age[movie.df$ID=="sub-NDAREE675XRY"]<-11.5
movie.df$age[movie.df$ID=="sub-NDAREK801BPB"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARFG851ZNZ"]<-15.9
movie.df$age[movie.df$ID=="sub-NDARFM619GTV"]<-16.4
movie.df$age[movie.df$ID=="sub-NDARFM749LF3"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARFV780ABD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARFW972KFQ"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARFY009MNL"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARGB000CW8"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARGB441VVD"]<-19.5
movie.df$age[movie.df$ID=="sub-NDARGE536BGD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARGJ395FKP"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARGK041TPB"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARGL800LDW"]<-5.2
movie.df$age[movie.df$ID=="sub-NDARGM196JMM"]<-9.1
movie.df$age[movie.df$ID=="sub-NDARGX443CEU"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARGZ038DRL"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARHB764VZ2"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARHC825ZFZ"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARHD931FNA"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARHR372GJ7"]<-14.9
movie.df$age[movie.df$ID=="sub-NDARHU896TWV"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARHW270BD0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARHX963YU1"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARJC010YYF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARJE686DJL"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARJF517HC8"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARJL303FKR"]<-13.5
movie.df$age[movie.df$ID=="sub-NDARJP444DZM"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARJV268PNW"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARJV377HG4"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARJX258XF0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARJZ679KXJ"]<-13.2
movie.df$age[movie.df$ID=="sub-NDARKF909WM5"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARKN509RP9"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARKP815KPZ"]<-6.3
movie.df$age[movie.df$ID=="sub-NDARKY667THK"]<-18.1
movie.df$age[movie.df$ID=="sub-NDARLF446MT5"]<-9
movie.df$age[movie.df$ID=="sub-NDARLL720BGU"]<-6.6
movie.df$age[movie.df$ID=="sub-NDARLM196YRG"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARLR030EW6"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARLY483UNZ"]<-15.5
movie.df$age[movie.df$ID=="sub-NDARLZ701LJ3"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARMA449JDZ"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARMA449YB6"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARMH249AWF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARMK825WAX"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARMM137PT6"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARMT784NED"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARMU053YEU"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARMV319CAT"]<-20.5
movie.df$age[movie.df$ID=="sub-NDARMV605LGH"]<-14.4
movie.df$age[movie.df$ID=="sub-NDARMW178UDD"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARND348HB3"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARNE758RD6"]<-11
movie.df$age[movie.df$ID=="sub-NDARNF873FCV"]<-17.1
movie.df$age[movie.df$ID=="sub-NDARNH147WGN"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARNL134VF0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARNR734JZH"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARNT541VT2"]<-13.9
movie.df$age[movie.df$ID=="sub-NDARPC817XZ5"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARPE056ACA"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARPF937BDQ"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARPL215MTH"]<-10.3
movie.df$age[movie.df$ID=="sub-NDARPW577WJ7"]<-9.9
movie.df$age[movie.df$ID=="sub-NDARPW786GC4"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARRC295CHW"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARRD326KB9"]<-13
movie.df$age[movie.df$ID=="sub-NDARRG199RU4"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARRJ989YPA"]<-18.3
movie.df$age[movie.df$ID=="sub-NDARRK213WCF"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARRK882CLT"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARRP818DWL"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARRU979UBW"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARRV480PU1"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARRW680PHD"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARRW940BL6"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARRY006EMB"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARRY280KNW"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARTE785ZMJ"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARTG679NKQ"]<-16.7
movie.df$age[movie.df$ID=="sub-NDARTH473LF8"]<-11.4
movie.df$age[movie.df$ID=="sub-NDARTK933KL9"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARTU777GVV"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARTW889JN9"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARTX659HAF"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARUC851WHU"]<-17.7
movie.df$age[movie.df$ID=="sub-NDARUG323DM3"]<-6.5
movie.df$age[movie.df$ID=="sub-NDARUJ779NM0"]<-11.5
movie.df$age[movie.df$ID=="sub-NDARUL456EER"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARUM791WPF"]<-20.3
movie.df$age[movie.df$ID=="sub-NDARUP249AMD"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARUR987CDM"]<-12.7
movie.df$age[movie.df$ID=="sub-NDARUT470BM4"]<-15
movie.df$age[movie.df$ID=="sub-NDARUV041YCY"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARUW816MP3"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARVB151GXF"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARVC195NLH"]<-17
movie.df$age[movie.df$ID=="sub-NDARVC711ZK0"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARVT488RXJ"]<-17.6
movie.df$age[movie.df$ID=="sub-NDARWA622HHZ"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARWG798MJG"]<-13.6
movie.df$age[movie.df$ID=="sub-NDARWH725TXP"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARWN523GVF"]<-10.5
movie.df$age[movie.df$ID=="sub-NDARWP595TE6"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARWR247CE1"]<-16.5
movie.df$age[movie.df$ID=="sub-NDARWR678HLF"]<-16.1
movie.df$age[movie.df$ID=="sub-NDARXB692PXC"]<-5.9
movie.df$age[movie.df$ID=="sub-NDARXD502MC1"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARXE193CZ1"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXF203DCD"]<-13.8
movie.df$age[movie.df$ID=="sub-NDARXH597ML1"]<-10.9
movie.df$age[movie.df$ID=="sub-NDARXR346UT5"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARXR637JER"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARXU018RGY"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARXV294YRJ"]<-17.2
movie.df$age[movie.df$ID=="sub-NDARXY532ZTT"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXZ902NFM"]<-11.1
movie.df$age[movie.df$ID=="sub-NDARYA503XVQ"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARYA955CY1"]<-15.4
movie.df$age[movie.df$ID=="sub-NDARYH697TPA"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARYL124VM6"]<-5.8
movie.df$age[movie.df$ID=="sub-NDARYL758JGG"]<-14.6
movie.df$age[movie.df$ID=="sub-NDARYM277DEA"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARYR829KD8"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARYU120NDA"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARZE963MEU"]<-15.3
movie.df$age[movie.df$ID=="sub-NDARZJ016GL0"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARZM903TNL"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(movie.df, file = "dvarsme_FD05_RU_CBIC_bold6.bstats.use.header.csv")
tail(movie.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(movie.df)

# use ddply() to calculate FC means for each subject, averaging over Networks for both movie and movie
library(plyr)
mean.bySubj <- ddply(movie.df, .(ID, age), summarise,
                     "MeanDvars" = mean(dvarsme))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "Dvars_means_FD05_RU_CBIC_bold6.bstats.use.header.csv")


# ---------------- Regression with Rest data, FD=0.5 ----------------------------
# --- FD=0.5
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.fd.05 <- read.csv(("FD_means_scrub05_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.fd.05)
library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(rest.fd.05, aes(x=age, y=MeanFD)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(0,0.3), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
 theme_classic(base_size = 25)#+ theme_classic()
#plot+ stat_cor(method = "pearson", label.x = 14, label.y = 0.26)
plot.final = plot + stat_cor(method = "pearson", label.x = 10, label.y = 0.3,  size = 4.5)
plot.final

png("FD05_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.final
dev.off()


scatter.smooth(x=rest.fd.05$age, y=rest.fd.05$MeanFD, main="fd ~ Age")  # scatterplot
cor(rest.fd.05$age, rest.fd.05$MeanFD) 
-0.4550476

cor.test(rest.fd.05$age, rest.fd.05$MeanFD, method=c("pearson"))
#data:  rest.fd.05$age and rest.fd.05$fd
# t = -6.3622, df = 155, p-value = 2.132e-09
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   -0.5709870 -0.3213119
# sample estimates:
#   cor 
# -0.4550476 

cor.test(rest.fd.05$age, rest.fd.05$MeanFD, method=c("spearman"))
# data:  rest.fd.05$age and rest.fd.05$fd
# S = 957990, p-value = 1.175e-10
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# -0.4853602 


# --- DVARSME
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.dvarsme.05 <- read.csv(("Dvars_means_scrub05_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.dvarsme.05)

plot = ggplot(rest.dvarsme.05, aes(x=age, y=MeanDvars)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE) + 
  scale_y_continuous(limits = c(0.8,1.1), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean Dvars")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 1.1,  size = 4.5)
plot.dvars
#plot

png("FD05_Rest_Dvars_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()


scatter.smooth(x=rest.dvarsme.05$age, y=rest.dvarsme.05$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(rest.dvarsme.05$age, rest.dvarsme.05$MeanDvars) 
# 0.1802244

cor.test(rest.dvarsme.05$age, rest.dvarsme.05$MeanDvars, method=c("pearson"))
# data:  rest.dvarsme.05$age and rest.dvarsme.05$dvarsme
# t = 2.2811, df = 155, p-value = 0.0239
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   0.02427149 0.32761403
# sample estimates:
#   cor 
# 0.1802244 

cor.test(rest.dvarsme.05$age, rest.dvarsme.05$MeanDvars, method=c("spearman"),  exact=FALSE)
# Spearman's rank correlation rho
# 
# data:  rest.dvarsme.05$age and rest.dvarsme.05$MeanDvars
# S = 488320, p-value = 0.002179
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
# rho 
# 0.24286 


# ---------------- Regression with Movie data, FD=0.5 ----------------------------
# --- FD=0.5
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.fd.05 <- read.csv(("FD_means_FD05_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.fd.05)

library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(movie.fd.05, aes(x=age, y=MeanFD)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ #coord_cartesian(ylim=c(0,0.30)) +
  scale_y_continuous(limits = c(0,0.3), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
#plot+ stat_cor(method = "pearson", label.x = 14, label.y = 0.26)
plot.final = plot + stat_cor(method = "spearman", label.x = 12, label.y = 0.3, size = 4.5)
plot.final

png("FD05_movie_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.final
dev.off()

scatter.smooth(x=movie.fd.05$age, y=movie.fd.05$MeanFD, main="fd ~ Age")  # scatterplot
cor(movie.fd.05$age, movie.fd.05$MeanFD) 
-0.3509278

cor.test(movie.fd.05$age, movie.fd.05$MeanFD, method=c("pearson"))
# data:  movie.fd.05$age and movie.fd.05$MeanFD
# t = -4.6657, df = 155, p-value = 6.602e-06
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   -0.4811194 -0.2055907
# sample estimates:
#   cor 
# -0.3509278 

cor.test(movie.fd.05$age, movie.fd.05$MeanFD, method=c("spearman"),  exact=FALSE)
# data:  movie.fd.05$age and movie.fd.05$MeanFD
# S = 876730, p-value = 3.799e-06
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# -0.359358 


# --- DVARSME
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.dvarsme.05 <- read.csv(("Dvars_means_FD05_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.dvarsme.05)

plot = ggplot(movie.dvarsme.05, aes(x=age, y=MeanDvars)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE) + # coord_cartesian(ylim=c(0.8,1.05)) +
  scale_y_continuous(limits = c(0.8,1.1), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean Dvars")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 1.1,  size = 4.5)
plot.dvars
#plot

png("FD05_movie_Dvars_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()


scatter.smooth(x=movie.dvarsme.05$age, y=movie.dvarsme.05$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(movie.dvarsme.05$age, movie.dvarsme.05$MeanDvars) 
# 0.2186896

cor.test(movie.dvarsme.05$age, movie.dvarsme.05$MeanDvars, method=c("pearson"))
# data:  movie.dvarsme.05$age and movie.dvarsme.05$MeanDvars
# t = 2.7902, df = 155, p-value = 0.005929
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   0.06425246 0.36289668
# sample estimates:
#   cor 
# 0.2186896 

cor.test(movie.dvarsme.05$age, movie.dvarsme.05$MeanDvars, method=c("spearman"),  exact=FALSE)
# data:  movie.dvarsme.05$age and movie.dvarsme.05$MeanDvars
# S = 485520, p-value = 0.0018
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.2472066 

#---------------------------------------------------------------------------
#------ QUANTIFY EFFECTS OF Age on  HEAD MOTION PARAMETERS: FD=0.25  --------
#---------------------------------------------------------------------------
# Merge CBIC and RU results for bold 1 (rest)
setwd("/Users/ss2569/Desktop/bold1_rest")
rest_CBIC <-read.csv(("CBIC.scrub25_bold1.bstats.use.header.csv"),header=TRUE)
rest_RU <-read.csv(("RU.scrub25_bold1.bstats.use.header.csv"),header=TRUE)
rest.FD025 = rbind(rest_CBIC, rest_RU)
head(rest.FD025)
str(rest.FD025)

# rest.df = data.frame(rest.FD025$dvarsme, rest.FD025$SubjectID)
# colnames(rest.df) <- c("dvarsme", "ID")
# head(rest.df)

rest.df = data.frame(rest.FD025$fd, rest.FD025$SubjectID)
colnames(rest.df) <- c("fd", "ID")
head(rest.df)

rest.df$age[rest.df$ID=="sub-NDARAE012DGA"]<-6.9
rest.df$age[rest.df$ID=="sub-NDARAG340ERT"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARAV610EY3"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARBE123PWH"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARBG188RA5"]<-12.9
rest.df$age[rest.df$ID=="sub-NDARBK082PDD"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARBK638HLZ"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARBU928LV0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARCA153NKE"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARCA690EBC"]<-12.3
rest.df$age[rest.df$ID=="sub-NDARCF052AE0"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARCG159AAP"]<-10
rest.df$age[rest.df$ID=="sub-NDARCG808HDJ"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARCL590LPD"]<-12
rest.df$age[rest.df$ID=="sub-NDARCM135DVC"]<-7.8
rest.df$age[rest.df$ID=="sub-NDARCM302VJ1"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARCR582GKJ"]<-15.6
rest.df$age[rest.df$ID=="sub-NDARCU118LMX"]<-9.2
rest.df$age[rest.df$ID=="sub-NDARCW933FD5"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARCW963FP9"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARDC704GKW"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARDH086ZKK"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARDL511UND"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARDR067YMC"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARDV245WJG"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARDY150ZP9"]<-12.4
rest.df$age[rest.df$ID=="sub-NDAREC964CRA"]<-8.4
rest.df$age[rest.df$ID=="sub-NDAREE675XRY"]<-11.5
rest.df$age[rest.df$ID=="sub-NDAREK801BPB"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARFG851ZNZ"]<-15.9
rest.df$age[rest.df$ID=="sub-NDARFM619GTV"]<-16.4
rest.df$age[rest.df$ID=="sub-NDARFM749LF3"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARFV780ABD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARFW972KFQ"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARFY009MNL"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARGB000CW8"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARGB441VVD"]<-19.5
rest.df$age[rest.df$ID=="sub-NDARGE536BGD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARGJ395FKP"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARGK041TPB"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARGL800LDW"]<-5.2
rest.df$age[rest.df$ID=="sub-NDARGM196JMM"]<-9.1
rest.df$age[rest.df$ID=="sub-NDARGX443CEU"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARGZ038DRL"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARHB764VZ2"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARHC825ZFZ"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARHD931FNA"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARHR372GJ7"]<-14.9
rest.df$age[rest.df$ID=="sub-NDARHU896TWV"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARHW270BD0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARHX963YU1"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARJC010YYF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARJE686DJL"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARJF517HC8"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARJL303FKR"]<-13.5
rest.df$age[rest.df$ID=="sub-NDARJP444DZM"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARJV268PNW"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARJV377HG4"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARJX258XF0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARJZ679KXJ"]<-13.2
rest.df$age[rest.df$ID=="sub-NDARKF909WM5"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARKN509RP9"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARKP815KPZ"]<-6.3
rest.df$age[rest.df$ID=="sub-NDARKY667THK"]<-18.1
rest.df$age[rest.df$ID=="sub-NDARLF446MT5"]<-9
rest.df$age[rest.df$ID=="sub-NDARLL720BGU"]<-6.6
rest.df$age[rest.df$ID=="sub-NDARLM196YRG"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARLR030EW6"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARLY483UNZ"]<-15.5
rest.df$age[rest.df$ID=="sub-NDARLZ701LJ3"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARMA449JDZ"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARMA449YB6"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARMH249AWF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARMK825WAX"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARMM137PT6"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARMT784NED"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARMU053YEU"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARMV319CAT"]<-20.5
rest.df$age[rest.df$ID=="sub-NDARMV605LGH"]<-14.4
rest.df$age[rest.df$ID=="sub-NDARMW178UDD"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARND348HB3"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARNE758RD6"]<-11
rest.df$age[rest.df$ID=="sub-NDARNF873FCV"]<-17.1
rest.df$age[rest.df$ID=="sub-NDARNH147WGN"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARNL134VF0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARNR734JZH"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARNT541VT2"]<-13.9
rest.df$age[rest.df$ID=="sub-NDARPC817XZ5"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARPE056ACA"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARPF937BDQ"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARPL215MTH"]<-10.3
rest.df$age[rest.df$ID=="sub-NDARPW577WJ7"]<-9.9
rest.df$age[rest.df$ID=="sub-NDARPW786GC4"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARRC295CHW"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARRD326KB9"]<-13
rest.df$age[rest.df$ID=="sub-NDARRG199RU4"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARRJ989YPA"]<-18.3
rest.df$age[rest.df$ID=="sub-NDARRK213WCF"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARRK882CLT"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARRP818DWL"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARRU979UBW"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARRV480PU1"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARRW680PHD"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARRW940BL6"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARRY006EMB"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARRY280KNW"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARTE785ZMJ"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARTG679NKQ"]<-16.7
rest.df$age[rest.df$ID=="sub-NDARTH473LF8"]<-11.4
rest.df$age[rest.df$ID=="sub-NDARTK933KL9"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARTU777GVV"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARTW889JN9"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARTX659HAF"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARUC851WHU"]<-17.7
rest.df$age[rest.df$ID=="sub-NDARUG323DM3"]<-6.5
rest.df$age[rest.df$ID=="sub-NDARUJ779NM0"]<-11.5
rest.df$age[rest.df$ID=="sub-NDARUL456EER"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARUM791WPF"]<-20.3
rest.df$age[rest.df$ID=="sub-NDARUP249AMD"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARUR987CDM"]<-12.7
rest.df$age[rest.df$ID=="sub-NDARUT470BM4"]<-15
rest.df$age[rest.df$ID=="sub-NDARUV041YCY"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARUW816MP3"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARVB151GXF"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARVC195NLH"]<-17
rest.df$age[rest.df$ID=="sub-NDARVC711ZK0"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARVT488RXJ"]<-17.6
rest.df$age[rest.df$ID=="sub-NDARWA622HHZ"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARWG798MJG"]<-13.6
rest.df$age[rest.df$ID=="sub-NDARWH725TXP"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARWN523GVF"]<-10.5
rest.df$age[rest.df$ID=="sub-NDARWP595TE6"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARWR247CE1"]<-16.5
rest.df$age[rest.df$ID=="sub-NDARWR678HLF"]<-16.1
rest.df$age[rest.df$ID=="sub-NDARXB692PXC"]<-5.9
rest.df$age[rest.df$ID=="sub-NDARXD502MC1"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARXE193CZ1"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXF203DCD"]<-13.8
rest.df$age[rest.df$ID=="sub-NDARXH597ML1"]<-10.9
rest.df$age[rest.df$ID=="sub-NDARXR346UT5"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARXR637JER"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARXU018RGY"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARXV294YRJ"]<-17.2
rest.df$age[rest.df$ID=="sub-NDARXY532ZTT"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXZ902NFM"]<-11.1
rest.df$age[rest.df$ID=="sub-NDARYA503XVQ"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARYA955CY1"]<-15.4
rest.df$age[rest.df$ID=="sub-NDARYH697TPA"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARYL124VM6"]<-5.8
rest.df$age[rest.df$ID=="sub-NDARYL758JGG"]<-14.6
rest.df$age[rest.df$ID=="sub-NDARYM277DEA"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARYR829KD8"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARYU120NDA"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARZE963MEU"]<-15.3
rest.df$age[rest.df$ID=="sub-NDARZJ016GL0"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARZM903TNL"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(rest.df, file = "FD_RU_CBIC_FD025_bold1.bstats.use.header.csv")
tail(rest.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(rest.df)

# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
                     "MeanFD" = mean(fd))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "FD_means_FD025_RU_CBIC_bold1.bstats.use.header.csv")


# Merge CBIC And RU results for bold 6 (movie)
setwd("/Users/ss2569/Desktop/bold6_movie")
movie_CBIC <-read.csv(("CBIC.scrub25_bold6.bstats.use.header.csv"),header=TRUE)
movie_RU <-read.csv(("RU.scrub25_bold6.bstats.use.header.csv"),header=TRUE)
movie.FD025 = rbind(movie_CBIC, movie_RU)
head(movie.FD025)
str(movie.FD025)

# movie.df = data.frame(movie.FD025$dvarsme, movie.FD025$SubjectID)
# colnames(movie.df) <- c("dvarsme", "ID")
# head(movie.df)

movie.df = data.frame(movie.FD025$fd, movie.FD025$SubjectID)
colnames(movie.df) <- c("fd", "ID")
head(movie.df)

movie.df$age[movie.df$ID=="sub-NDARAE012DGA"]<-6.9
movie.df$age[movie.df$ID=="sub-NDARAG340ERT"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARAV610EY3"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARBE123PWH"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARBG188RA5"]<-12.9
movie.df$age[movie.df$ID=="sub-NDARBK082PDD"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARBK638HLZ"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARBU928LV0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARCA153NKE"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARCA690EBC"]<-12.3
movie.df$age[movie.df$ID=="sub-NDARCF052AE0"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARCG159AAP"]<-10
movie.df$age[movie.df$ID=="sub-NDARCG808HDJ"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARCL590LPD"]<-12
movie.df$age[movie.df$ID=="sub-NDARCM135DVC"]<-7.8
movie.df$age[movie.df$ID=="sub-NDARCM302VJ1"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARCR582GKJ"]<-15.6
movie.df$age[movie.df$ID=="sub-NDARCU118LMX"]<-9.2
movie.df$age[movie.df$ID=="sub-NDARCW933FD5"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARCW963FP9"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARDC704GKW"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARDH086ZKK"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARDL511UND"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARDR067YMC"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARDV245WJG"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARDY150ZP9"]<-12.4
movie.df$age[movie.df$ID=="sub-NDAREC964CRA"]<-8.4
movie.df$age[movie.df$ID=="sub-NDAREE675XRY"]<-11.5
movie.df$age[movie.df$ID=="sub-NDAREK801BPB"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARFG851ZNZ"]<-15.9
movie.df$age[movie.df$ID=="sub-NDARFM619GTV"]<-16.4
movie.df$age[movie.df$ID=="sub-NDARFM749LF3"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARFV780ABD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARFW972KFQ"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARFY009MNL"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARGB000CW8"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARGB441VVD"]<-19.5
movie.df$age[movie.df$ID=="sub-NDARGE536BGD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARGJ395FKP"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARGK041TPB"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARGL800LDW"]<-5.2
movie.df$age[movie.df$ID=="sub-NDARGM196JMM"]<-9.1
movie.df$age[movie.df$ID=="sub-NDARGX443CEU"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARGZ038DRL"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARHB764VZ2"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARHC825ZFZ"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARHD931FNA"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARHR372GJ7"]<-14.9
movie.df$age[movie.df$ID=="sub-NDARHU896TWV"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARHW270BD0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARHX963YU1"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARJC010YYF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARJE686DJL"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARJF517HC8"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARJL303FKR"]<-13.5
movie.df$age[movie.df$ID=="sub-NDARJP444DZM"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARJV268PNW"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARJV377HG4"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARJX258XF0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARJZ679KXJ"]<-13.2
movie.df$age[movie.df$ID=="sub-NDARKF909WM5"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARKN509RP9"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARKP815KPZ"]<-6.3
movie.df$age[movie.df$ID=="sub-NDARKY667THK"]<-18.1
movie.df$age[movie.df$ID=="sub-NDARLF446MT5"]<-9
movie.df$age[movie.df$ID=="sub-NDARLL720BGU"]<-6.6
movie.df$age[movie.df$ID=="sub-NDARLM196YRG"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARLR030EW6"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARLY483UNZ"]<-15.5
movie.df$age[movie.df$ID=="sub-NDARLZ701LJ3"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARMA449JDZ"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARMA449YB6"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARMH249AWF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARMK825WAX"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARMM137PT6"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARMT784NED"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARMU053YEU"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARMV319CAT"]<-20.5
movie.df$age[movie.df$ID=="sub-NDARMV605LGH"]<-14.4
movie.df$age[movie.df$ID=="sub-NDARMW178UDD"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARND348HB3"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARNE758RD6"]<-11
movie.df$age[movie.df$ID=="sub-NDARNF873FCV"]<-17.1
movie.df$age[movie.df$ID=="sub-NDARNH147WGN"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARNL134VF0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARNR734JZH"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARNT541VT2"]<-13.9
movie.df$age[movie.df$ID=="sub-NDARPC817XZ5"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARPE056ACA"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARPF937BDQ"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARPL215MTH"]<-10.3
movie.df$age[movie.df$ID=="sub-NDARPW577WJ7"]<-9.9
movie.df$age[movie.df$ID=="sub-NDARPW786GC4"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARRC295CHW"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARRD326KB9"]<-13
movie.df$age[movie.df$ID=="sub-NDARRG199RU4"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARRJ989YPA"]<-18.3
movie.df$age[movie.df$ID=="sub-NDARRK213WCF"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARRK882CLT"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARRP818DWL"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARRU979UBW"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARRV480PU1"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARRW680PHD"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARRW940BL6"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARRY006EMB"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARRY280KNW"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARTE785ZMJ"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARTG679NKQ"]<-16.7
movie.df$age[movie.df$ID=="sub-NDARTH473LF8"]<-11.4
movie.df$age[movie.df$ID=="sub-NDARTK933KL9"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARTU777GVV"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARTW889JN9"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARTX659HAF"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARUC851WHU"]<-17.7
movie.df$age[movie.df$ID=="sub-NDARUG323DM3"]<-6.5
movie.df$age[movie.df$ID=="sub-NDARUJ779NM0"]<-11.5
movie.df$age[movie.df$ID=="sub-NDARUL456EER"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARUM791WPF"]<-20.3
movie.df$age[movie.df$ID=="sub-NDARUP249AMD"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARUR987CDM"]<-12.7
movie.df$age[movie.df$ID=="sub-NDARUT470BM4"]<-15
movie.df$age[movie.df$ID=="sub-NDARUV041YCY"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARUW816MP3"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARVB151GXF"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARVC195NLH"]<-17
movie.df$age[movie.df$ID=="sub-NDARVC711ZK0"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARVT488RXJ"]<-17.6
movie.df$age[movie.df$ID=="sub-NDARWA622HHZ"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARWG798MJG"]<-13.6
movie.df$age[movie.df$ID=="sub-NDARWH725TXP"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARWN523GVF"]<-10.5
movie.df$age[movie.df$ID=="sub-NDARWP595TE6"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARWR247CE1"]<-16.5
movie.df$age[movie.df$ID=="sub-NDARWR678HLF"]<-16.1
movie.df$age[movie.df$ID=="sub-NDARXB692PXC"]<-5.9
movie.df$age[movie.df$ID=="sub-NDARXD502MC1"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARXE193CZ1"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXF203DCD"]<-13.8
movie.df$age[movie.df$ID=="sub-NDARXH597ML1"]<-10.9
movie.df$age[movie.df$ID=="sub-NDARXR346UT5"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARXR637JER"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARXU018RGY"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARXV294YRJ"]<-17.2
movie.df$age[movie.df$ID=="sub-NDARXY532ZTT"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXZ902NFM"]<-11.1
movie.df$age[movie.df$ID=="sub-NDARYA503XVQ"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARYA955CY1"]<-15.4
movie.df$age[movie.df$ID=="sub-NDARYH697TPA"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARYL124VM6"]<-5.8
movie.df$age[movie.df$ID=="sub-NDARYL758JGG"]<-14.6
movie.df$age[movie.df$ID=="sub-NDARYM277DEA"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARYR829KD8"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARYU120NDA"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARZE963MEU"]<-15.3
movie.df$age[movie.df$ID=="sub-NDARZJ016GL0"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARZM903TNL"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(movie.df, file = "FD_RU_CBIC_FD025_bold6.bstats.use.header.csv")
tail(movie.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(movie.df)

# use ddply() to calculate FC means for each subject, averaging over Networks for both movie and movie
mean.bySubj <- ddply(movie.df, .(ID, age), summarise,
                     "MeanFD" = mean(fd))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "FD_means_FD025_RU_CBIC_bold6.bstats.use.header.csv")

# ---------------- Regression with Rest data, FD=0.25 ----------------------------
# --- FD=0.25
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.df.fd.025 <- read.csv(("FD_means_scrub025_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.df.fd.025)
rest.fd.025 <- rest.df.fd.025[ which(rest.df.fd.025$exclude=='no' ),]
head(rest.fd.025)
nrow(rest.fd.025) # 142

library(ggplot2)
library(ggpubr)
library(extrafont)

plot = ggplot(rest.fd.025, aes(x=age, y=MeanFD)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(0,0.3), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.fd = plot + stat_cor(method = "spearman", label.x = 10, label.y = 0.3,  size = 4.5)
plot.fd

png("FD025_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()



scatter.smooth(x=rest.fd.025$age, y=rest.fd.025$MeanFD, main="fd ~ Age")  # scatterplot
cor(rest.fd.025$age, rest.fd.025$MeanFD) 
-0.4926516

cor.test(rest.fd.025$age, rest.fd.025$MeanFD, method=c("pearson"))
# data:  rest.fd.025$age and rest.fd.025$MeanFD
# t = -7.0481, df = 155, p-value = 5.602e-11
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   -0.6027748 -0.3641112
# sample estimates:
#   cor 
# -0.4926516

cor.test(rest.fd.025$age, rest.fd.025$MeanFD, method=c("spearman"),  exact=FALSE)
# Spearman's rank correlation rho
# 
# data:  rest.fd.025$age and rest.fd.025$MeanFD
# S = 966710, p-value = 2.936e-11
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
# rho 
# -0.4988746 


# --- DVARSME
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.df.dvarsme.025 <- read.csv(("Dvars_means_scrub025_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.df.dvarsme.025)
rest.dvarsme.025 <- rest.df.dvarsme.025[ which(rest.df.dvarsme.025$exclude=='no' ),]
head(rest.dvarsme.025)
nrow(rest.dvarsme.025) # 142

plot = ggplot(rest.dvarsme.025, aes(x=age, y=MeanDvars)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE) + 
  scale_y_continuous(limits = c(0.8,1.1), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean Dvars")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 1.1,  size = 4.5)
plot.dvars
#plot

png("FD025_Rest_Dvars_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()

scatter.smooth(x=rest.dvarsme.025$age, y=rest.dvarsme.025$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(rest.dvarsme.025$age, rest.dvarsme.025$MeanDvars) 
# 0.1827658

cor.test(rest.dvarsme.025$age, rest.dvarsme.025$MeanDvars, method=c("pearson"))
# data:  rest.dvarsme.05$age and rest.dvarsme.05$dvarsme
# t = 2.2811, df = 155, p-value = 0.0239
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   0.02427149 0.32761403
# sample estimates:
#   cor 
# 0.1802244 

cor.test(rest.dvarsme.025$age, rest.dvarsme.025$MeanDvars, method=c("spearman"),  exact=FALSE)
# Spearman's rank correlation rho
# 
# data:  rest.dvarsme.05$age and rest.dvarsme.05$MeanDvars
# S = 488320, p-value = 0.002179
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
# rho 
# 0.24286 


# ---------------- Regression with Movie data, FD=0.25 ----------------------------
# --- FD=0.25
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.fd.025 <- read.csv(("FD_means_FD025_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.fd.025)
movie.fd.025 <- movie.fd.025[ which(movie.fd.025$exclude=='no' ),]
head(movie.fd.025)
nrow(movie.fd.025) # 142

library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(movie.fd.025, aes(x=age, y=MeanFD)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ #coord_cartesian(ylim=c(0,0.30)) +
  scale_y_continuous(limits = c(0,0.3), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
#plot+ stat_cor(method = "pearson", label.x = 14, label.y = 0.26)
plot.dvars = plot + stat_cor(method = "spearman", label.x = 12, label.y = 0.3, size = 4.5)
plot.dvars

png("FD025_movie_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()

scatter.smooth(x=movie.fd.025$age, y=movie.fd.025$MeanFD, main="fd ~ Age")  # scatterplot
cor(movie.fd.025$age, movie.fd.025$MeanFD) 
-0.4163009

cor.test(movie.fd.025$age, movie.fd.025$MeanFD, method=c("pearson"))
# data:  movie.fd.05$age and movie.fd.05$MeanFD
# t = -4.6657, df = 155, p-value = 6.602e-06
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   -0.4811194 -0.2055907
# sample estimates:
#   cor
# -0.3509278

cor.test(movie.fd.025$age, movie.fd.025$MeanFD, method=c("spearman"),  exact=FALSE)
# data:  movie.fd.025$age and movie.fd.025$MeanFD
# S = 892330, p-value = 7.109e-07
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# -0.3835443 


# --- DVARSME
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.df.dvarsme.025 <- read.csv(("Dvars_means_FD025_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.df.dvarsme.025)

movie.dvarsme.025 <- movie.df.dvarsme.025[ which(movie.df.dvarsme.025$exclude=='no' ),]
head(movie.dvarsme.025)
nrow(movie.dvarsme.025) # 142

plot = ggplot(movie.dvarsme.025, aes(x=age, y=MeanDvars)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE) + # coord_cartesian(ylim=c(0.8,1.05)) +
  scale_y_continuous(limits = c(0.8,1.1), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean Dvars")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 1.1,  size = 4.5)
plot.dvars
#plot

png("FD025_movie_Dvars_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()


scatter.smooth(x=movie.dvarsme.025$age, y=movie.dvarsme.025$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(movie.dvarsme.025$age, movie.dvarsme.025$MeanDvars) 
# 0.2186896

cor.test(movie.dvarsme.05$age, movie.dvarsme.05$MeanDvars, method=c("pearson"))
# data:  movie.dvarsme.05$age and movie.dvarsme.05$MeanDvars
# t = 2.7902, df = 155, p-value = 0.005929
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   0.06425246 0.36289668
# sample estimates:
#   cor 
# 0.2186896 

cor.test(movie.dvarsme.05$age, movie.dvarsme.05$MeanDvars, method=c("spearman"),  exact=FALSE)
# data:  movie.dvarsme.05$age and movie.dvarsme.05$MeanDvars
# S = 485520, p-value = 0.0018
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.2472066 




#---------------------------------------------------------------------------
#------ QUANTIFY EFFECTS OF Age on  HEAD MOTION PARAMETERS: FD=0.22  --------
#---------------------------------------------------------------------------
# Merge CBIC and RU results for bold 1 (rest)
setwd("/Users/ss2569/Desktop/bold1_rest/1.original_files")
rest_CBIC <-read.csv(("CBIC.scrub022_bold1.bstats.use.header.csv"),header=FALSE)
rest_RU <-read.csv(("RU.scrub022_bold1.bstats.use.header.csv"),header=FALSE)
colnames(rest_CBIC) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(rest_CBIC)
colnames(rest_RU) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(rest_RU)

rest.FD022 = rbind(rest_CBIC, rest_RU)
head(rest.FD022)
str(rest.FD022)

rest.df = data.frame(rest.FD022$dvarsme, rest.FD022$SubjectID)
colnames(rest.df) <- c("dvarsme", "ID")
head(rest.df)

# rest.df = data.frame(rest.FD022$fd, rest.FD022$SubjectID)
# colnames(rest.df) <- c("fd", "ID")
# head(rest.df)

rest.df$age[rest.df$ID=="sub-NDARAE012DGA"]<-6.9
rest.df$age[rest.df$ID=="sub-NDARAG340ERT"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARAV610EY3"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARBE123PWH"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARBG188RA5"]<-12.9
rest.df$age[rest.df$ID=="sub-NDARBK082PDD"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARBK638HLZ"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARBU928LV0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARCA153NKE"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARCA690EBC"]<-12.3
rest.df$age[rest.df$ID=="sub-NDARCF052AE0"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARCG159AAP"]<-10
rest.df$age[rest.df$ID=="sub-NDARCG808HDJ"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARCL590LPD"]<-12
rest.df$age[rest.df$ID=="sub-NDARCM135DVC"]<-7.8
rest.df$age[rest.df$ID=="sub-NDARCM302VJ1"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARCR582GKJ"]<-15.6
rest.df$age[rest.df$ID=="sub-NDARCU118LMX"]<-9.2
rest.df$age[rest.df$ID=="sub-NDARCW933FD5"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARCW963FP9"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARDC704GKW"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARDH086ZKK"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARDL511UND"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARDR067YMC"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARDV245WJG"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARDY150ZP9"]<-12.4
rest.df$age[rest.df$ID=="sub-NDAREC964CRA"]<-8.4
rest.df$age[rest.df$ID=="sub-NDAREE675XRY"]<-11.5
rest.df$age[rest.df$ID=="sub-NDAREK801BPB"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARFG851ZNZ"]<-15.9
rest.df$age[rest.df$ID=="sub-NDARFM619GTV"]<-16.4
rest.df$age[rest.df$ID=="sub-NDARFM749LF3"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARFV780ABD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARFW972KFQ"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARFY009MNL"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARGB000CW8"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARGB441VVD"]<-19.5
rest.df$age[rest.df$ID=="sub-NDARGE536BGD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARGJ395FKP"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARGK041TPB"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARGL800LDW"]<-5.2
rest.df$age[rest.df$ID=="sub-NDARGM196JMM"]<-9.1
rest.df$age[rest.df$ID=="sub-NDARGX443CEU"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARGZ038DRL"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARHB764VZ2"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARHC825ZFZ"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARHD931FNA"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARHR372GJ7"]<-14.9
rest.df$age[rest.df$ID=="sub-NDARHU896TWV"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARHW270BD0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARHX963YU1"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARJC010YYF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARJE686DJL"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARJF517HC8"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARJL303FKR"]<-13.5
rest.df$age[rest.df$ID=="sub-NDARJP444DZM"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARJV268PNW"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARJV377HG4"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARJX258XF0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARJZ679KXJ"]<-13.2
rest.df$age[rest.df$ID=="sub-NDARKF909WM5"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARKN509RP9"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARKP815KPZ"]<-6.3
rest.df$age[rest.df$ID=="sub-NDARKY667THK"]<-18.1
rest.df$age[rest.df$ID=="sub-NDARLF446MT5"]<-9
rest.df$age[rest.df$ID=="sub-NDARLL720BGU"]<-6.6
rest.df$age[rest.df$ID=="sub-NDARLM196YRG"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARLR030EW6"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARLY483UNZ"]<-15.5
rest.df$age[rest.df$ID=="sub-NDARLZ701LJ3"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARMA449JDZ"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARMA449YB6"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARMH249AWF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARMK825WAX"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARMM137PT6"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARMT784NED"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARMU053YEU"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARMV319CAT"]<-20.5
rest.df$age[rest.df$ID=="sub-NDARMV605LGH"]<-14.4
rest.df$age[rest.df$ID=="sub-NDARMW178UDD"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARND348HB3"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARNE758RD6"]<-11
rest.df$age[rest.df$ID=="sub-NDARNF873FCV"]<-17.1
rest.df$age[rest.df$ID=="sub-NDARNH147WGN"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARNL134VF0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARNR734JZH"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARNT541VT2"]<-13.9
rest.df$age[rest.df$ID=="sub-NDARPC817XZ5"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARPE056ACA"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARPF937BDQ"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARPL215MTH"]<-10.3
rest.df$age[rest.df$ID=="sub-NDARPW577WJ7"]<-9.9
rest.df$age[rest.df$ID=="sub-NDARPW786GC4"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARRC295CHW"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARRD326KB9"]<-13
rest.df$age[rest.df$ID=="sub-NDARRG199RU4"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARRJ989YPA"]<-18.3
rest.df$age[rest.df$ID=="sub-NDARRK213WCF"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARRK882CLT"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARRP818DWL"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARRU979UBW"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARRV480PU1"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARRW680PHD"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARRW940BL6"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARRY006EMB"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARRY280KNW"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARTE785ZMJ"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARTG679NKQ"]<-16.7
rest.df$age[rest.df$ID=="sub-NDARTH473LF8"]<-11.4
rest.df$age[rest.df$ID=="sub-NDARTK933KL9"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARTU777GVV"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARTW889JN9"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARTX659HAF"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARUC851WHU"]<-17.7
rest.df$age[rest.df$ID=="sub-NDARUG323DM3"]<-6.5
rest.df$age[rest.df$ID=="sub-NDARUJ779NM0"]<-11.5
rest.df$age[rest.df$ID=="sub-NDARUL456EER"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARUM791WPF"]<-20.3
rest.df$age[rest.df$ID=="sub-NDARUP249AMD"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARUR987CDM"]<-12.7
rest.df$age[rest.df$ID=="sub-NDARUT470BM4"]<-15
rest.df$age[rest.df$ID=="sub-NDARUV041YCY"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARUW816MP3"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARVB151GXF"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARVC195NLH"]<-17
rest.df$age[rest.df$ID=="sub-NDARVC711ZK0"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARVT488RXJ"]<-17.6
rest.df$age[rest.df$ID=="sub-NDARWA622HHZ"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARWG798MJG"]<-13.6
rest.df$age[rest.df$ID=="sub-NDARWH725TXP"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARWN523GVF"]<-10.5
rest.df$age[rest.df$ID=="sub-NDARWP595TE6"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARWR247CE1"]<-16.5
rest.df$age[rest.df$ID=="sub-NDARWR678HLF"]<-16.1
rest.df$age[rest.df$ID=="sub-NDARXB692PXC"]<-5.9
rest.df$age[rest.df$ID=="sub-NDARXD502MC1"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARXE193CZ1"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXF203DCD"]<-13.8
rest.df$age[rest.df$ID=="sub-NDARXH597ML1"]<-10.9
rest.df$age[rest.df$ID=="sub-NDARXR346UT5"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARXR637JER"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARXU018RGY"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARXV294YRJ"]<-17.2
rest.df$age[rest.df$ID=="sub-NDARXY532ZTT"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXZ902NFM"]<-11.1
rest.df$age[rest.df$ID=="sub-NDARYA503XVQ"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARYA955CY1"]<-15.4
rest.df$age[rest.df$ID=="sub-NDARYH697TPA"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARYL124VM6"]<-5.8
rest.df$age[rest.df$ID=="sub-NDARYL758JGG"]<-14.6
rest.df$age[rest.df$ID=="sub-NDARYM277DEA"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARYR829KD8"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARYU120NDA"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARZE963MEU"]<-15.3
rest.df$age[rest.df$ID=="sub-NDARZJ016GL0"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARZM903TNL"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(rest.df, file = "Dvars_RU_CBIC_FD022_bold1.bstats.use.header.csv")
tail(rest.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(rest.df)

# # use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
                     "MeanDvars" = mean(dvarsme))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "Dvars_means_FD022_RU_CBIC_bold1.bstats.use.header.csv")


# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
#                      "MeanFD" = mean(fd))
# head(mean.bySubj, 44)
# str(mean.bySubj)
#write.csv(mean.bySubj, file = "FD_means_FD022_RU_CBIC_bold1.bstats.use.header.csv")


# ------ Merge CBIC And RU results for bold 6 (movie)
setwd("/Users/ss2569/Desktop/bold6_movie/1.original_files")
movie_CBIC <-read.csv(("CBIC.scrub022_bold6.bstats.use.header.csv"),header=TRUE)
movie_RU <-read.csv(("RU.scrub022_bold6.bstats.use.header.csv"),header=TRUE)
colnames(movie_CBIC) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(movie_CBIC)
colnames(movie_RU) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(movie_RU)

movie.FD022 = rbind(movie_CBIC, movie_RU)
head(movie.FD022)
str(movie.FD022)

movie.df = data.frame(movie.FD022$dvarsme, movie.FD022$SubjectID)
colnames(movie.df) <- c("dvarsme", "ID")
head(movie.df)

# movie.df = data.frame(movie.FD022$fd, movie.FD022$SubjectID)
# colnames(movie.df) <- c("fd", "ID")
# head(movie.df)

movie.df$age[movie.df$ID=="sub-NDARAE012DGA"]<-6.9
movie.df$age[movie.df$ID=="sub-NDARAG340ERT"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARAV610EY3"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARBE123PWH"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARBG188RA5"]<-12.9
movie.df$age[movie.df$ID=="sub-NDARBK082PDD"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARBK638HLZ"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARBU928LV0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARCA153NKE"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARCA690EBC"]<-12.3
movie.df$age[movie.df$ID=="sub-NDARCF052AE0"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARCG159AAP"]<-10
movie.df$age[movie.df$ID=="sub-NDARCG808HDJ"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARCL590LPD"]<-12
movie.df$age[movie.df$ID=="sub-NDARCM135DVC"]<-7.8
movie.df$age[movie.df$ID=="sub-NDARCM302VJ1"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARCR582GKJ"]<-15.6
movie.df$age[movie.df$ID=="sub-NDARCU118LMX"]<-9.2
movie.df$age[movie.df$ID=="sub-NDARCW933FD5"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARCW963FP9"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARDC704GKW"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARDH086ZKK"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARDL511UND"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARDR067YMC"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARDV245WJG"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARDY150ZP9"]<-12.4
movie.df$age[movie.df$ID=="sub-NDAREC964CRA"]<-8.4
movie.df$age[movie.df$ID=="sub-NDAREE675XRY"]<-11.5
movie.df$age[movie.df$ID=="sub-NDAREK801BPB"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARFG851ZNZ"]<-15.9
movie.df$age[movie.df$ID=="sub-NDARFM619GTV"]<-16.4
movie.df$age[movie.df$ID=="sub-NDARFM749LF3"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARFV780ABD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARFW972KFQ"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARFY009MNL"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARGB000CW8"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARGB441VVD"]<-19.5
movie.df$age[movie.df$ID=="sub-NDARGE536BGD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARGJ395FKP"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARGK041TPB"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARGL800LDW"]<-5.2
movie.df$age[movie.df$ID=="sub-NDARGM196JMM"]<-9.1
movie.df$age[movie.df$ID=="sub-NDARGX443CEU"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARGZ038DRL"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARHB764VZ2"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARHC825ZFZ"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARHD931FNA"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARHR372GJ7"]<-14.9
movie.df$age[movie.df$ID=="sub-NDARHU896TWV"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARHW270BD0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARHX963YU1"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARJC010YYF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARJE686DJL"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARJF517HC8"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARJL303FKR"]<-13.5
movie.df$age[movie.df$ID=="sub-NDARJP444DZM"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARJV268PNW"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARJV377HG4"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARJX258XF0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARJZ679KXJ"]<-13.2
movie.df$age[movie.df$ID=="sub-NDARKF909WM5"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARKN509RP9"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARKP815KPZ"]<-6.3
movie.df$age[movie.df$ID=="sub-NDARKY667THK"]<-18.1
movie.df$age[movie.df$ID=="sub-NDARLF446MT5"]<-9
movie.df$age[movie.df$ID=="sub-NDARLL720BGU"]<-6.6
movie.df$age[movie.df$ID=="sub-NDARLM196YRG"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARLR030EW6"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARLY483UNZ"]<-15.5
movie.df$age[movie.df$ID=="sub-NDARLZ701LJ3"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARMA449JDZ"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARMA449YB6"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARMH249AWF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARMK825WAX"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARMM137PT6"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARMT784NED"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARMU053YEU"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARMV319CAT"]<-20.5
movie.df$age[movie.df$ID=="sub-NDARMV605LGH"]<-14.4
movie.df$age[movie.df$ID=="sub-NDARMW178UDD"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARND348HB3"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARNE758RD6"]<-11
movie.df$age[movie.df$ID=="sub-NDARNF873FCV"]<-17.1
movie.df$age[movie.df$ID=="sub-NDARNH147WGN"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARNL134VF0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARNR734JZH"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARNT541VT2"]<-13.9
movie.df$age[movie.df$ID=="sub-NDARPC817XZ5"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARPE056ACA"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARPF937BDQ"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARPL215MTH"]<-10.3
movie.df$age[movie.df$ID=="sub-NDARPW577WJ7"]<-9.9
movie.df$age[movie.df$ID=="sub-NDARPW786GC4"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARRC295CHW"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARRD326KB9"]<-13
movie.df$age[movie.df$ID=="sub-NDARRG199RU4"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARRJ989YPA"]<-18.3
movie.df$age[movie.df$ID=="sub-NDARRK213WCF"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARRK882CLT"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARRP818DWL"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARRU979UBW"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARRV480PU1"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARRW680PHD"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARRW940BL6"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARRY006EMB"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARRY280KNW"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARTE785ZMJ"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARTG679NKQ"]<-16.7
movie.df$age[movie.df$ID=="sub-NDARTH473LF8"]<-11.4
movie.df$age[movie.df$ID=="sub-NDARTK933KL9"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARTU777GVV"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARTW889JN9"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARTX659HAF"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARUC851WHU"]<-17.7
movie.df$age[movie.df$ID=="sub-NDARUG323DM3"]<-6.5
movie.df$age[movie.df$ID=="sub-NDARUJ779NM0"]<-11.5
movie.df$age[movie.df$ID=="sub-NDARUL456EER"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARUM791WPF"]<-20.3
movie.df$age[movie.df$ID=="sub-NDARUP249AMD"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARUR987CDM"]<-12.7
movie.df$age[movie.df$ID=="sub-NDARUT470BM4"]<-15
movie.df$age[movie.df$ID=="sub-NDARUV041YCY"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARUW816MP3"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARVB151GXF"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARVC195NLH"]<-17
movie.df$age[movie.df$ID=="sub-NDARVC711ZK0"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARVT488RXJ"]<-17.6
movie.df$age[movie.df$ID=="sub-NDARWA622HHZ"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARWG798MJG"]<-13.6
movie.df$age[movie.df$ID=="sub-NDARWH725TXP"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARWN523GVF"]<-10.5
movie.df$age[movie.df$ID=="sub-NDARWP595TE6"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARWR247CE1"]<-16.5
movie.df$age[movie.df$ID=="sub-NDARWR678HLF"]<-16.1
movie.df$age[movie.df$ID=="sub-NDARXB692PXC"]<-5.9
movie.df$age[movie.df$ID=="sub-NDARXD502MC1"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARXE193CZ1"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXF203DCD"]<-13.8
movie.df$age[movie.df$ID=="sub-NDARXH597ML1"]<-10.9
movie.df$age[movie.df$ID=="sub-NDARXR346UT5"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARXR637JER"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARXU018RGY"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARXV294YRJ"]<-17.2
movie.df$age[movie.df$ID=="sub-NDARXY532ZTT"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXZ902NFM"]<-11.1
movie.df$age[movie.df$ID=="sub-NDARYA503XVQ"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARYA955CY1"]<-15.4
movie.df$age[movie.df$ID=="sub-NDARYH697TPA"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARYL124VM6"]<-5.8
movie.df$age[movie.df$ID=="sub-NDARYL758JGG"]<-14.6
movie.df$age[movie.df$ID=="sub-NDARYM277DEA"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARYR829KD8"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARYU120NDA"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARZE963MEU"]<-15.3
movie.df$age[movie.df$ID=="sub-NDARZJ016GL0"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARZM903TNL"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(movie.df, file = "Dvars_RU_CBIC_FD022_bold6.bstats.use.header.csv")
tail(movie.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(movie.df)

# use ddply() to calculate FC means for each subject, averaging over Networks for both movie and movie
mean.bySubj <- ddply(movie.df, .(ID, age), summarise,
                     "MeanDvars" = mean(dvarsme))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "Dvars_means_FD022_RU_CBIC_bold6.bstats.use.header.csv")

# # use ddply() to calculate FC means for each subject, averaging over Networks for both movie and movie
# mean.bySubj <- ddply(movie.df, .(ID, age), summarise,
#                      "MeanFD" = mean(fd))
# head(mean.bySubj, 44)
# str(mean.bySubj)
# #write.csv(mean.bySubj, file = "FD_means_FD022_RU_CBIC_bold6.bstats.use.header.csv")

# ---------------- Regression with Rest data, FD=0.22 ----------------------------
# --- FD=0.22
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.df.fd.022 <- read.csv(("FD_means_FD022_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.df.fd.022)
rest.fd.022 <- rest.df.fd.022[ which(rest.df.fd.022$exclude=='no' ),]
head(rest.fd.022)
nrow(rest.fd.022) # 133


library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(rest.fd.022, aes(x=age, y=MeanFD)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(0,0.3), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
#plot+ stat_cor(method = "pearson", label.x = 14, label.y = 0.26)
plot.fd = plot + stat_cor(method = "pearson", label.x = 10, label.y = 0.3,  size = 4.5)
plot.fd

png("FD022_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()




scatter.smooth(x=rest.fd.022$age, y=rest.fd.022$MeanFD, main="fd ~ Age")  # scatterplot
cor(rest.fd.022$age, rest.fd.022$MeanFD) 
-0.4760152

cor.test(rest.fd.022$age, rest.fd.022$MeanFD, method=c("pearson"))
# Pearson's product-moment correlation
# 
# data:  rest.fd.022$age and rest.fd.022$MeanFD
# t = -6.7388, df = 155, p-value = 2.959e-10
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#  -0.5887546 -0.3451092
# sample estimates:
#        cor 
# -0.4760152 

cor.test(rest.fd.022$age, rest.fd.022$MeanFD, method=c("spearman"),  exact=FALSE)
# Spearman's rank correlation rho
# 
# data:  rest.fd.022$age and rest.fd.022$MeanFD
# S = 949960, p-value = 3.997e-10
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
# rho 
# -0.4729127 

# --- DVARSME
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.df.dvarsme.022 <- read.csv(("Dvars_means_FD022_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.df.dvarsme.022)
rest.dvarsme.022 <- rest.df.dvarsme.022[ which(rest.df.dvarsme.022$exclude=='no' ),]
head(rest.dvarsme.022)
nrow(rest.dvarsme.022) # 142

plot = ggplot(rest.dvarsme.022, aes(x=age, y=MeanDvars)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE) + 
  scale_y_continuous(limits = c(0.8,1.1), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean Dvars")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 1.1,  size = 4.5)
plot.dvars
#plot

png("FD022_Rest_Dvars_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()

scatter.smooth(x=rest.dvarsme.022$age, y=rest.dvarsme.022$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(rest.dvarsme.022$age, rest.dvarsme.022$MeanDvars) 
0.2403461

cor.test(rest.dvarsme.022$age, rest.dvarsme.022$MeanDvars, method=c("pearson"))
# data:  rest.dvarsme.022$age and rest.dvarsme.022$MeanDvars
# t = 3.0826, df = 155, p-value = 0.002429
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   0.08698262 0.38258106
# sample estimates:
#   cor 
# 0.2403461 

cor.test(rest.dvarsme.022$age, rest.dvarsme.022$MeanDvars, method=c("spearman"),  exact=FALSE)
# data:  rest.dvarsme.022$age and rest.dvarsme.022$MeanDvars
# S = 330130, p-value = 8.882e-11
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.4881329 



# ---------------- Regression with Movie data, FD=0.22 ----------------------------
# --- FD=0.22
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.df.fd.022 <- read.csv(("FD_means_FD022_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.df.fd.022)
movie.fd.022 <- movie.df.fd.022[ which(movie.df.fd.022$exclude=='no' ),]
head(movie.fd.022)
nrow(movie.fd.022) # 142

library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(movie.fd.022, aes(x=age, y=MeanFD)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ #coord_cartesian(ylim=c(0,0.30)) +
  scale_y_continuous(limits = c(0,0.3), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
#plot+ stat_cor(method = "pearson", label.x = 14, label.y = 0.26)
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 0.3, size = 4.5)
plot.dvars

png("FD022_movie_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()

scatter.smooth(x=movie.fd.022$age, y=movie.fd.022$MeanFD, main="fd ~ Age")  # scatterplot
cor(movie.fd.022$age, movie.fd.022$MeanFD) 
-0.4148046

cor.test(movie.fd.022$age, movie.fd.022$MeanFD, method=c("pearson"))
# data:  movie.fd.022$age and movie.fd.022$MeanFD
# t = -5.6756, df = 155, p-value = 6.616e-08
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   -0.5365790 -0.2761063
# sample estimates:
#   cor 
# -0.4148046 

cor.test(movie.fd.022$age, movie.fd.022$MeanFD, method=c("spearman"),  exact=FALSE)
# data:  movie.fd.022$age and movie.fd.022$MeanFD
# S = 879230, p-value = 2.93e-06
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# -0.3632378 

# --- DVARSME
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.df.dvarsme.022 <- read.csv(("Dvars_means_FD022_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.df.dvarsme.022)
movie.dvarsme.022 <- movie.df.dvarsme.022[ which(movie.df.dvarsme.022$exclude=='no' ),]
head(movie.dvarsme.022)
nrow(movie.dvarsme.022) # 133

plot = ggplot(movie.dvarsme.022, aes(x=age, y=MeanDvars)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE) + # coord_cartesian(ylim=c(0.8,1.05)) +
  scale_y_continuous(limits = c(0.8,1.1), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean Dvars")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 1.1,  size = 4.5)
plot.dvars
#plot

png("FD022_movie_Dvars_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()



scatter.smooth(x=movie.dvarsme.022$age, y=movie.dvarsme.022$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(movie.dvarsme.022$age, movie.dvarsme.022$MeanDvars) 
0.2074223

cor.test(movie.dvarsme.022$age, movie.dvarsme.022$MeanDvars, method=c("pearson"))
# data:  movie.dvarsme.022$age and movie.dvarsme.022$MeanDvars
# t = 2.6398, df = 155, p-value = 0.009144
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   0.05248953 0.35260422
# sample estimates:
#   cor 
# 0.2074223 

cor.test(movie.dvarsme.022$age, movie.dvarsme.022$MeanDvars, method=c("spearman"),  exact=FALSE)
# data:  movie.dvarsme.022$age and movie.dvarsme.022$MeanDvars
# S = 393600, p-value = 4.532e-07
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.3897254 


#---------------------------------------------------------------------------
#------ QUANTIFY EFFECTS OF Age on  HEAD MOTION PARAMETERS: FD=0.20  --------
#---------------------------------------------------------------------------
# Merge CBIC and RU results for bold 1 (rest)
setwd("/Users/ss2569/Desktop/bold1_rest/1.original_files")
rest_CBIC <-read.csv(("CBIC.scrub020_bold1.bstats.use.header.csv"),header=TRUE)
rest_RU <-read.csv(("RU.scrub020_bold1.bstats.use.header.csv"),header=TRUE)
colnames(rest_CBIC) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(rest_CBIC)
colnames(rest_RU) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(rest_RU)

rest.FD020 = rbind(rest_CBIC, rest_RU)
head(rest.FD020)
str(rest.FD020)

rest.df = data.frame(rest.FD020$dvarsme, rest.FD020$SubjectID)
colnames(rest.df) <- c("dvarsme", "ID")
head(rest.df)

# rest.df = data.frame(rest.FD020$fd, rest.FD020$SubjectID)
# colnames(rest.df) <- c("fd", "ID")
# head(rest.df)

rest.df$age[rest.df$ID=="sub-NDARAE012DGA"]<-6.9
rest.df$age[rest.df$ID=="sub-NDARAG340ERT"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARAV610EY3"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARBE123PWH"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARBG188RA5"]<-12.9
rest.df$age[rest.df$ID=="sub-NDARBK082PDD"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARBK638HLZ"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARBU928LV0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARCA153NKE"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARCA690EBC"]<-12.3
rest.df$age[rest.df$ID=="sub-NDARCF052AE0"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARCG159AAP"]<-10
rest.df$age[rest.df$ID=="sub-NDARCG808HDJ"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARCL590LPD"]<-12
rest.df$age[rest.df$ID=="sub-NDARCM135DVC"]<-7.8
rest.df$age[rest.df$ID=="sub-NDARCM302VJ1"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARCR582GKJ"]<-15.6
rest.df$age[rest.df$ID=="sub-NDARCU118LMX"]<-9.2
rest.df$age[rest.df$ID=="sub-NDARCW933FD5"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARCW963FP9"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARDC704GKW"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARDH086ZKK"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARDL511UND"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARDR067YMC"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARDV245WJG"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARDY150ZP9"]<-12.4
rest.df$age[rest.df$ID=="sub-NDAREC964CRA"]<-8.4
rest.df$age[rest.df$ID=="sub-NDAREE675XRY"]<-11.5
rest.df$age[rest.df$ID=="sub-NDAREK801BPB"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARFG851ZNZ"]<-15.9
rest.df$age[rest.df$ID=="sub-NDARFM619GTV"]<-16.4
rest.df$age[rest.df$ID=="sub-NDARFM749LF3"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARFV780ABD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARFW972KFQ"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARFY009MNL"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARGB000CW8"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARGB441VVD"]<-19.5
rest.df$age[rest.df$ID=="sub-NDARGE536BGD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARGJ395FKP"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARGK041TPB"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARGL800LDW"]<-5.2
rest.df$age[rest.df$ID=="sub-NDARGM196JMM"]<-9.1
rest.df$age[rest.df$ID=="sub-NDARGX443CEU"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARGZ038DRL"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARHB764VZ2"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARHC825ZFZ"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARHD931FNA"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARHR372GJ7"]<-14.9
rest.df$age[rest.df$ID=="sub-NDARHU896TWV"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARHW270BD0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARHX963YU1"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARJC010YYF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARJE686DJL"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARJF517HC8"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARJL303FKR"]<-13.5
rest.df$age[rest.df$ID=="sub-NDARJP444DZM"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARJV268PNW"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARJV377HG4"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARJX258XF0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARJZ679KXJ"]<-13.2
rest.df$age[rest.df$ID=="sub-NDARKF909WM5"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARKN509RP9"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARKP815KPZ"]<-6.3
rest.df$age[rest.df$ID=="sub-NDARKY667THK"]<-18.1
rest.df$age[rest.df$ID=="sub-NDARLF446MT5"]<-9
rest.df$age[rest.df$ID=="sub-NDARLL720BGU"]<-6.6
rest.df$age[rest.df$ID=="sub-NDARLM196YRG"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARLR030EW6"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARLY483UNZ"]<-15.5
rest.df$age[rest.df$ID=="sub-NDARLZ701LJ3"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARMA449JDZ"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARMA449YB6"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARMH249AWF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARMK825WAX"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARMM137PT6"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARMT784NED"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARMU053YEU"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARMV319CAT"]<-20.5
rest.df$age[rest.df$ID=="sub-NDARMV605LGH"]<-14.4
rest.df$age[rest.df$ID=="sub-NDARMW178UDD"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARND348HB3"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARNE758RD6"]<-11
rest.df$age[rest.df$ID=="sub-NDARNF873FCV"]<-17.1
rest.df$age[rest.df$ID=="sub-NDARNH147WGN"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARNL134VF0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARNR734JZH"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARNT541VT2"]<-13.9
rest.df$age[rest.df$ID=="sub-NDARPC817XZ5"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARPE056ACA"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARPF937BDQ"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARPL215MTH"]<-10.3
rest.df$age[rest.df$ID=="sub-NDARPW577WJ7"]<-9.9
rest.df$age[rest.df$ID=="sub-NDARPW786GC4"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARRC295CHW"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARRD326KB9"]<-13
rest.df$age[rest.df$ID=="sub-NDARRG199RU4"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARRJ989YPA"]<-18.3
rest.df$age[rest.df$ID=="sub-NDARRK213WCF"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARRK882CLT"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARRP818DWL"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARRU979UBW"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARRV480PU1"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARRW680PHD"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARRW940BL6"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARRY006EMB"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARRY280KNW"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARTE785ZMJ"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARTG679NKQ"]<-16.7
rest.df$age[rest.df$ID=="sub-NDARTH473LF8"]<-11.4
rest.df$age[rest.df$ID=="sub-NDARTK933KL9"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARTU777GVV"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARTW889JN9"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARTX659HAF"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARUC851WHU"]<-17.7
rest.df$age[rest.df$ID=="sub-NDARUG323DM3"]<-6.5
rest.df$age[rest.df$ID=="sub-NDARUJ779NM0"]<-11.5
rest.df$age[rest.df$ID=="sub-NDARUL456EER"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARUM791WPF"]<-20.3
rest.df$age[rest.df$ID=="sub-NDARUP249AMD"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARUR987CDM"]<-12.7
rest.df$age[rest.df$ID=="sub-NDARUT470BM4"]<-15
rest.df$age[rest.df$ID=="sub-NDARUV041YCY"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARUW816MP3"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARVB151GXF"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARVC195NLH"]<-17
rest.df$age[rest.df$ID=="sub-NDARVC711ZK0"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARVT488RXJ"]<-17.6
rest.df$age[rest.df$ID=="sub-NDARWA622HHZ"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARWG798MJG"]<-13.6
rest.df$age[rest.df$ID=="sub-NDARWH725TXP"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARWN523GVF"]<-10.5
rest.df$age[rest.df$ID=="sub-NDARWP595TE6"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARWR247CE1"]<-16.5
rest.df$age[rest.df$ID=="sub-NDARWR678HLF"]<-16.1
rest.df$age[rest.df$ID=="sub-NDARXB692PXC"]<-5.9
rest.df$age[rest.df$ID=="sub-NDARXD502MC1"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARXE193CZ1"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXF203DCD"]<-13.8
rest.df$age[rest.df$ID=="sub-NDARXH597ML1"]<-10.9
rest.df$age[rest.df$ID=="sub-NDARXR346UT5"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARXR637JER"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARXU018RGY"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARXV294YRJ"]<-17.2
rest.df$age[rest.df$ID=="sub-NDARXY532ZTT"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXZ902NFM"]<-11.1
rest.df$age[rest.df$ID=="sub-NDARYA503XVQ"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARYA955CY1"]<-15.4
rest.df$age[rest.df$ID=="sub-NDARYH697TPA"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARYL124VM6"]<-5.8
rest.df$age[rest.df$ID=="sub-NDARYL758JGG"]<-14.6
rest.df$age[rest.df$ID=="sub-NDARYM277DEA"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARYR829KD8"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARYU120NDA"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARZE963MEU"]<-15.3
rest.df$age[rest.df$ID=="sub-NDARZJ016GL0"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARZM903TNL"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(rest.df, file = "FD_RU_CBIC_FD020_bold1.bstats.use.header.csv")
tail(rest.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(rest.df)

# # use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
                     "MeanDvars" = mean(dvarsme))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "Dvars_means_FD020_RU_CBIC_bold1.bstats.use.header.csv")


# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
#                      "MeanFD" = mean(fd))
# head(mean.bySubj, 44)
# str(mean.bySubj)
#write.csv(mean.bySubj, file = "FD_means_FD020_RU_CBIC_bold1.bstats.use.header.csv")


# ------ Merge CBIC And RU results for bold 6 (movie)
setwd("/Users/ss2569/Desktop/bold6_movie/1.original_files")
movie_CBIC <-read.csv(("CBIC.scrub020_bold6.bstats.use.header.csv"),header=TRUE)
movie_RU <-read.csv(("RU.scrub020_bold6.bstats.use.header.csv"),header=TRUE)
colnames(movie_CBIC) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(movie_CBIC)
colnames(movie_RU) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(movie_RU)

movie.FD020 = rbind(movie_CBIC, movie_RU)
head(movie.FD020)
str(movie.FD020)

movie.df = data.frame(movie.FD020$dvarsme, movie.FD020$SubjectID)
colnames(movie.df) <- c("dvarsme", "ID")
head(movie.df)

# åmovie.df = data.frame(movie.FD020$fd, movie.FD020$SubjectID)
# åcolnames(movie.df) <- c("fd", "ID")
# åhead(movie.df)

movie.df$age[movie.df$ID=="sub-NDARAE012DGA"]<-6.9
movie.df$age[movie.df$ID=="sub-NDARAG340ERT"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARAV610EY3"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARBE123PWH"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARBG188RA5"]<-12.9
movie.df$age[movie.df$ID=="sub-NDARBK082PDD"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARBK638HLZ"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARBU928LV0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARCA153NKE"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARCA690EBC"]<-12.3
movie.df$age[movie.df$ID=="sub-NDARCF052AE0"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARCG159AAP"]<-10
movie.df$age[movie.df$ID=="sub-NDARCG808HDJ"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARCL590LPD"]<-12
movie.df$age[movie.df$ID=="sub-NDARCM135DVC"]<-7.8
movie.df$age[movie.df$ID=="sub-NDARCM302VJ1"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARCR582GKJ"]<-15.6
movie.df$age[movie.df$ID=="sub-NDARCU118LMX"]<-9.2
movie.df$age[movie.df$ID=="sub-NDARCW933FD5"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARCW963FP9"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARDC704GKW"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARDH086ZKK"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARDL511UND"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARDR067YMC"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARDV245WJG"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARDY150ZP9"]<-12.4
movie.df$age[movie.df$ID=="sub-NDAREC964CRA"]<-8.4
movie.df$age[movie.df$ID=="sub-NDAREE675XRY"]<-11.5
movie.df$age[movie.df$ID=="sub-NDAREK801BPB"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARFG851ZNZ"]<-15.9
movie.df$age[movie.df$ID=="sub-NDARFM619GTV"]<-16.4
movie.df$age[movie.df$ID=="sub-NDARFM749LF3"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARFV780ABD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARFW972KFQ"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARFY009MNL"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARGB000CW8"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARGB441VVD"]<-19.5
movie.df$age[movie.df$ID=="sub-NDARGE536BGD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARGJ395FKP"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARGK041TPB"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARGL800LDW"]<-5.2
movie.df$age[movie.df$ID=="sub-NDARGM196JMM"]<-9.1
movie.df$age[movie.df$ID=="sub-NDARGX443CEU"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARGZ038DRL"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARHB764VZ2"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARHC825ZFZ"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARHD931FNA"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARHR372GJ7"]<-14.9
movie.df$age[movie.df$ID=="sub-NDARHU896TWV"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARHW270BD0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARHX963YU1"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARJC010YYF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARJE686DJL"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARJF517HC8"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARJL303FKR"]<-13.5
movie.df$age[movie.df$ID=="sub-NDARJP444DZM"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARJV268PNW"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARJV377HG4"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARJX258XF0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARJZ679KXJ"]<-13.2
movie.df$age[movie.df$ID=="sub-NDARKF909WM5"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARKN509RP9"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARKP815KPZ"]<-6.3
movie.df$age[movie.df$ID=="sub-NDARKY667THK"]<-18.1
movie.df$age[movie.df$ID=="sub-NDARLF446MT5"]<-9
movie.df$age[movie.df$ID=="sub-NDARLL720BGU"]<-6.6
movie.df$age[movie.df$ID=="sub-NDARLM196YRG"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARLR030EW6"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARLY483UNZ"]<-15.5
movie.df$age[movie.df$ID=="sub-NDARLZ701LJ3"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARMA449JDZ"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARMA449YB6"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARMH249AWF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARMK825WAX"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARMM137PT6"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARMT784NED"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARMU053YEU"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARMV319CAT"]<-20.5
movie.df$age[movie.df$ID=="sub-NDARMV605LGH"]<-14.4
movie.df$age[movie.df$ID=="sub-NDARMW178UDD"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARND348HB3"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARNE758RD6"]<-11
movie.df$age[movie.df$ID=="sub-NDARNF873FCV"]<-17.1
movie.df$age[movie.df$ID=="sub-NDARNH147WGN"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARNL134VF0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARNR734JZH"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARNT541VT2"]<-13.9
movie.df$age[movie.df$ID=="sub-NDARPC817XZ5"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARPE056ACA"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARPF937BDQ"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARPL215MTH"]<-10.3
movie.df$age[movie.df$ID=="sub-NDARPW577WJ7"]<-9.9
movie.df$age[movie.df$ID=="sub-NDARPW786GC4"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARRC295CHW"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARRD326KB9"]<-13
movie.df$age[movie.df$ID=="sub-NDARRG199RU4"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARRJ989YPA"]<-18.3
movie.df$age[movie.df$ID=="sub-NDARRK213WCF"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARRK882CLT"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARRP818DWL"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARRU979UBW"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARRV480PU1"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARRW680PHD"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARRW940BL6"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARRY006EMB"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARRY280KNW"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARTE785ZMJ"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARTG679NKQ"]<-16.7
movie.df$age[movie.df$ID=="sub-NDARTH473LF8"]<-11.4
movie.df$age[movie.df$ID=="sub-NDARTK933KL9"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARTU777GVV"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARTW889JN9"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARTX659HAF"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARUC851WHU"]<-17.7
movie.df$age[movie.df$ID=="sub-NDARUG323DM3"]<-6.5
movie.df$age[movie.df$ID=="sub-NDARUJ779NM0"]<-11.5
movie.df$age[movie.df$ID=="sub-NDARUL456EER"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARUM791WPF"]<-20.3
movie.df$age[movie.df$ID=="sub-NDARUP249AMD"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARUR987CDM"]<-12.7
movie.df$age[movie.df$ID=="sub-NDARUT470BM4"]<-15
movie.df$age[movie.df$ID=="sub-NDARUV041YCY"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARUW816MP3"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARVB151GXF"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARVC195NLH"]<-17
movie.df$age[movie.df$ID=="sub-NDARVC711ZK0"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARVT488RXJ"]<-17.6
movie.df$age[movie.df$ID=="sub-NDARWA622HHZ"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARWG798MJG"]<-13.6
movie.df$age[movie.df$ID=="sub-NDARWH725TXP"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARWN523GVF"]<-10.5
movie.df$age[movie.df$ID=="sub-NDARWP595TE6"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARWR247CE1"]<-16.5
movie.df$age[movie.df$ID=="sub-NDARWR678HLF"]<-16.1
movie.df$age[movie.df$ID=="sub-NDARXB692PXC"]<-5.9
movie.df$age[movie.df$ID=="sub-NDARXD502MC1"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARXE193CZ1"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXF203DCD"]<-13.8
movie.df$age[movie.df$ID=="sub-NDARXH597ML1"]<-10.9
movie.df$age[movie.df$ID=="sub-NDARXR346UT5"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARXR637JER"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARXU018RGY"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARXV294YRJ"]<-17.2
movie.df$age[movie.df$ID=="sub-NDARXY532ZTT"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXZ902NFM"]<-11.1
movie.df$age[movie.df$ID=="sub-NDARYA503XVQ"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARYA955CY1"]<-15.4
movie.df$age[movie.df$ID=="sub-NDARYH697TPA"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARYL124VM6"]<-5.8
movie.df$age[movie.df$ID=="sub-NDARYL758JGG"]<-14.6
movie.df$age[movie.df$ID=="sub-NDARYM277DEA"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARYR829KD8"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARYU120NDA"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARZE963MEU"]<-15.3
movie.df$age[movie.df$ID=="sub-NDARZJ016GL0"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARZM903TNL"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(movie.df, file = "Dvars_RU_CBIC_FD020_bold6.bstats.use.header.csv")
tail(movie.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(movie.df)

# # use ddply() to calculate FC means for each subject, averaging over Networks for both movie and movie
mean.bySubj <- ddply(movie.df, .(ID, age), summarise,
                     "MeanDvars" = mean(dvarsme))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "Dvars_means_FD020_RU_CBIC_bold6.bstats.use.header.csv")

# use ddply() to calculate FC means for each subject, averaging over Networks for both movie and movie
# mean.bySubj <- ddply(movie.df, .(ID, age), summarise,
#                      "MeanFD" = mean(fd))
# head(mean.bySubj, 44)
# str(mean.bySubj)
#write.csv(mean.bySubj, file = "FD_means_FD020_RU_CBIC_bold6.bstats.use.header.csv")

# ---------------- Regression with Rest data, FD=0.20 ----------------------------
# --- FD=0.20
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.df.fd.020 <- read.csv(("FD_means_FD020_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.df.fd.020)
rest.fd.020 <- rest.df.fd.020[ which(rest.df.fd.020$exclude=='no' ),]
head(rest.fd.020)
nrow(rest.fd.020) # 126

plot = ggplot(rest.fd.020, aes(x=age, y=MeanFD)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(0,0.3), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
#plot+ stat_cor(method = "pearson", label.x = 14, label.y = 0.26)
plot.fd = plot + stat_cor(method = "pearson", label.x = 10, label.y = 0.3,  size = 4.5)
plot.fd

png("FD020_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()



scatter.smooth(x=rest.fd.020$age, y=rest.fd.020$MeanFD, main="fd ~ Age")  # scatterplot
cor(rest.fd.020$age, rest.fd.020$MeanFD) 
-0.4772276

cor.test(rest.fd.020$age, rest.fd.020$MeanFD, method=c("pearson"))
# t = -6.761, df = 155, p-value = 2.629e-10
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   -0.5897786 -0.3464904
# sample estimates:
#   cor 
# -0.4772276 


cor.test(rest.fd.020$age, rest.fd.020$MeanFD, method=c("spearman"),  exact=FALSE)
# data:  rest.fd.020$age and rest.fd.020$MeanFD
# S = 951830, p-value = 3.019e-10
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# -0.4758095 


# --- DVARSME
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.df.dvarsme.020 <- read.csv(("Dvars_means_FD020_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.df.dvarsme.020)
rest.dvarsme.020 <- rest.df.dvarsme.020[ which(rest.df.dvarsme.020$exclude=='no' ),]
head(rest.dvarsme.020)
nrow(rest.dvarsme.020) # 126

plot = ggplot(rest.dvarsme.020, aes(x=age, y=MeanDvars)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE) + 
  scale_y_continuous(limits = c(0.8,1.1), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean Dvars")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 1.1,  size = 4.5)
plot.dvars
#plot

png("FD020_Rest_Dvars_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()

scatter.smooth(x=rest.dvarsme.020$age, y=rest.dvarsme.020$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(rest.dvarsme.020$age, rest.dvarsme.020$MeanDvars) 
0.3573604

cor.test(rest.dvarsme.020$age, rest.dvarsme.020$MeanDvars, method=c("pearson"))
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
# 0.1946180 0.5009552
# sample estimates:
#   cor 
# 0.3573604 

cor.test(rest.dvarsme.020$age, rest.dvarsme.020$MeanDvars, method=c("spearman"),  exact=FALSE)
# data:  rest.dvarsme.020$age and rest.dvarsme.020$MeanDvars
# S = 176350, p-value = 2.606e-08
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.4710051 



# ---------------- Regression with Movie data, FD=0.20 ----------------------------
# --- FD=0.20
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.df.fd.020 <- read.csv(("FD_means_FD020_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.df.fd.020)
movie.fd.020 <- movie.df.fd.020[ which(movie.df.fd.020$exclude=='no' ),]
head(movie.fd.020)
nrow(movie.fd.020) # 126

library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(movie.fd.020, aes(x=age, y=MeanFD)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ #coord_cartesian(ylim=c(0,0.30)) +
  scale_y_continuous(limits = c(0,0.3), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
#plot+ stat_cor(method = "pearson", label.x = 14, label.y = 0.26)
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 0.3, size = 4.5)
plot.dvars

png("FD020_movie_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()



scatter.smooth(x=movie.fd.020$age, y=movie.fd.020$MeanFD, main="fd ~ Age")  # scatterplot
cor(movie.fd.020$age, movie.fd.020$MeanFD) 
-0.3655663

cor.test(movie.fd.020$age, movie.fd.020$MeanFD, method=c("pearson"))
# t = -5.6679, df = 155, p-value = 6.865e-08
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
# -0.5079922 -0.2036829
# sample estimates:
#   cor 
# -0.3655663 



cor.test(movie.fd.020$age, movie.fd.020$MeanFD, method=c("spearman"),  exact=FALSE)
# data:  movie.fd.020$age and movie.fd.020$MeanFD
# S = 431270, p-value = 0.0008462
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# -0.2936484 


# --- DVARSME
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.df.dvarsme.020 <- read.csv(("Dvars_means_FD020_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.df.dvarsme.020)
movie.dvarsme.020 <- movie.df.dvarsme.020[ which(movie.df.dvarsme.020$exclude=='no' ),]
head(movie.dvarsme.020)
nrow(movie.dvarsme.020) # 126

plot = ggplot(movie.dvarsme.020, aes(x=age, y=MeanDvars)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE) + # coord_cartesian(ylim=c(0.8,1.05)) +
  scale_y_continuous(limits = c(0.8,1.1), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean Dvars")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 1.1,  size = 4.5)
plot.dvars
#plot

png("FD020_movie_Dvars_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()


scatter.smooth(x=movie.dvarsme.020$age, y=movie.dvarsme.020$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(movie.dvarsme.020$age, movie.dvarsme.020$MeanDvars) 
0.2566051

cor.test(movie.dvarsme.020$age, movie.dvarsme.020$MeanDvars, method=c("pearson"))
# t = 2.6717, df = 155, p-value = 0.008352
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
# 0.08553723 0.41297677
# sample estimates:
#   cor 
# 0.2566051 

cor.test(movie.dvarsme.020$age, movie.dvarsme.020$MeanDvars, method=c("spearman"),  exact=FALSE)

# data:  movie.dvarsme.020$age and movie.dvarsme.020$MeanDvars
# S = 396440, p-value = 6.252e-07
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.3853214


#---------------------------------------------------------------------------
#------ QUANTIFY EFFECTS OF Age on  HEAD MOTION PARAMETERS: FD=0.18  --------
#---------------------------------------------------------------------------
# Merge CBIC and RU results for bold 1 (rest)
setwd("/Users/ss2569/Desktop/bold1_rest/1.original_files")
rest_CBIC <-read.csv(("CBIC.scrub018_bold1.bstats.use.header.csv"),header=TRUE)
rest_RU <-read.csv(("RU.scrub018_bold1.bstats.use.header.csv"),header=TRUE)
colnames(rest_CBIC) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(rest_CBIC)
colnames(rest_RU) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(rest_RU)

rest.FD018 = rbind(rest_CBIC, rest_RU)
head(rest.FD018)
str(rest.FD018)

rest.df = data.frame(rest.FD018$dvarsme, rest.FD018$SubjectID)
colnames(rest.df) <- c("dvarsme", "ID")
head(rest.df)

# rest.df = data.frame(rest.FD018$fd, rest.FD018$SubjectID)
# colnames(rest.df) <- c("fd", "ID")
# head(rest.df)

rest.df$age[rest.df$ID=="sub-NDARAE012DGA"]<-6.9
rest.df$age[rest.df$ID=="sub-NDARAG340ERT"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARAV610EY3"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARBE123PWH"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARBG188RA5"]<-12.9
rest.df$age[rest.df$ID=="sub-NDARBK082PDD"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARBK638HLZ"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARBU928LV0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARCA153NKE"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARCA690EBC"]<-12.3
rest.df$age[rest.df$ID=="sub-NDARCF052AE0"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARCG159AAP"]<-10
rest.df$age[rest.df$ID=="sub-NDARCG808HDJ"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARCL590LPD"]<-12
rest.df$age[rest.df$ID=="sub-NDARCM135DVC"]<-7.8
rest.df$age[rest.df$ID=="sub-NDARCM302VJ1"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARCR582GKJ"]<-15.6
rest.df$age[rest.df$ID=="sub-NDARCU118LMX"]<-9.2
rest.df$age[rest.df$ID=="sub-NDARCW933FD5"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARCW963FP9"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARDC704GKW"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARDH086ZKK"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARDL511UND"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARDR067YMC"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARDV245WJG"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARDY150ZP9"]<-12.4
rest.df$age[rest.df$ID=="sub-NDAREC964CRA"]<-8.4
rest.df$age[rest.df$ID=="sub-NDAREE675XRY"]<-11.5
rest.df$age[rest.df$ID=="sub-NDAREK801BPB"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARFG851ZNZ"]<-15.9
rest.df$age[rest.df$ID=="sub-NDARFM619GTV"]<-16.4
rest.df$age[rest.df$ID=="sub-NDARFM749LF3"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARFV780ABD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARFW972KFQ"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARFY009MNL"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARGB000CW8"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARGB441VVD"]<-19.5
rest.df$age[rest.df$ID=="sub-NDARGE536BGD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARGJ395FKP"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARGK041TPB"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARGL800LDW"]<-5.2
rest.df$age[rest.df$ID=="sub-NDARGM196JMM"]<-9.1
rest.df$age[rest.df$ID=="sub-NDARGX443CEU"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARGZ038DRL"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARHB764VZ2"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARHC825ZFZ"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARHD931FNA"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARHR372GJ7"]<-14.9
rest.df$age[rest.df$ID=="sub-NDARHU896TWV"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARHW270BD0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARHX963YU1"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARJC010YYF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARJE686DJL"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARJF517HC8"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARJL303FKR"]<-13.5
rest.df$age[rest.df$ID=="sub-NDARJP444DZM"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARJV268PNW"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARJV377HG4"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARJX258XF0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARJZ679KXJ"]<-13.2
rest.df$age[rest.df$ID=="sub-NDARKF909WM5"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARKN509RP9"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARKP815KPZ"]<-6.3
rest.df$age[rest.df$ID=="sub-NDARKY667THK"]<-18.1
rest.df$age[rest.df$ID=="sub-NDARLF446MT5"]<-9
rest.df$age[rest.df$ID=="sub-NDARLL720BGU"]<-6.6
rest.df$age[rest.df$ID=="sub-NDARLM196YRG"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARLR030EW6"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARLY483UNZ"]<-15.5
rest.df$age[rest.df$ID=="sub-NDARLZ701LJ3"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARMA449JDZ"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARMA449YB6"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARMH249AWF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARMK825WAX"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARMM137PT6"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARMT784NED"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARMU053YEU"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARMV319CAT"]<-20.5
rest.df$age[rest.df$ID=="sub-NDARMV605LGH"]<-14.4
rest.df$age[rest.df$ID=="sub-NDARMW178UDD"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARND348HB3"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARNE758RD6"]<-11
rest.df$age[rest.df$ID=="sub-NDARNF873FCV"]<-17.1
rest.df$age[rest.df$ID=="sub-NDARNH147WGN"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARNL134VF0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARNR734JZH"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARNT541VT2"]<-13.9
rest.df$age[rest.df$ID=="sub-NDARPC817XZ5"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARPE056ACA"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARPF937BDQ"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARPL215MTH"]<-10.3
rest.df$age[rest.df$ID=="sub-NDARPW577WJ7"]<-9.9
rest.df$age[rest.df$ID=="sub-NDARPW786GC4"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARRC295CHW"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARRD326KB9"]<-13
rest.df$age[rest.df$ID=="sub-NDARRG199RU4"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARRJ989YPA"]<-18.3
rest.df$age[rest.df$ID=="sub-NDARRK213WCF"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARRK882CLT"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARRP818DWL"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARRU979UBW"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARRV480PU1"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARRW680PHD"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARRW940BL6"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARRY006EMB"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARRY280KNW"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARTE785ZMJ"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARTG679NKQ"]<-16.7
rest.df$age[rest.df$ID=="sub-NDARTH473LF8"]<-11.4
rest.df$age[rest.df$ID=="sub-NDARTK933KL9"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARTU777GVV"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARTW889JN9"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARTX659HAF"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARUC851WHU"]<-17.7
rest.df$age[rest.df$ID=="sub-NDARUG323DM3"]<-6.5
rest.df$age[rest.df$ID=="sub-NDARUJ779NM0"]<-11.5
rest.df$age[rest.df$ID=="sub-NDARUL456EER"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARUM791WPF"]<-20.3
rest.df$age[rest.df$ID=="sub-NDARUP249AMD"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARUR987CDM"]<-12.7
rest.df$age[rest.df$ID=="sub-NDARUT470BM4"]<-15
rest.df$age[rest.df$ID=="sub-NDARUV041YCY"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARUW816MP3"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARVB151GXF"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARVC195NLH"]<-17
rest.df$age[rest.df$ID=="sub-NDARVC711ZK0"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARVT488RXJ"]<-17.6
rest.df$age[rest.df$ID=="sub-NDARWA622HHZ"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARWG798MJG"]<-13.6
rest.df$age[rest.df$ID=="sub-NDARWH725TXP"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARWN523GVF"]<-10.5
rest.df$age[rest.df$ID=="sub-NDARWP595TE6"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARWR247CE1"]<-16.5
rest.df$age[rest.df$ID=="sub-NDARWR678HLF"]<-16.1
rest.df$age[rest.df$ID=="sub-NDARXB692PXC"]<-5.9
rest.df$age[rest.df$ID=="sub-NDARXD502MC1"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARXE193CZ1"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXF203DCD"]<-13.8
rest.df$age[rest.df$ID=="sub-NDARXH597ML1"]<-10.9
rest.df$age[rest.df$ID=="sub-NDARXR346UT5"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARXR637JER"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARXU018RGY"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARXV294YRJ"]<-17.2
rest.df$age[rest.df$ID=="sub-NDARXY532ZTT"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXZ902NFM"]<-11.1
rest.df$age[rest.df$ID=="sub-NDARYA503XVQ"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARYA955CY1"]<-15.4
rest.df$age[rest.df$ID=="sub-NDARYH697TPA"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARYL124VM6"]<-5.8
rest.df$age[rest.df$ID=="sub-NDARYL758JGG"]<-14.6
rest.df$age[rest.df$ID=="sub-NDARYM277DEA"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARYR829KD8"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARYU120NDA"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARZE963MEU"]<-15.3
rest.df$age[rest.df$ID=="sub-NDARZJ016GL0"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARZM903TNL"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(rest.df, file = "Dvars_RU_CBIC_FD018_bold1.bstats.use.header.csv")
tail(rest.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(rest.df)

# # use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
                     "MeanDvars" = mean(dvarsme))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "Dvars_means_FD018_RU_CBIC_bold1.bstats.use.header.csv")


# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
#                      "MeanFD" = mean(fd))
# head(mean.bySubj, 44)
# str(mean.bySubj)
#write.csv(mean.bySubj, file = "FD_means_FD018_RU_CBIC_bold1.bstats.use.header.csv")


# ------ Merge CBIC And RU results for bold 6 (movie)
setwd("/Users/ss2569/Desktop/bold6_movie/1.original_files")
movie_CBIC <-read.csv(("CBIC.scrub018_bold6.bstats.use.header.csv"),header=TRUE)
movie_RU <-read.csv(("RU.scrub018_bold6.bstats.use.header.csv"),header=TRUE)
colnames(movie_CBIC) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(movie_CBIC)
colnames(movie_RU) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(movie_RU)

movie.FD018 = rbind(movie_CBIC, movie_RU)
head(movie.FD018)
str(movie.FD018)

movie.df = data.frame(movie.FD018$dvarsme, movie.FD018$SubjectID)
colnames(movie.df) <- c("dvarsme", "ID")
head(movie.df)

# movie.df = data.frame(movie.FD018$fd, movie.FD018$SubjectID)
# colnames(movie.df) <- c("fd", "ID")
# head(movie.df)

movie.df$age[movie.df$ID=="sub-NDARAE012DGA"]<-6.9
movie.df$age[movie.df$ID=="sub-NDARAG340ERT"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARAV610EY3"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARBE123PWH"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARBG188RA5"]<-12.9
movie.df$age[movie.df$ID=="sub-NDARBK082PDD"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARBK638HLZ"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARBU928LV0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARCA153NKE"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARCA690EBC"]<-12.3
movie.df$age[movie.df$ID=="sub-NDARCF052AE0"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARCG159AAP"]<-10
movie.df$age[movie.df$ID=="sub-NDARCG808HDJ"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARCL590LPD"]<-12
movie.df$age[movie.df$ID=="sub-NDARCM135DVC"]<-7.8
movie.df$age[movie.df$ID=="sub-NDARCM302VJ1"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARCR582GKJ"]<-15.6
movie.df$age[movie.df$ID=="sub-NDARCU118LMX"]<-9.2
movie.df$age[movie.df$ID=="sub-NDARCW933FD5"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARCW963FP9"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARDC704GKW"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARDH086ZKK"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARDL511UND"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARDR067YMC"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARDV245WJG"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARDY150ZP9"]<-12.4
movie.df$age[movie.df$ID=="sub-NDAREC964CRA"]<-8.4
movie.df$age[movie.df$ID=="sub-NDAREE675XRY"]<-11.5
movie.df$age[movie.df$ID=="sub-NDAREK801BPB"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARFG851ZNZ"]<-15.9
movie.df$age[movie.df$ID=="sub-NDARFM619GTV"]<-16.4
movie.df$age[movie.df$ID=="sub-NDARFM749LF3"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARFV780ABD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARFW972KFQ"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARFY009MNL"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARGB000CW8"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARGB441VVD"]<-19.5
movie.df$age[movie.df$ID=="sub-NDARGE536BGD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARGJ395FKP"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARGK041TPB"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARGL800LDW"]<-5.2
movie.df$age[movie.df$ID=="sub-NDARGM196JMM"]<-9.1
movie.df$age[movie.df$ID=="sub-NDARGX443CEU"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARGZ038DRL"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARHB764VZ2"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARHC825ZFZ"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARHD931FNA"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARHR372GJ7"]<-14.9
movie.df$age[movie.df$ID=="sub-NDARHU896TWV"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARHW270BD0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARHX963YU1"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARJC010YYF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARJE686DJL"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARJF517HC8"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARJL303FKR"]<-13.5
movie.df$age[movie.df$ID=="sub-NDARJP444DZM"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARJV268PNW"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARJV377HG4"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARJX258XF0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARJZ679KXJ"]<-13.2
movie.df$age[movie.df$ID=="sub-NDARKF909WM5"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARKN509RP9"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARKP815KPZ"]<-6.3
movie.df$age[movie.df$ID=="sub-NDARKY667THK"]<-18.1
movie.df$age[movie.df$ID=="sub-NDARLF446MT5"]<-9
movie.df$age[movie.df$ID=="sub-NDARLL720BGU"]<-6.6
movie.df$age[movie.df$ID=="sub-NDARLM196YRG"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARLR030EW6"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARLY483UNZ"]<-15.5
movie.df$age[movie.df$ID=="sub-NDARLZ701LJ3"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARMA449JDZ"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARMA449YB6"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARMH249AWF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARMK825WAX"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARMM137PT6"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARMT784NED"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARMU053YEU"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARMV319CAT"]<-20.5
movie.df$age[movie.df$ID=="sub-NDARMV605LGH"]<-14.4
movie.df$age[movie.df$ID=="sub-NDARMW178UDD"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARND348HB3"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARNE758RD6"]<-11
movie.df$age[movie.df$ID=="sub-NDARNF873FCV"]<-17.1
movie.df$age[movie.df$ID=="sub-NDARNH147WGN"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARNL134VF0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARNR734JZH"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARNT541VT2"]<-13.9
movie.df$age[movie.df$ID=="sub-NDARPC817XZ5"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARPE056ACA"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARPF937BDQ"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARPL215MTH"]<-10.3
movie.df$age[movie.df$ID=="sub-NDARPW577WJ7"]<-9.9
movie.df$age[movie.df$ID=="sub-NDARPW786GC4"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARRC295CHW"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARRD326KB9"]<-13
movie.df$age[movie.df$ID=="sub-NDARRG199RU4"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARRJ989YPA"]<-18.3
movie.df$age[movie.df$ID=="sub-NDARRK213WCF"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARRK882CLT"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARRP818DWL"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARRU979UBW"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARRV480PU1"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARRW680PHD"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARRW940BL6"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARRY006EMB"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARRY280KNW"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARTE785ZMJ"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARTG679NKQ"]<-16.7
movie.df$age[movie.df$ID=="sub-NDARTH473LF8"]<-11.4
movie.df$age[movie.df$ID=="sub-NDARTK933KL9"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARTU777GVV"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARTW889JN9"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARTX659HAF"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARUC851WHU"]<-17.7
movie.df$age[movie.df$ID=="sub-NDARUG323DM3"]<-6.5
movie.df$age[movie.df$ID=="sub-NDARUJ779NM0"]<-11.5
movie.df$age[movie.df$ID=="sub-NDARUL456EER"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARUM791WPF"]<-20.3
movie.df$age[movie.df$ID=="sub-NDARUP249AMD"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARUR987CDM"]<-12.7
movie.df$age[movie.df$ID=="sub-NDARUT470BM4"]<-15
movie.df$age[movie.df$ID=="sub-NDARUV041YCY"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARUW816MP3"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARVB151GXF"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARVC195NLH"]<-17
movie.df$age[movie.df$ID=="sub-NDARVC711ZK0"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARVT488RXJ"]<-17.6
movie.df$age[movie.df$ID=="sub-NDARWA622HHZ"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARWG798MJG"]<-13.6
movie.df$age[movie.df$ID=="sub-NDARWH725TXP"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARWN523GVF"]<-10.5
movie.df$age[movie.df$ID=="sub-NDARWP595TE6"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARWR247CE1"]<-16.5
movie.df$age[movie.df$ID=="sub-NDARWR678HLF"]<-16.1
movie.df$age[movie.df$ID=="sub-NDARXB692PXC"]<-5.9
movie.df$age[movie.df$ID=="sub-NDARXD502MC1"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARXE193CZ1"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXF203DCD"]<-13.8
movie.df$age[movie.df$ID=="sub-NDARXH597ML1"]<-10.9
movie.df$age[movie.df$ID=="sub-NDARXR346UT5"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARXR637JER"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARXU018RGY"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARXV294YRJ"]<-17.2
movie.df$age[movie.df$ID=="sub-NDARXY532ZTT"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXZ902NFM"]<-11.1
movie.df$age[movie.df$ID=="sub-NDARYA503XVQ"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARYA955CY1"]<-15.4
movie.df$age[movie.df$ID=="sub-NDARYH697TPA"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARYL124VM6"]<-5.8
movie.df$age[movie.df$ID=="sub-NDARYL758JGG"]<-14.6
movie.df$age[movie.df$ID=="sub-NDARYM277DEA"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARYR829KD8"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARYU120NDA"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARZE963MEU"]<-15.3
movie.df$age[movie.df$ID=="sub-NDARZJ016GL0"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARZM903TNL"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(movie.df, file = "Dvars_RU_CBIC_FD018_bold6.bstats.use.header.csv")
tail(movie.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(movie.df)

# # use ddply() to calculate FC means for each subject, averaging over Networks for both movie and movie
mean.bySubj <- ddply(movie.df, .(ID, age), summarise,
                     "MeanDvars" = mean(dvarsme))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "Dvars_means_FD018_RU_CBIC_bold6.bstats.use.header.csv")

# use ddply() to calculate FC means for each subject, averaging over Networks for both movie and movie
# mean.bySubj <- ddply(movie.df, .(ID, age), summarise,
#                      "MeanFD" = mean(fd))
# head(mean.bySubj, 44)
# str(mean.bySubj)
# #write.csv(mean.bySubj, file = "FD_means_FD018_RU_CBIC_bold6.bstats.use.header.csv")

# ---------------- Regression with Rest data, FD=0.18 ----------------------------
# --- FD=0.18
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.df.fd.018 <- read.csv(("FD_means_FD018_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.df.fd.018)
rest.fd.018 <- rest.df.fd.018[ which(rest.df.fd.018$exclude=='no' ),]
head(rest.fd.018)
nrow(rest.fd.018) # 114


plot = ggplot(rest.fd.018, aes(x=age, y=MeanFD)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(0,0.3), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
#plot+ stat_cor(method = "pearson", label.x = 14, label.y = 0.26)
plot.fd = plot + stat_cor(method = "pearson", label.x = 10, label.y = 0.3,  size = 4.5)
plot.fd

png("FD018_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()


scatter.smooth(x=rest.fd.018$age, y=rest.fd.018$MeanFD, main="fd ~ Age")  # scatterplot
cor(rest.fd.018$age, rest.fd.018$MeanFD) 


cor.test(rest.fd.018$age, rest.fd.018$MeanFD, method=c("pearson"))
# -0.5390499 -0.2267421
# sample estimates:
#   cor 
# -0.3942176 

cor.test(rest.fd.018$age, rest.fd.018$MeanFD, method=c("spearman"),  exact=FALSE)
# S = 344720, p-value = 1.282e-05
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# -0.3961681 

# --- DVARSME
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.df.dvarsme.018 <- read.csv(("Dvars_means_FD018_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.df.dvarsme.018)
rest.dvarsme.018 <- rest.df.dvarsme.018[ which(rest.df.dvarsme.018$exclude=='no' ),]
head(rest.dvarsme.018)
nrow(rest.dvarsme.018) # 114

plot = ggplot(rest.dvarsme.018, aes(x=age, y=MeanDvars)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE) + 
  scale_y_continuous(limits = c(0.8,1.1), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean Dvars")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 1.1,  size = 4.5)
plot.dvars
#plot

png("FD018_Rest_Dvars_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()


scatter.smooth(x=rest.dvarsme.018$age, y=rest.dvarsme.018$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(rest.dvarsme.018$age, rest.dvarsme.018$MeanDvars) 
0.3945809
cor.test(rest.dvarsme.018$age, rest.dvarsme.018$MeanDvars, method=c("pearson"))

cor.test(rest.dvarsme.018$age, rest.dvarsme.018$MeanDvars, method=c("spearman"),  exact=FALSE)
# S = 128650, p-value = 7.034e-08
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.4789339 



# ---------------- Regression with Movie data, FD=0.18 ----------------------------
# --- FD=0.18
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.df.fd.018 <- read.csv(("FD_means_FD018_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.df.fd.018)
movie.fd.018 <- movie.df.fd.018[ which(movie.df.fd.018$exclude=='no' ),]
head(movie.fd.018)
nrow(movie.fd.018) # 114

library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(movie.fd.018, aes(x=age, y=MeanFD)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ #coord_cartesian(ylim=c(0,0.30)) +
  scale_y_continuous(limits = c(0,0.3), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
#plot+ stat_cor(method = "pearson", label.x = 14, label.y = 0.26)
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 0.3, size = 4.5)
plot.dvars

png("FD018_movie_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()

scatter.smooth(x=movie.fd.018$age, y=movie.fd.018$MeanFD, main="fd ~ Age")  # scatterplot
cor(movie.fd.018$age, movie.fd.018$MeanFD) 

cor.test(movie.fd.018$age, movie.fd.018$MeanFD, method=c("pearson"))
-0.3196701

cor.test(movie.fd.05$age, movie.fd.05$MeanFD, method=c("spearman"),  exact=FALSE)


# --- DVARSME
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.dvarsme.018 <- read.csv(("Dvars_means_FD018_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.dvarsme.018)
movie.dvarsme.018 <- movie.dvarsme.018[ which(movie.dvarsme.018$exclude=='no' ),]
head(movie.dvarsme.018)
nrow(movie.dvarsme.018) # 142

plot = ggplot(movie.dvarsme.018, aes(x=age, y=MeanDvars)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE) + # coord_cartesian(ylim=c(0.8,1.05)) +
  scale_y_continuous(limits = c(0.8,1.1), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean Dvars")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 1.1,  size = 4.5)
plot.dvars

png("FD018_movie_Dvars_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()

scatter.smooth(x=movie.dvarsme.018$age, y=movie.dvarsme.018$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(movie.dvarsme.018$age, movie.dvarsme.018$MeanDvars) 
0.2793486

cor.test(movie.dvarsme.018$age, movie.dvarsme.018$MeanDvars, method=c("pearson"))


cor.test(movie.dvarsme.018$age, movie.dvarsme.018$MeanDvars, method=c("spearman"),  exact=FALSE)



#---------------------------------------------------------------------------
#------ QUANTIFY EFFECTS OF Age on  HEAD MOTION PARAMETERS: FD=0.15  --------
#---------------------------------------------------------------------------
# Merge CBIC and RU results for bold 1 (rest)
setwd("/Users/ss2569/Desktop/bold1_rest/1.original_files")
rest_CBIC <-read.csv(("CBIC.scrub015_bold1.bstats.use.header.csv"),header=TRUE)
rest_RU <-read.csv(("RU.scrub015_bold1.bstats.use.header.csv"),header=TRUE)
colnames(rest_CBIC) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(rest_CBIC)
colnames(rest_RU) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(rest_RU)

rest.FD015 = rbind(rest_CBIC, rest_RU)
head(rest.FD015)
str(rest.FD015)

rest.df = data.frame(rest.FD015$dvarsme, rest.FD015$SubjectID)
colnames(rest.df) <- c("dvarsme", "ID")
head(rest.df)

# rest.df = data.frame(rest.FD015$fd, rest.FD015$SubjectID)
# colnames(rest.df) <- c("fd", "ID")
# head(rest.df)

rest.df$age[rest.df$ID=="sub-NDARAE012DGA"]<-6.9
rest.df$age[rest.df$ID=="sub-NDARAG340ERT"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARAV610EY3"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARBE123PWH"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARBG188RA5"]<-12.9
rest.df$age[rest.df$ID=="sub-NDARBK082PDD"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARBK638HLZ"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARBU928LV0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARCA153NKE"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARCA690EBC"]<-12.3
rest.df$age[rest.df$ID=="sub-NDARCF052AE0"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARCG159AAP"]<-10
rest.df$age[rest.df$ID=="sub-NDARCG808HDJ"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARCL590LPD"]<-12
rest.df$age[rest.df$ID=="sub-NDARCM135DVC"]<-7.8
rest.df$age[rest.df$ID=="sub-NDARCM302VJ1"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARCR582GKJ"]<-15.6
rest.df$age[rest.df$ID=="sub-NDARCU118LMX"]<-9.2
rest.df$age[rest.df$ID=="sub-NDARCW933FD5"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARCW963FP9"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARDC704GKW"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARDH086ZKK"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARDL511UND"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARDR067YMC"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARDV245WJG"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARDY150ZP9"]<-12.4
rest.df$age[rest.df$ID=="sub-NDAREC964CRA"]<-8.4
rest.df$age[rest.df$ID=="sub-NDAREE675XRY"]<-11.5
rest.df$age[rest.df$ID=="sub-NDAREK801BPB"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARFG851ZNZ"]<-15.9
rest.df$age[rest.df$ID=="sub-NDARFM619GTV"]<-16.4
rest.df$age[rest.df$ID=="sub-NDARFM749LF3"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARFV780ABD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARFW972KFQ"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARFY009MNL"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARGB000CW8"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARGB441VVD"]<-19.5
rest.df$age[rest.df$ID=="sub-NDARGE536BGD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARGJ395FKP"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARGK041TPB"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARGL800LDW"]<-5.2
rest.df$age[rest.df$ID=="sub-NDARGM196JMM"]<-9.1
rest.df$age[rest.df$ID=="sub-NDARGX443CEU"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARGZ038DRL"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARHB764VZ2"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARHC825ZFZ"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARHD931FNA"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARHR372GJ7"]<-14.9
rest.df$age[rest.df$ID=="sub-NDARHU896TWV"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARHW270BD0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARHX963YU1"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARJC010YYF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARJE686DJL"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARJF517HC8"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARJL303FKR"]<-13.5
rest.df$age[rest.df$ID=="sub-NDARJP444DZM"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARJV268PNW"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARJV377HG4"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARJX258XF0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARJZ679KXJ"]<-13.2
rest.df$age[rest.df$ID=="sub-NDARKF909WM5"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARKN509RP9"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARKP815KPZ"]<-6.3
rest.df$age[rest.df$ID=="sub-NDARKY667THK"]<-18.1
rest.df$age[rest.df$ID=="sub-NDARLF446MT5"]<-9
rest.df$age[rest.df$ID=="sub-NDARLL720BGU"]<-6.6
rest.df$age[rest.df$ID=="sub-NDARLM196YRG"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARLR030EW6"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARLY483UNZ"]<-15.5
rest.df$age[rest.df$ID=="sub-NDARLZ701LJ3"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARMA449JDZ"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARMA449YB6"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARMH249AWF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARMK825WAX"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARMM137PT6"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARMT784NED"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARMU053YEU"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARMV319CAT"]<-20.5
rest.df$age[rest.df$ID=="sub-NDARMV605LGH"]<-14.4
rest.df$age[rest.df$ID=="sub-NDARMW178UDD"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARND348HB3"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARNE758RD6"]<-11
rest.df$age[rest.df$ID=="sub-NDARNF873FCV"]<-17.1
rest.df$age[rest.df$ID=="sub-NDARNH147WGN"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARNL134VF0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARNR734JZH"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARNT541VT2"]<-13.9
rest.df$age[rest.df$ID=="sub-NDARPC817XZ5"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARPE056ACA"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARPF937BDQ"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARPL215MTH"]<-10.3
rest.df$age[rest.df$ID=="sub-NDARPW577WJ7"]<-9.9
rest.df$age[rest.df$ID=="sub-NDARPW786GC4"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARRC295CHW"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARRD326KB9"]<-13
rest.df$age[rest.df$ID=="sub-NDARRG199RU4"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARRJ989YPA"]<-18.3
rest.df$age[rest.df$ID=="sub-NDARRK213WCF"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARRK882CLT"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARRP818DWL"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARRU979UBW"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARRV480PU1"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARRW680PHD"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARRW940BL6"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARRY006EMB"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARRY280KNW"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARTE785ZMJ"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARTG679NKQ"]<-16.7
rest.df$age[rest.df$ID=="sub-NDARTH473LF8"]<-11.4
rest.df$age[rest.df$ID=="sub-NDARTK933KL9"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARTU777GVV"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARTW889JN9"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARTX659HAF"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARUC851WHU"]<-17.7
rest.df$age[rest.df$ID=="sub-NDARUG323DM3"]<-6.5
rest.df$age[rest.df$ID=="sub-NDARUJ779NM0"]<-11.5
rest.df$age[rest.df$ID=="sub-NDARUL456EER"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARUM791WPF"]<-20.3
rest.df$age[rest.df$ID=="sub-NDARUP249AMD"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARUR987CDM"]<-12.7
rest.df$age[rest.df$ID=="sub-NDARUT470BM4"]<-15
rest.df$age[rest.df$ID=="sub-NDARUV041YCY"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARUW816MP3"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARVB151GXF"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARVC195NLH"]<-17
rest.df$age[rest.df$ID=="sub-NDARVC711ZK0"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARVT488RXJ"]<-17.6
rest.df$age[rest.df$ID=="sub-NDARWA622HHZ"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARWG798MJG"]<-13.6
rest.df$age[rest.df$ID=="sub-NDARWH725TXP"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARWN523GVF"]<-10.5
rest.df$age[rest.df$ID=="sub-NDARWP595TE6"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARWR247CE1"]<-16.5
rest.df$age[rest.df$ID=="sub-NDARWR678HLF"]<-16.1
rest.df$age[rest.df$ID=="sub-NDARXB692PXC"]<-5.9
rest.df$age[rest.df$ID=="sub-NDARXD502MC1"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARXE193CZ1"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXF203DCD"]<-13.8
rest.df$age[rest.df$ID=="sub-NDARXH597ML1"]<-10.9
rest.df$age[rest.df$ID=="sub-NDARXR346UT5"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARXR637JER"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARXU018RGY"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARXV294YRJ"]<-17.2
rest.df$age[rest.df$ID=="sub-NDARXY532ZTT"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXZ902NFM"]<-11.1
rest.df$age[rest.df$ID=="sub-NDARYA503XVQ"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARYA955CY1"]<-15.4
rest.df$age[rest.df$ID=="sub-NDARYH697TPA"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARYL124VM6"]<-5.8
rest.df$age[rest.df$ID=="sub-NDARYL758JGG"]<-14.6
rest.df$age[rest.df$ID=="sub-NDARYM277DEA"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARYR829KD8"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARYU120NDA"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARZE963MEU"]<-15.3
rest.df$age[rest.df$ID=="sub-NDARZJ016GL0"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARZM903TNL"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(rest.df, file = "Dvars_RU_CBIC_FD015_bold1.bstats.use.header.csv")
tail(rest.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(rest.df)

# # use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
                     "MeanDvars" = mean(dvarsme))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "Dvars_means_FD015_RU_CBIC_bold1.bstats.use.header.csv")


# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
#                      "MeanFD" = mean(fd))
# head(mean.bySubj, 44)
# str(mean.bySubj)
#write.csv(mean.bySubj, file = "FD_means_FD015_RU_CBIC_bold1.bstats.use.header.csv")


# ------ Merge CBIC And RU results for bold 6 (movie)
setwd("/Users/ss2569/Desktop/bold6_movie/1.original_files")
movie_CBIC <-read.csv(("CBIC.scrub015_bold6.bstats.use.header.csv"),header=TRUE)
movie_RU <-read.csv(("RU.scrub015_bold6.bstats.use.header.csv"),header=TRUE)
colnames(movie_CBIC) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(movie_CBIC)
colnames(movie_RU) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(movie_RU)

movie.FD015 = rbind(movie_CBIC, movie_RU)
head(movie.FD015)
str(movie.FD015)

movie.df = data.frame(movie.FD015$dvarsme, movie.FD015$SubjectID)
colnames(movie.df) <- c("dvarsme", "ID")
head(movie.df)

# movie.df = data.frame(movie.FD015$fd, movie.FD015$SubjectID)
# colnames(movie.df) <- c("fd", "ID")
# head(movie.df)

movie.df$age[movie.df$ID=="sub-NDARAE012DGA"]<-6.9
movie.df$age[movie.df$ID=="sub-NDARAG340ERT"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARAV610EY3"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARBE123PWH"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARBG188RA5"]<-12.9
movie.df$age[movie.df$ID=="sub-NDARBK082PDD"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARBK638HLZ"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARBU928LV0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARCA153NKE"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARCA690EBC"]<-12.3
movie.df$age[movie.df$ID=="sub-NDARCF052AE0"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARCG159AAP"]<-10
movie.df$age[movie.df$ID=="sub-NDARCG808HDJ"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARCL590LPD"]<-12
movie.df$age[movie.df$ID=="sub-NDARCM135DVC"]<-7.8
movie.df$age[movie.df$ID=="sub-NDARCM302VJ1"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARCR582GKJ"]<-15.6
movie.df$age[movie.df$ID=="sub-NDARCU118LMX"]<-9.2
movie.df$age[movie.df$ID=="sub-NDARCW933FD5"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARCW963FP9"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARDC704GKW"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARDH086ZKK"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARDL511UND"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARDR067YMC"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARDV245WJG"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARDY150ZP9"]<-12.4
movie.df$age[movie.df$ID=="sub-NDAREC964CRA"]<-8.4
movie.df$age[movie.df$ID=="sub-NDAREE675XRY"]<-11.5
movie.df$age[movie.df$ID=="sub-NDAREK801BPB"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARFG851ZNZ"]<-15.9
movie.df$age[movie.df$ID=="sub-NDARFM619GTV"]<-16.4
movie.df$age[movie.df$ID=="sub-NDARFM749LF3"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARFV780ABD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARFW972KFQ"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARFY009MNL"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARGB000CW8"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARGB441VVD"]<-19.5
movie.df$age[movie.df$ID=="sub-NDARGE536BGD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARGJ395FKP"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARGK041TPB"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARGL800LDW"]<-5.2
movie.df$age[movie.df$ID=="sub-NDARGM196JMM"]<-9.1
movie.df$age[movie.df$ID=="sub-NDARGX443CEU"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARGZ038DRL"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARHB764VZ2"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARHC825ZFZ"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARHD931FNA"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARHR372GJ7"]<-14.9
movie.df$age[movie.df$ID=="sub-NDARHU896TWV"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARHW270BD0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARHX963YU1"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARJC010YYF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARJE686DJL"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARJF517HC8"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARJL303FKR"]<-13.5
movie.df$age[movie.df$ID=="sub-NDARJP444DZM"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARJV268PNW"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARJV377HG4"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARJX258XF0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARJZ679KXJ"]<-13.2
movie.df$age[movie.df$ID=="sub-NDARKF909WM5"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARKN509RP9"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARKP815KPZ"]<-6.3
movie.df$age[movie.df$ID=="sub-NDARKY667THK"]<-18.1
movie.df$age[movie.df$ID=="sub-NDARLF446MT5"]<-9
movie.df$age[movie.df$ID=="sub-NDARLL720BGU"]<-6.6
movie.df$age[movie.df$ID=="sub-NDARLM196YRG"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARLR030EW6"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARLY483UNZ"]<-15.5
movie.df$age[movie.df$ID=="sub-NDARLZ701LJ3"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARMA449JDZ"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARMA449YB6"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARMH249AWF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARMK825WAX"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARMM137PT6"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARMT784NED"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARMU053YEU"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARMV319CAT"]<-20.5
movie.df$age[movie.df$ID=="sub-NDARMV605LGH"]<-14.4
movie.df$age[movie.df$ID=="sub-NDARMW178UDD"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARND348HB3"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARNE758RD6"]<-11
movie.df$age[movie.df$ID=="sub-NDARNF873FCV"]<-17.1
movie.df$age[movie.df$ID=="sub-NDARNH147WGN"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARNL134VF0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARNR734JZH"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARNT541VT2"]<-13.9
movie.df$age[movie.df$ID=="sub-NDARPC817XZ5"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARPE056ACA"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARPF937BDQ"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARPL215MTH"]<-10.3
movie.df$age[movie.df$ID=="sub-NDARPW577WJ7"]<-9.9
movie.df$age[movie.df$ID=="sub-NDARPW786GC4"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARRC295CHW"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARRD326KB9"]<-13
movie.df$age[movie.df$ID=="sub-NDARRG199RU4"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARRJ989YPA"]<-18.3
movie.df$age[movie.df$ID=="sub-NDARRK213WCF"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARRK882CLT"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARRP818DWL"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARRU979UBW"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARRV480PU1"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARRW680PHD"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARRW940BL6"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARRY006EMB"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARRY280KNW"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARTE785ZMJ"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARTG679NKQ"]<-16.7
movie.df$age[movie.df$ID=="sub-NDARTH473LF8"]<-11.4
movie.df$age[movie.df$ID=="sub-NDARTK933KL9"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARTU777GVV"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARTW889JN9"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARTX659HAF"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARUC851WHU"]<-17.7
movie.df$age[movie.df$ID=="sub-NDARUG323DM3"]<-6.5
movie.df$age[movie.df$ID=="sub-NDARUJ779NM0"]<-11.5
movie.df$age[movie.df$ID=="sub-NDARUL456EER"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARUM791WPF"]<-20.3
movie.df$age[movie.df$ID=="sub-NDARUP249AMD"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARUR987CDM"]<-12.7
movie.df$age[movie.df$ID=="sub-NDARUT470BM4"]<-15
movie.df$age[movie.df$ID=="sub-NDARUV041YCY"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARUW816MP3"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARVB151GXF"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARVC195NLH"]<-17
movie.df$age[movie.df$ID=="sub-NDARVC711ZK0"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARVT488RXJ"]<-17.6
movie.df$age[movie.df$ID=="sub-NDARWA622HHZ"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARWG798MJG"]<-13.6
movie.df$age[movie.df$ID=="sub-NDARWH725TXP"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARWN523GVF"]<-10.5
movie.df$age[movie.df$ID=="sub-NDARWP595TE6"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARWR247CE1"]<-16.5
movie.df$age[movie.df$ID=="sub-NDARWR678HLF"]<-16.1
movie.df$age[movie.df$ID=="sub-NDARXB692PXC"]<-5.9
movie.df$age[movie.df$ID=="sub-NDARXD502MC1"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARXE193CZ1"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXF203DCD"]<-13.8
movie.df$age[movie.df$ID=="sub-NDARXH597ML1"]<-10.9
movie.df$age[movie.df$ID=="sub-NDARXR346UT5"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARXR637JER"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARXU018RGY"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARXV294YRJ"]<-17.2
movie.df$age[movie.df$ID=="sub-NDARXY532ZTT"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXZ902NFM"]<-11.1
movie.df$age[movie.df$ID=="sub-NDARYA503XVQ"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARYA955CY1"]<-15.4
movie.df$age[movie.df$ID=="sub-NDARYH697TPA"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARYL124VM6"]<-5.8
movie.df$age[movie.df$ID=="sub-NDARYL758JGG"]<-14.6
movie.df$age[movie.df$ID=="sub-NDARYM277DEA"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARYR829KD8"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARYU120NDA"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARZE963MEU"]<-15.3
movie.df$age[movie.df$ID=="sub-NDARZJ016GL0"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARZM903TNL"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(movie.df, file = "Dvars_RU_CBIC_FD015_bold6.bstats.use.header.csv")
tail(movie.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(movie.df)

# # use ddply() to calculate FC means for each subject, averaging over Networks for both movie and movie
mean.bySubj <- ddply(movie.df, .(ID, age), summarise,
                     "MeanDvars" = mean(dvarsme))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "Dvars_means_FD015_RU_CBIC_bold6.bstats.use.header.csv")

# use ddply() to calculate FC means for each subject, averaging over Networks for both movie and movie
# mean.bySubj <- ddply(movie.df, .(ID, age), summarise,
#                      "MeanFD" = mean(fd))
# head(mean.bySubj, 44)
# str(mean.bySubj)
#write.csv(mean.bySubj, file = "FD_means_FD015_RU_CBIC_bold6.bstats.use.header.csv")


# ---------------- Regression with Rest data, FD=0.15 ----------------------------
# --- FD=0.15
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.df.fd.015 <- read.csv(("FD_means_FD015_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.df.fd.015)
rest.fd.015 <- rest.df.fd.015[ which(rest.df.fd.015$exclude=='no' ),]
head(rest.fd.015)
nrow(rest.fd.015) # 83

plot = ggplot(rest.fd.015, aes(x=age, y=MeanFD)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ 
  scale_y_continuous(limits = c(0,0.3), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25) #+ theme_classic()
#plot+ stat_cor(method = "pearson", label.x = 14, label.y = 0.26)
plot.fd = plot + stat_cor(method = "pearson", label.x = 10, label.y = 0.3,  size = 4.5)
plot.fd

png("FD015_Rest_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.fd
dev.off()

scatter.smooth(x=rest.fd.015$age, y=rest.fd.015$MeanFD, main="fd ~ Age")  # scatterplot
cor(rest.fd.015$age, rest.fd.015$MeanFD) 
-0.3220133

cor.test(rest.fd.015$age, rest.fd.015$MeanFD, method=c("pearson"))
# t = -5.3033, df = 149, p-value = 4.034e-07
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
# -0.502782 -0.114260
# sample estimates:
#   cor 
# -0.3220133 

cor.test(rest.fd.015$age, rest.fd.015$MeanFD, method=c("spearman"),  exact=FALSE)
# data:  rest.fd.015$age and rest.fd.015$MeanFD
# S = 798600, p-value = 6.544e-07
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# -0.3917687 

# --- DVARSME
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.df.dvarsme.015 <- read.csv(("Dvars_means_FD015_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.df.dvarsme.015)
rest.dvarsme.015 <- rest.df.dvarsme.015[ which(rest.df.dvarsme.015$exclude=='no' ),]
head(rest.dvarsme.015)
nrow(rest.dvarsme.015) # 83

plot = ggplot(rest.dvarsme.015, aes(x=age, y=MeanDvars)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE) + 
  scale_y_continuous(limits = c(0.8,1.1), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean Dvars")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 1.1,  size = 4.5)
plot.dvars
#plot

png("FD015_Rest_Dvars_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()

scatter.smooth(x=rest.dvarsme.015$age, y=rest.dvarsme.015$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(rest.dvarsme.015$age, rest.dvarsme.015$MeanDvars) 
0.4105754

cor.test(rest.dvarsme.015$age, rest.dvarsme.015$MeanDvars, method=c("pearson"))
# 0.2138214 0.5753165
# sample estimates:
#   cor 
# 0.4105754  

cor.test(rest.dvarsme.015$age, rest.dvarsme.015$MeanDvars, method=c("spearman"),  exact=FALSE)
# data:  rest.dvarsme.015$age and rest.dvarsme.015$MeanDvars
# S = 49632, p-value = 4.602e-06
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.4791129 


# ---------------- Regression with Movie data, FD=0.15 ----------------------------
# --- FD=0.15
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.df.fd.015 <- read.csv(("FD_means_FD015_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.df.fd.015)
movie.fd.015 <- movie.df.fd.015[ which(movie.df.fd.015$exclude=='no' ),]
head(movie.fd.015)
nrow(movie.fd.015) # 83

library(ggplot2)
library(ggpubr)
library(extrafont)
plot = ggplot(movie.fd.015, aes(x=age, y=MeanFD)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE)+ #coord_cartesian(ylim=c(0,0.30)) +
  scale_y_continuous(limits = c(0,0.3), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean FD")  +
  theme_classic(base_size = 25)#+ theme_classic()
#plot+ stat_cor(method = "pearson", label.x = 14, label.y = 0.26)
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 0.3, size = 4.5)
plot.dvars

png("FD015_movie_FD_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()


scatter.smooth(x=movie.fd.015$age, y=movie.fd.015$MeanFD, main="fd ~ Age")  # scatterplot
cor(movie.fd.015$age, movie.fd.015$MeanFD) 
-0.248378

cor.test(movie.fd.015$age, movie.fd.015$MeanFD, method=c("pearson"))

cor.test(movie.fd.015$age, movie.fd.015$MeanFD, method=c("spearman"),  exact=FALSE)
# data:  movie.fd.015$age and movie.fd.015$MeanFD
# S = 109730, p-value = 0.1714
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# -0.1515629 


# --- DVARSME
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.df.dvarsme.015 <- read.csv(("Dvars_means_FD015_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.df.dvarsme.015)
movie.dvarsme.015 <- movie.df.dvarsme.015[ which(movie.df.dvarsme.015$exclude=='no' ),]
head(movie.dvarsme.015)
nrow(movie.dvarsme.015) # 83

plot = ggplot(movie.dvarsme.015, aes(x=age, y=MeanDvars)) + geom_point() +
  geom_smooth(method=lm, fullrange=TRUE) + # coord_cartesian(ylim=c(0.8,1.05)) +
  scale_y_continuous(limits = c(0.8,1.1), breaks=scales::pretty_breaks(n=2)) +
  labs(x="Age", y = "Mean Dvars")  +
  theme_classic(base_size = 25)#+ theme_classic()
plot.dvars = plot + stat_cor(method = "pearson", label.x = 12, label.y = 1.1,  size = 4.5)
plot.dvars
#plot

png("FD015_movie_Dvars_scatterplot.png", width = 7, height = 6, units = 'in', res = 800)
plot.dvars
dev.off()

scatter.smooth(x=movie.dvarsme.015$age, y=movie.dvarsme.015$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(movie.dvarsme.015$age, movie.dvarsme.015$MeanDvars) 
0.3923545

cor.test(movie.dvarsme.015$age, movie.dvarsme.015$MeanDvars, method=c("pearson"))

cor.test(movie.dvarsme.015$age, movie.dvarsme.015$MeanDvars, method=c("spearman"),  exact=FALSE)

# data:  movie.dvarsme.015$age and movie.dvarsme.015$MeanDvars
# S = 382130, p-value = 1.177e-07
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.386044





#---------------------------------------------------------------------------
#------ QUANTIFY EFFECTS OF Age on  HEAD MOTION PARAMETERS: FD=0.1  --------
#---------------------------------------------------------------------------
# Merge CBIC and RU results for bold 1 (rest)
setwd("/Users/ss2569/Desktop/bold1_rest/1.original_files")
rest_CBIC <-read.csv(("CBIC.scrub01_bold1.bstats.use.header.csv"),header=TRUE)
rest_RU <-read.csv(("RU.scrub01_bold1.bstats.use.header.csv"),header=TRUE)
colnames(rest_CBIC) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(rest_CBIC)
colnames(rest_RU) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(rest_RU)

rest.FD01 = rbind(rest_CBIC, rest_RU)
head(rest.FD01)
str(rest.FD01)

# rest.df = data.frame(rest.FD01$dvarsme, rest.FD01$SubjectID)
# colnames(rest.df) <- c("dvarsme", "ID")
# head(rest.df)

rest.df = data.frame(rest.FD01$fd, rest.FD01$SubjectID)
colnames(rest.df) <- c("fd", "ID")
head(rest.df)

rest.df$age[rest.df$ID=="sub-NDARAE012DGA"]<-6.9
rest.df$age[rest.df$ID=="sub-NDARAG340ERT"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARAV610EY3"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARBE123PWH"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARBG188RA5"]<-12.9
rest.df$age[rest.df$ID=="sub-NDARBK082PDD"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARBK638HLZ"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARBU928LV0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARCA153NKE"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARCA690EBC"]<-12.3
rest.df$age[rest.df$ID=="sub-NDARCF052AE0"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARCG159AAP"]<-10
rest.df$age[rest.df$ID=="sub-NDARCG808HDJ"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARCL590LPD"]<-12
rest.df$age[rest.df$ID=="sub-NDARCM135DVC"]<-7.8
rest.df$age[rest.df$ID=="sub-NDARCM302VJ1"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARCR582GKJ"]<-15.6
rest.df$age[rest.df$ID=="sub-NDARCU118LMX"]<-9.2
rest.df$age[rest.df$ID=="sub-NDARCW933FD5"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARCW963FP9"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARDC704GKW"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARDH086ZKK"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARDL511UND"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARDR067YMC"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARDV245WJG"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARDY150ZP9"]<-12.4
rest.df$age[rest.df$ID=="sub-NDAREC964CRA"]<-8.4
rest.df$age[rest.df$ID=="sub-NDAREE675XRY"]<-11.5
rest.df$age[rest.df$ID=="sub-NDAREK801BPB"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARFG851ZNZ"]<-15.9
rest.df$age[rest.df$ID=="sub-NDARFM619GTV"]<-16.4
rest.df$age[rest.df$ID=="sub-NDARFM749LF3"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARFV780ABD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARFW972KFQ"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARFY009MNL"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARGB000CW8"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARGB441VVD"]<-19.5
rest.df$age[rest.df$ID=="sub-NDARGE536BGD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARGJ395FKP"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARGK041TPB"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARGL800LDW"]<-5.2
rest.df$age[rest.df$ID=="sub-NDARGM196JMM"]<-9.1
rest.df$age[rest.df$ID=="sub-NDARGX443CEU"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARGZ038DRL"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARHB764VZ2"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARHC825ZFZ"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARHD931FNA"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARHR372GJ7"]<-14.9
rest.df$age[rest.df$ID=="sub-NDARHU896TWV"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARHW270BD0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARHX963YU1"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARJC010YYF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARJE686DJL"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARJF517HC8"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARJL303FKR"]<-13.5
rest.df$age[rest.df$ID=="sub-NDARJP444DZM"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARJV268PNW"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARJV377HG4"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARJX258XF0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARJZ679KXJ"]<-13.2
rest.df$age[rest.df$ID=="sub-NDARKF909WM5"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARKN509RP9"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARKP815KPZ"]<-6.3
rest.df$age[rest.df$ID=="sub-NDARKY667THK"]<-18.1
rest.df$age[rest.df$ID=="sub-NDARLF446MT5"]<-9
rest.df$age[rest.df$ID=="sub-NDARLL720BGU"]<-6.6
rest.df$age[rest.df$ID=="sub-NDARLM196YRG"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARLR030EW6"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARLY483UNZ"]<-15.5
rest.df$age[rest.df$ID=="sub-NDARLZ701LJ3"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARMA449JDZ"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARMA449YB6"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARMH249AWF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARMK825WAX"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARMM137PT6"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARMT784NED"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARMU053YEU"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARMV319CAT"]<-20.5
rest.df$age[rest.df$ID=="sub-NDARMV605LGH"]<-14.4
rest.df$age[rest.df$ID=="sub-NDARMW178UDD"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARND348HB3"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARNE758RD6"]<-11
rest.df$age[rest.df$ID=="sub-NDARNF873FCV"]<-17.1
rest.df$age[rest.df$ID=="sub-NDARNH147WGN"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARNL134VF0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARNR734JZH"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARNT541VT2"]<-13.9
rest.df$age[rest.df$ID=="sub-NDARPC817XZ5"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARPE056ACA"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARPF937BDQ"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARPL215MTH"]<-10.3
rest.df$age[rest.df$ID=="sub-NDARPW577WJ7"]<-9.9
rest.df$age[rest.df$ID=="sub-NDARPW786GC4"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARRC295CHW"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARRD326KB9"]<-13
rest.df$age[rest.df$ID=="sub-NDARRG199RU4"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARRJ989YPA"]<-18.3
rest.df$age[rest.df$ID=="sub-NDARRK213WCF"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARRK882CLT"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARRP818DWL"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARRU979UBW"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARRV480PU1"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARRW680PHD"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARRW940BL6"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARRY006EMB"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARRY280KNW"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARTE785ZMJ"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARTG679NKQ"]<-16.7
rest.df$age[rest.df$ID=="sub-NDARTH473LF8"]<-11.4
rest.df$age[rest.df$ID=="sub-NDARTK933KL9"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARTU777GVV"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARTW889JN9"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARTX659HAF"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARUC851WHU"]<-17.7
rest.df$age[rest.df$ID=="sub-NDARUG323DM3"]<-6.5
rest.df$age[rest.df$ID=="sub-NDARUJ779NM0"]<-11.5
rest.df$age[rest.df$ID=="sub-NDARUL456EER"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARUM791WPF"]<-20.3
rest.df$age[rest.df$ID=="sub-NDARUP249AMD"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARUR987CDM"]<-12.7
rest.df$age[rest.df$ID=="sub-NDARUT470BM4"]<-15
rest.df$age[rest.df$ID=="sub-NDARUV041YCY"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARUW816MP3"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARVB151GXF"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARVC195NLH"]<-17
rest.df$age[rest.df$ID=="sub-NDARVC711ZK0"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARVT488RXJ"]<-17.6
rest.df$age[rest.df$ID=="sub-NDARWA622HHZ"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARWG798MJG"]<-13.6
rest.df$age[rest.df$ID=="sub-NDARWH725TXP"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARWN523GVF"]<-10.5
rest.df$age[rest.df$ID=="sub-NDARWP595TE6"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARWR247CE1"]<-16.5
rest.df$age[rest.df$ID=="sub-NDARWR678HLF"]<-16.1
rest.df$age[rest.df$ID=="sub-NDARXB692PXC"]<-5.9
rest.df$age[rest.df$ID=="sub-NDARXD502MC1"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARXE193CZ1"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXF203DCD"]<-13.8
rest.df$age[rest.df$ID=="sub-NDARXH597ML1"]<-10.9
rest.df$age[rest.df$ID=="sub-NDARXR346UT5"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARXR637JER"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARXU018RGY"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARXV294YRJ"]<-17.2
rest.df$age[rest.df$ID=="sub-NDARXY532ZTT"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXZ902NFM"]<-11.1
rest.df$age[rest.df$ID=="sub-NDARYA503XVQ"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARYA955CY1"]<-15.4
rest.df$age[rest.df$ID=="sub-NDARYH697TPA"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARYL124VM6"]<-5.8
rest.df$age[rest.df$ID=="sub-NDARYL758JGG"]<-14.6
rest.df$age[rest.df$ID=="sub-NDARYM277DEA"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARYR829KD8"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARYU120NDA"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARZE963MEU"]<-15.3
rest.df$age[rest.df$ID=="sub-NDARZJ016GL0"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARZM903TNL"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(rest.df, file = "FD_RU_CBIC_FD01_bold1.bstats.use.header.csv")
tail(rest.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(rest.df)

library(plyr)
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
#                      "MeanDvars" = mean(dvarsme))
# head(mean.bySubj, 44)
# str(mean.bySubj)
#write.csv(mean.bySubj, file = "Dvars_means_FD01_RU_CBIC_bold1.bstats.use.header.csv")


# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
                     "MeanFD" = mean(fd))
head(mean.bySubj, 44)
str(mean.bySubj)
write.csv(mean.bySubj, file = "FD_means_FD01_RU_CBIC_bold1.bstats.use.header.csv")


# ------ Merge CBIC And RU results for bold 6 (movie)
setwd("/Users/ss2569/Desktop/bold6_movie/1.original_files")
movie_CBIC <-read.csv(("CBIC.scrub01_bold6.bstats.use.header.csv"),header=TRUE)
movie_RU <-read.csv(("RU.scrub01_bold6.bstats.use.header.csv"),header=TRUE)
colnames(movie_CBIC) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(movie_CBIC)
colnames(movie_RU) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(movie_RU)

movie.FD01 = rbind(movie_CBIC, movie_RU)
head(movie.FD01)
str(movie.FD01)

movie.df = data.frame(movie.FD01$dvarsme, movie.FD01$SubjectID)
colnames(movie.df) <- c("dvarsme", "ID")
head(movie.df)

# movie.df = data.frame(movie.FD01$fd, movie.FD01$SubjectID)
# colnames(movie.df) <- c("fd", "ID")
# head(movie.df)

movie.df$age[movie.df$ID=="sub-NDARAE012DGA"]<-6.9
movie.df$age[movie.df$ID=="sub-NDARAG340ERT"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARAV610EY3"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARBE123PWH"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARBG188RA5"]<-12.9
movie.df$age[movie.df$ID=="sub-NDARBK082PDD"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARBK638HLZ"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARBU928LV0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARCA153NKE"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARCA690EBC"]<-12.3
movie.df$age[movie.df$ID=="sub-NDARCF052AE0"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARCG159AAP"]<-10
movie.df$age[movie.df$ID=="sub-NDARCG808HDJ"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARCL590LPD"]<-12
movie.df$age[movie.df$ID=="sub-NDARCM135DVC"]<-7.8
movie.df$age[movie.df$ID=="sub-NDARCM302VJ1"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARCR582GKJ"]<-15.6
movie.df$age[movie.df$ID=="sub-NDARCU118LMX"]<-9.2
movie.df$age[movie.df$ID=="sub-NDARCW933FD5"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARCW963FP9"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARDC704GKW"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARDH086ZKK"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARDL511UND"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARDR067YMC"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARDV245WJG"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARDY150ZP9"]<-12.4
movie.df$age[movie.df$ID=="sub-NDAREC964CRA"]<-8.4
movie.df$age[movie.df$ID=="sub-NDAREE675XRY"]<-11.5
movie.df$age[movie.df$ID=="sub-NDAREK801BPB"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARFG851ZNZ"]<-15.9
movie.df$age[movie.df$ID=="sub-NDARFM619GTV"]<-16.4
movie.df$age[movie.df$ID=="sub-NDARFM749LF3"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARFV780ABD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARFW972KFQ"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARFY009MNL"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARGB000CW8"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARGB441VVD"]<-19.5
movie.df$age[movie.df$ID=="sub-NDARGE536BGD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARGJ395FKP"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARGK041TPB"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARGL800LDW"]<-5.2
movie.df$age[movie.df$ID=="sub-NDARGM196JMM"]<-9.1
movie.df$age[movie.df$ID=="sub-NDARGX443CEU"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARGZ038DRL"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARHB764VZ2"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARHC825ZFZ"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARHD931FNA"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARHR372GJ7"]<-14.9
movie.df$age[movie.df$ID=="sub-NDARHU896TWV"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARHW270BD0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARHX963YU1"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARJC010YYF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARJE686DJL"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARJF517HC8"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARJL303FKR"]<-13.5
movie.df$age[movie.df$ID=="sub-NDARJP444DZM"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARJV268PNW"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARJV377HG4"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARJX258XF0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARJZ679KXJ"]<-13.2
movie.df$age[movie.df$ID=="sub-NDARKF909WM5"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARKN509RP9"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARKP815KPZ"]<-6.3
movie.df$age[movie.df$ID=="sub-NDARKY667THK"]<-18.1
movie.df$age[movie.df$ID=="sub-NDARLF446MT5"]<-9
movie.df$age[movie.df$ID=="sub-NDARLL720BGU"]<-6.6
movie.df$age[movie.df$ID=="sub-NDARLM196YRG"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARLR030EW6"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARLY483UNZ"]<-15.5
movie.df$age[movie.df$ID=="sub-NDARLZ701LJ3"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARMA449JDZ"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARMA449YB6"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARMH249AWF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARMK825WAX"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARMM137PT6"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARMT784NED"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARMU053YEU"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARMV319CAT"]<-20.5
movie.df$age[movie.df$ID=="sub-NDARMV605LGH"]<-14.4
movie.df$age[movie.df$ID=="sub-NDARMW178UDD"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARND348HB3"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARNE758RD6"]<-11
movie.df$age[movie.df$ID=="sub-NDARNF873FCV"]<-17.1
movie.df$age[movie.df$ID=="sub-NDARNH147WGN"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARNL134VF0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARNR734JZH"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARNT541VT2"]<-13.9
movie.df$age[movie.df$ID=="sub-NDARPC817XZ5"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARPE056ACA"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARPF937BDQ"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARPL215MTH"]<-10.3
movie.df$age[movie.df$ID=="sub-NDARPW577WJ7"]<-9.9
movie.df$age[movie.df$ID=="sub-NDARPW786GC4"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARRC295CHW"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARRD326KB9"]<-13
movie.df$age[movie.df$ID=="sub-NDARRG199RU4"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARRJ989YPA"]<-18.3
movie.df$age[movie.df$ID=="sub-NDARRK213WCF"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARRK882CLT"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARRP818DWL"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARRU979UBW"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARRV480PU1"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARRW680PHD"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARRW940BL6"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARRY006EMB"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARRY280KNW"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARTE785ZMJ"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARTG679NKQ"]<-16.7
movie.df$age[movie.df$ID=="sub-NDARTH473LF8"]<-11.4
movie.df$age[movie.df$ID=="sub-NDARTK933KL9"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARTU777GVV"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARTW889JN9"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARTX659HAF"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARUC851WHU"]<-17.7
movie.df$age[movie.df$ID=="sub-NDARUG323DM3"]<-6.5
movie.df$age[movie.df$ID=="sub-NDARUJ779NM0"]<-11.5
movie.df$age[movie.df$ID=="sub-NDARUL456EER"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARUM791WPF"]<-20.3
movie.df$age[movie.df$ID=="sub-NDARUP249AMD"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARUR987CDM"]<-12.7
movie.df$age[movie.df$ID=="sub-NDARUT470BM4"]<-15
movie.df$age[movie.df$ID=="sub-NDARUV041YCY"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARUW816MP3"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARVB151GXF"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARVC195NLH"]<-17
movie.df$age[movie.df$ID=="sub-NDARVC711ZK0"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARVT488RXJ"]<-17.6
movie.df$age[movie.df$ID=="sub-NDARWA622HHZ"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARWG798MJG"]<-13.6
movie.df$age[movie.df$ID=="sub-NDARWH725TXP"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARWN523GVF"]<-10.5
movie.df$age[movie.df$ID=="sub-NDARWP595TE6"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARWR247CE1"]<-16.5
movie.df$age[movie.df$ID=="sub-NDARWR678HLF"]<-16.1
movie.df$age[movie.df$ID=="sub-NDARXB692PXC"]<-5.9
movie.df$age[movie.df$ID=="sub-NDARXD502MC1"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARXE193CZ1"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXF203DCD"]<-13.8
movie.df$age[movie.df$ID=="sub-NDARXH597ML1"]<-10.9
movie.df$age[movie.df$ID=="sub-NDARXR346UT5"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARXR637JER"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARXU018RGY"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARXV294YRJ"]<-17.2
movie.df$age[movie.df$ID=="sub-NDARXY532ZTT"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXZ902NFM"]<-11.1
movie.df$age[movie.df$ID=="sub-NDARYA503XVQ"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARYA955CY1"]<-15.4
movie.df$age[movie.df$ID=="sub-NDARYH697TPA"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARYL124VM6"]<-5.8
movie.df$age[movie.df$ID=="sub-NDARYL758JGG"]<-14.6
movie.df$age[movie.df$ID=="sub-NDARYM277DEA"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARYR829KD8"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARYU120NDA"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARZE963MEU"]<-15.3
movie.df$age[movie.df$ID=="sub-NDARZJ016GL0"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARZM903TNL"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(movie.df, file = "Dvars_RU_CBIC_FD01_bold6.bstats.use.header.csv")
tail(movie.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(movie.df)

# # use ddply() to calculate FC means for each subject, averaging over Networks for both movie and movie
mean.bySubj <- ddply(movie.df, .(ID, age), summarise,
                     "MeanDvars" = mean(dvarsme))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "Dvars_means_FD01_RU_CBIC_bold6.bstats.use.header.csv")

# use ddply() to calculate FC means for each subject, averaging over Networks for both movie and movie
# mean.bySubj <- ddply(movie.df, .(ID, age), summarise,
#                      "MeanFD" = mean(fd))
# head(mean.bySubj, 44)
# str(mean.bySubj)
#write.csv(mean.bySubj, file = "FD_means_FD01_RU_CBIC_bold6.bstats.use.header.csv")


# ---------------- Regression with Rest data, FD=0.1 ----------------------------
# --- FD=0.1
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.fd.01 <- read.csv(("FD_means_FD01_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.fd.01)
scatter.smooth(x=rest.fd.01$age, y=rest.fd.01$MeanFD, main="fd ~ Age")  # scatterplot
cor(rest.fd.01$age, rest.fd.01$MeanFD) 
-0.253668

cor.test(rest.fd.01$age, rest.fd.01$MeanFD, method=c("pearson"))
# t = -3.2649, df = 155, p-value = 0.001348
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   -0.3946260 -0.1010447
# sample estimates:
#   cor 
# -0.253668 

cor.test(rest.fd.01$age, rest.fd.01$MeanFD, method=c("spearman"),  exact=FALSE)
# data:  rest.fd.01$age and rest.fd.01$MeanFD
# S = 796020, p-value = 0.003152
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# -0.2342195 

# --- DVARSME
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.dvarsme.01 <- read.csv(("Dvars_means_FD01_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.dvarsme.01)
scatter.smooth(x=rest.dvarsme.01$age, y=rest.dvarsme.01$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(rest.dvarsme.01$age, rest.dvarsme.01$MeanDvars) 
0.2719704

cor.test(rest.dvarsme.01$age, rest.dvarsme.01$MeanDvars, method=c("pearson"))
# t = 3.5186, df = 155, p-value = 0.0005695
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   0.1204641 0.4110954
# sample estimates:
#   cor 
# 0.2719704 

cor.test(rest.dvarsme.01$age, rest.dvarsme.01$MeanDvars, method=c("spearman"),  exact=FALSE)
# data:  rest.dvarsme.01$age and rest.dvarsme.01$MeanDvars
# S = 320800, p-value = 1.981e-11
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.5026025 

# ---------------- Regression with Movie data, FD=0.1 ----------------------------
# --- FD=0.1
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.fd.01 <- read.csv(("FD_means_FD01_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.fd.01)
scatter.smooth(x=movie.fd.01$age, y=movie.fd.01$MeanFD, main="fd ~ Age")  # scatterplot
cor(movie.fd.01$age, movie.fd.01$MeanFD) 
-0.07387912

cor.test(movie.fd.01$age, movie.fd.01$MeanFD, method=c("pearson"))
# t = -0.92231, df = 155, p-value = 0.3578
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   -0.22788016  0.08372794
# sample estimates:
#   cor 
# -0.07387912 

cor.test(movie.fd.01$age, movie.fd.01$MeanFD, method=c("spearman"),  exact=FALSE)
# data:  movie.fd.01$age and movie.fd.01$MeanFD
# S = 675810, p-value = 0.5519
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# -0.04783293 

# --- DVARSME
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.dvarsme.01 <- read.csv(("Dvars_means_FD01_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.dvarsme.01)
scatter.smooth(x=movie.dvarsme.01$age, y=movie.dvarsme.01$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(movie.dvarsme.01$age, movie.dvarsme.01$MeanDvars) 
 0.244208

cor.test(movie.dvarsme.01$age, movie.dvarsme.01$MeanDvars, method=c("pearson"))
# data:  movie.dvarsme.01$age and movie.dvarsme.01$MeanDvars
# t = 3.1353, df = 155, p-value = 0.002054
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   0.09105287 0.38607780
# sample estimates:
#   cor 
# 0.244208 

cor.test(movie.dvarsme.01$age, movie.dvarsme.01$MeanDvars, method=c("spearman"),  exact=FALSE)
# data:  movie.dvarsme.01$age and movie.dvarsme.01$MeanDvars
# S = 378090, p-value = 7.184e-08
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.4137721 




#---------------------------------------------------------------------------
#------ QUANTIFY EFFECTS OF Age on  HEAD MOTION PARAMETERS: FD=0.005  --------
#---------------------------------------------------------------------------
# Merge CBIC and RU results for bold 1 (rest)
setwd("/Users/ss2569/Desktop/bold1_rest/1.original_files")
rest_CBIC <-read.csv(("CBIC.scrub005_bold1.bstats.use.header.csv"),header=FALSE)
rest_RU <-read.csv(("RU.scrub005_bold1.bstats.use.header.csv"),header=FALSE)
colnames(rest_CBIC) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(rest_CBIC)
colnames(rest_RU) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(rest_RU)

rest.FD05 = rbind(rest_CBIC, rest_RU)
head(rest.FD05)
str(rest.FD05)

# rest.df = data.frame(rest.FD05$dvarsme, rest.FD05$SubjectID)
# colnames(rest.df) <- c("dvarsme", "ID")
# head(rest.df)

rest.df = data.frame(rest.FD05$fd, rest.FD05$SubjectID)
colnames(rest.df) <- c("fd", "ID")
head(rest.df)

rest.df$age[rest.df$ID=="sub-NDARAE012DGA"]<-6.9
rest.df$age[rest.df$ID=="sub-NDARAG340ERT"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARAV610EY3"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARBE123PWH"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARBG188RA5"]<-12.9
rest.df$age[rest.df$ID=="sub-NDARBK082PDD"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARBK638HLZ"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARBU928LV0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARCA153NKE"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARCA690EBC"]<-12.3
rest.df$age[rest.df$ID=="sub-NDARCF052AE0"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARCG159AAP"]<-10
rest.df$age[rest.df$ID=="sub-NDARCG808HDJ"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARCL590LPD"]<-12
rest.df$age[rest.df$ID=="sub-NDARCM135DVC"]<-7.8
rest.df$age[rest.df$ID=="sub-NDARCM302VJ1"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARCR582GKJ"]<-15.6
rest.df$age[rest.df$ID=="sub-NDARCU118LMX"]<-9.2
rest.df$age[rest.df$ID=="sub-NDARCW933FD5"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARCW963FP9"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARDC704GKW"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARDH086ZKK"]<-9.5
rest.df$age[rest.df$ID=="sub-NDARDL511UND"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARDR067YMC"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARDV245WJG"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARDY150ZP9"]<-12.4
rest.df$age[rest.df$ID=="sub-NDAREC964CRA"]<-8.4
rest.df$age[rest.df$ID=="sub-NDAREE675XRY"]<-11.5
rest.df$age[rest.df$ID=="sub-NDAREK801BPB"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARFG851ZNZ"]<-15.9
rest.df$age[rest.df$ID=="sub-NDARFM619GTV"]<-16.4
rest.df$age[rest.df$ID=="sub-NDARFM749LF3"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARFV780ABD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARFW972KFQ"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARFY009MNL"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARGB000CW8"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARGB441VVD"]<-19.5
rest.df$age[rest.df$ID=="sub-NDARGE536BGD"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARGJ395FKP"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARGK041TPB"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARGL800LDW"]<-5.2
rest.df$age[rest.df$ID=="sub-NDARGM196JMM"]<-9.1
rest.df$age[rest.df$ID=="sub-NDARGX443CEU"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARGZ038DRL"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARHB764VZ2"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARHC825ZFZ"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARHD931FNA"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARHR372GJ7"]<-14.9
rest.df$age[rest.df$ID=="sub-NDARHU896TWV"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARHW270BD0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARHX963YU1"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARJC010YYF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARJE686DJL"]<-7.6
rest.df$age[rest.df$ID=="sub-NDARJF517HC8"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARJL303FKR"]<-13.5
rest.df$age[rest.df$ID=="sub-NDARJP444DZM"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARJV268PNW"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARJV377HG4"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARJX258XF0"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARJZ679KXJ"]<-13.2
rest.df$age[rest.df$ID=="sub-NDARKF909WM5"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARKN509RP9"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARKP815KPZ"]<-6.3
rest.df$age[rest.df$ID=="sub-NDARKY667THK"]<-18.1
rest.df$age[rest.df$ID=="sub-NDARLF446MT5"]<-9
rest.df$age[rest.df$ID=="sub-NDARLL720BGU"]<-6.6
rest.df$age[rest.df$ID=="sub-NDARLM196YRG"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARLR030EW6"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARLY483UNZ"]<-15.5
rest.df$age[rest.df$ID=="sub-NDARLZ701LJ3"]<-13.3
rest.df$age[rest.df$ID=="sub-NDARMA449JDZ"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARMA449YB6"]<-11.6
rest.df$age[rest.df$ID=="sub-NDARMH249AWF"]<-15.2
rest.df$age[rest.df$ID=="sub-NDARMK825WAX"]<-11.8
rest.df$age[rest.df$ID=="sub-NDARMM137PT6"]<-10.8
rest.df$age[rest.df$ID=="sub-NDARMT784NED"]<-8.4
rest.df$age[rest.df$ID=="sub-NDARMU053YEU"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARMV319CAT"]<-20.5
rest.df$age[rest.df$ID=="sub-NDARMV605LGH"]<-14.4
rest.df$age[rest.df$ID=="sub-NDARMW178UDD"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARND348HB3"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARNE758RD6"]<-11
rest.df$age[rest.df$ID=="sub-NDARNF873FCV"]<-17.1
rest.df$age[rest.df$ID=="sub-NDARNH147WGN"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARNL134VF0"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARNR734JZH"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARNT541VT2"]<-13.9
rest.df$age[rest.df$ID=="sub-NDARPC817XZ5"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARPE056ACA"]<-14.2
rest.df$age[rest.df$ID=="sub-NDARPF937BDQ"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARPL215MTH"]<-10.3
rest.df$age[rest.df$ID=="sub-NDARPW577WJ7"]<-9.9
rest.df$age[rest.df$ID=="sub-NDARPW786GC4"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARRC295CHW"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARRD326KB9"]<-13
rest.df$age[rest.df$ID=="sub-NDARRG199RU4"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARRJ989YPA"]<-18.3
rest.df$age[rest.df$ID=="sub-NDARRK213WCF"]<-10.4
rest.df$age[rest.df$ID=="sub-NDARRK882CLT"]<-11.7
rest.df$age[rest.df$ID=="sub-NDARRP818DWL"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARRU979UBW"]<-11.9
rest.df$age[rest.df$ID=="sub-NDARRV480PU1"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARRW680PHD"]<-12.4
rest.df$age[rest.df$ID=="sub-NDARRW940BL6"]<-9.4
rest.df$age[rest.df$ID=="sub-NDARRY006EMB"]<-10.2
rest.df$age[rest.df$ID=="sub-NDARRY280KNW"]<-7.9
rest.df$age[rest.df$ID=="sub-NDARTE785ZMJ"]<-8.1
rest.df$age[rest.df$ID=="sub-NDARTG679NKQ"]<-16.7
rest.df$age[rest.df$ID=="sub-NDARTH473LF8"]<-11.4
rest.df$age[rest.df$ID=="sub-NDARTK933KL9"]<-9.7
rest.df$age[rest.df$ID=="sub-NDARTU777GVV"]<-14.5
rest.df$age[rest.df$ID=="sub-NDARTW889JN9"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARTX659HAF"]<-16.3
rest.df$age[rest.df$ID=="sub-NDARUC851WHU"]<-17.7
rest.df$age[rest.df$ID=="sub-NDARUG323DM3"]<-6.5
rest.df$age[rest.df$ID=="sub-NDARUJ779NM0"]<-11.5
rest.df$age[rest.df$ID=="sub-NDARUL456EER"]<-8.7
rest.df$age[rest.df$ID=="sub-NDARUM791WPF"]<-20.3
rest.df$age[rest.df$ID=="sub-NDARUP249AMD"]<-13.1
rest.df$age[rest.df$ID=="sub-NDARUR987CDM"]<-12.7
rest.df$age[rest.df$ID=="sub-NDARUT470BM4"]<-15
rest.df$age[rest.df$ID=="sub-NDARUV041YCY"]<-6.7
rest.df$age[rest.df$ID=="sub-NDARUW816MP3"]<-7.1
rest.df$age[rest.df$ID=="sub-NDARVB151GXF"]<-7.3
rest.df$age[rest.df$ID=="sub-NDARVC195NLH"]<-17
rest.df$age[rest.df$ID=="sub-NDARVC711ZK0"]<-7.4
rest.df$age[rest.df$ID=="sub-NDARVT488RXJ"]<-17.6
rest.df$age[rest.df$ID=="sub-NDARWA622HHZ"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARWG798MJG"]<-13.6
rest.df$age[rest.df$ID=="sub-NDARWH725TXP"]<-9.8
rest.df$age[rest.df$ID=="sub-NDARWN523GVF"]<-10.5
rest.df$age[rest.df$ID=="sub-NDARWP595TE6"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARWR247CE1"]<-16.5
rest.df$age[rest.df$ID=="sub-NDARWR678HLF"]<-16.1
rest.df$age[rest.df$ID=="sub-NDARXB692PXC"]<-5.9
rest.df$age[rest.df$ID=="sub-NDARXD502MC1"]<-8.2
rest.df$age[rest.df$ID=="sub-NDARXE193CZ1"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXF203DCD"]<-13.8
rest.df$age[rest.df$ID=="sub-NDARXH597ML1"]<-10.9
rest.df$age[rest.df$ID=="sub-NDARXR346UT5"]<-7.7
rest.df$age[rest.df$ID=="sub-NDARXR637JER"]<-12.5
rest.df$age[rest.df$ID=="sub-NDARXU018RGY"]<-7.5
rest.df$age[rest.df$ID=="sub-NDARXV294YRJ"]<-17.2
rest.df$age[rest.df$ID=="sub-NDARXY532ZTT"]<-8.5
rest.df$age[rest.df$ID=="sub-NDARXZ902NFM"]<-11.1
rest.df$age[rest.df$ID=="sub-NDARYA503XVQ"]<-11.2
rest.df$age[rest.df$ID=="sub-NDARYA955CY1"]<-15.4
rest.df$age[rest.df$ID=="sub-NDARYH697TPA"]<-8.9
rest.df$age[rest.df$ID=="sub-NDARYL124VM6"]<-5.8
rest.df$age[rest.df$ID=="sub-NDARYL758JGG"]<-14.6
rest.df$age[rest.df$ID=="sub-NDARYM277DEA"]<-11.3
rest.df$age[rest.df$ID=="sub-NDARYR829KD8"]<-13.7
rest.df$age[rest.df$ID=="sub-NDARYU120NDA"]<-8.8
rest.df$age[rest.df$ID=="sub-NDARZE963MEU"]<-15.3
rest.df$age[rest.df$ID=="sub-NDARZJ016GL0"]<-10.7
rest.df$age[rest.df$ID=="sub-NDARZM903TNL"]<-9.6
rest.df$age[rest.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(rest.df, file = "FD_RU_CBIC_FD005_bold1.bstats.use.header.csv")
tail(rest.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(rest.df)

library(plyr)
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
#                      "MeanDvars" = mean(dvarsme))
# head(mean.bySubj, 44)
# str(mean.bySubj)
#write.csv(mean.bySubj, file = "Dvars_means_FD005_RU_CBIC_bold1.bstats.use.header.csv")


# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(rest.df, .(ID, age), summarise,
                     "MeanFD" = mean(fd))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "FD_means_FD005_RU_CBIC_bold1.bstats.use.header_withZEROS.csv")


# ------ Merge CBIC And RU results for bold 6 (movie)
setwd("/Users/ss2569/Desktop/bold6_movie/1.original_files")
movie_CBIC <-read.csv(("CBIC.scrub005_bold6.bstats.use.header.csv"),header=FALSE)
movie_RU <-read.csv(("RU.scrub005_bold6.bstats.use.header.csv"),header=FALSE)
colnames(movie_CBIC) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(movie_CBIC)
colnames(movie_RU) <- c("frame",	"n",	"m",	"var",	"sd",	"dvars",	"dvarsm",	"dvarsme",	"fd",	"SubjectID",	"UseFrames")
head(movie_RU)

movie.FD05 = rbind(movie_CBIC, movie_RU)
head(movie.FD05)
str(movie.FD05)

# movie.df = data.frame(movie.FD05$dvarsme, movie.FD05$SubjectID)
# colnames(movie.df) <- c("dvarsme", "ID")
# head(movie.df)

movie.df = data.frame(movie.FD05$fd, movie.FD05$SubjectID)
colnames(movie.df) <- c("fd", "ID")
head(movie.df)

movie.df$age[movie.df$ID=="sub-NDARAE012DGA"]<-6.9
movie.df$age[movie.df$ID=="sub-NDARAG340ERT"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARAV610EY3"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARBE123PWH"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARBG188RA5"]<-12.9
movie.df$age[movie.df$ID=="sub-NDARBK082PDD"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARBK638HLZ"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARBU928LV0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARCA153NKE"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARCA690EBC"]<-12.3
movie.df$age[movie.df$ID=="sub-NDARCF052AE0"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARCG159AAP"]<-10
movie.df$age[movie.df$ID=="sub-NDARCG808HDJ"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARCL590LPD"]<-12
movie.df$age[movie.df$ID=="sub-NDARCM135DVC"]<-7.8
movie.df$age[movie.df$ID=="sub-NDARCM302VJ1"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARCR582GKJ"]<-15.6
movie.df$age[movie.df$ID=="sub-NDARCU118LMX"]<-9.2
movie.df$age[movie.df$ID=="sub-NDARCW933FD5"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARCW963FP9"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARDC704GKW"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARDH086ZKK"]<-9.5
movie.df$age[movie.df$ID=="sub-NDARDL511UND"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARDR067YMC"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARDV245WJG"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARDY150ZP9"]<-12.4
movie.df$age[movie.df$ID=="sub-NDAREC964CRA"]<-8.4
movie.df$age[movie.df$ID=="sub-NDAREE675XRY"]<-11.5
movie.df$age[movie.df$ID=="sub-NDAREK801BPB"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARFG851ZNZ"]<-15.9
movie.df$age[movie.df$ID=="sub-NDARFM619GTV"]<-16.4
movie.df$age[movie.df$ID=="sub-NDARFM749LF3"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARFV780ABD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARFW972KFQ"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARFY009MNL"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARGB000CW8"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARGB441VVD"]<-19.5
movie.df$age[movie.df$ID=="sub-NDARGE536BGD"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARGJ395FKP"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARGK041TPB"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARGL800LDW"]<-5.2
movie.df$age[movie.df$ID=="sub-NDARGM196JMM"]<-9.1
movie.df$age[movie.df$ID=="sub-NDARGX443CEU"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARGZ038DRL"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARHB764VZ2"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARHC825ZFZ"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARHD931FNA"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARHR372GJ7"]<-14.9
movie.df$age[movie.df$ID=="sub-NDARHU896TWV"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARHW270BD0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARHX963YU1"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARJC010YYF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARJE686DJL"]<-7.6
movie.df$age[movie.df$ID=="sub-NDARJF517HC8"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARJL303FKR"]<-13.5
movie.df$age[movie.df$ID=="sub-NDARJP444DZM"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARJV268PNW"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARJV377HG4"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARJX258XF0"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARJZ679KXJ"]<-13.2
movie.df$age[movie.df$ID=="sub-NDARKF909WM5"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARKN509RP9"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARKP815KPZ"]<-6.3
movie.df$age[movie.df$ID=="sub-NDARKY667THK"]<-18.1
movie.df$age[movie.df$ID=="sub-NDARLF446MT5"]<-9
movie.df$age[movie.df$ID=="sub-NDARLL720BGU"]<-6.6
movie.df$age[movie.df$ID=="sub-NDARLM196YRG"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARLR030EW6"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARLY483UNZ"]<-15.5
movie.df$age[movie.df$ID=="sub-NDARLZ701LJ3"]<-13.3
movie.df$age[movie.df$ID=="sub-NDARMA449JDZ"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARMA449YB6"]<-11.6
movie.df$age[movie.df$ID=="sub-NDARMH249AWF"]<-15.2
movie.df$age[movie.df$ID=="sub-NDARMK825WAX"]<-11.8
movie.df$age[movie.df$ID=="sub-NDARMM137PT6"]<-10.8
movie.df$age[movie.df$ID=="sub-NDARMT784NED"]<-8.4
movie.df$age[movie.df$ID=="sub-NDARMU053YEU"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARMV319CAT"]<-20.5
movie.df$age[movie.df$ID=="sub-NDARMV605LGH"]<-14.4
movie.df$age[movie.df$ID=="sub-NDARMW178UDD"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARND348HB3"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARNE758RD6"]<-11
movie.df$age[movie.df$ID=="sub-NDARNF873FCV"]<-17.1
movie.df$age[movie.df$ID=="sub-NDARNH147WGN"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARNL134VF0"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARNR734JZH"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARNT541VT2"]<-13.9
movie.df$age[movie.df$ID=="sub-NDARPC817XZ5"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARPE056ACA"]<-14.2
movie.df$age[movie.df$ID=="sub-NDARPF937BDQ"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARPL215MTH"]<-10.3
movie.df$age[movie.df$ID=="sub-NDARPW577WJ7"]<-9.9
movie.df$age[movie.df$ID=="sub-NDARPW786GC4"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARRC295CHW"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARRD326KB9"]<-13
movie.df$age[movie.df$ID=="sub-NDARRG199RU4"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARRJ989YPA"]<-18.3
movie.df$age[movie.df$ID=="sub-NDARRK213WCF"]<-10.4
movie.df$age[movie.df$ID=="sub-NDARRK882CLT"]<-11.7
movie.df$age[movie.df$ID=="sub-NDARRP818DWL"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARRU979UBW"]<-11.9
movie.df$age[movie.df$ID=="sub-NDARRV480PU1"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARRW680PHD"]<-12.4
movie.df$age[movie.df$ID=="sub-NDARRW940BL6"]<-9.4
movie.df$age[movie.df$ID=="sub-NDARRY006EMB"]<-10.2
movie.df$age[movie.df$ID=="sub-NDARRY280KNW"]<-7.9
movie.df$age[movie.df$ID=="sub-NDARTE785ZMJ"]<-8.1
movie.df$age[movie.df$ID=="sub-NDARTG679NKQ"]<-16.7
movie.df$age[movie.df$ID=="sub-NDARTH473LF8"]<-11.4
movie.df$age[movie.df$ID=="sub-NDARTK933KL9"]<-9.7
movie.df$age[movie.df$ID=="sub-NDARTU777GVV"]<-14.5
movie.df$age[movie.df$ID=="sub-NDARTW889JN9"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARTX659HAF"]<-16.3
movie.df$age[movie.df$ID=="sub-NDARUC851WHU"]<-17.7
movie.df$age[movie.df$ID=="sub-NDARUG323DM3"]<-6.5
movie.df$age[movie.df$ID=="sub-NDARUJ779NM0"]<-11.5
movie.df$age[movie.df$ID=="sub-NDARUL456EER"]<-8.7
movie.df$age[movie.df$ID=="sub-NDARUM791WPF"]<-20.3
movie.df$age[movie.df$ID=="sub-NDARUP249AMD"]<-13.1
movie.df$age[movie.df$ID=="sub-NDARUR987CDM"]<-12.7
movie.df$age[movie.df$ID=="sub-NDARUT470BM4"]<-15
movie.df$age[movie.df$ID=="sub-NDARUV041YCY"]<-6.7
movie.df$age[movie.df$ID=="sub-NDARUW816MP3"]<-7.1
movie.df$age[movie.df$ID=="sub-NDARVB151GXF"]<-7.3
movie.df$age[movie.df$ID=="sub-NDARVC195NLH"]<-17
movie.df$age[movie.df$ID=="sub-NDARVC711ZK0"]<-7.4
movie.df$age[movie.df$ID=="sub-NDARVT488RXJ"]<-17.6
movie.df$age[movie.df$ID=="sub-NDARWA622HHZ"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARWG798MJG"]<-13.6
movie.df$age[movie.df$ID=="sub-NDARWH725TXP"]<-9.8
movie.df$age[movie.df$ID=="sub-NDARWN523GVF"]<-10.5
movie.df$age[movie.df$ID=="sub-NDARWP595TE6"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARWR247CE1"]<-16.5
movie.df$age[movie.df$ID=="sub-NDARWR678HLF"]<-16.1
movie.df$age[movie.df$ID=="sub-NDARXB692PXC"]<-5.9
movie.df$age[movie.df$ID=="sub-NDARXD502MC1"]<-8.2
movie.df$age[movie.df$ID=="sub-NDARXE193CZ1"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXF203DCD"]<-13.8
movie.df$age[movie.df$ID=="sub-NDARXH597ML1"]<-10.9
movie.df$age[movie.df$ID=="sub-NDARXR346UT5"]<-7.7
movie.df$age[movie.df$ID=="sub-NDARXR637JER"]<-12.5
movie.df$age[movie.df$ID=="sub-NDARXU018RGY"]<-7.5
movie.df$age[movie.df$ID=="sub-NDARXV294YRJ"]<-17.2
movie.df$age[movie.df$ID=="sub-NDARXY532ZTT"]<-8.5
movie.df$age[movie.df$ID=="sub-NDARXZ902NFM"]<-11.1
movie.df$age[movie.df$ID=="sub-NDARYA503XVQ"]<-11.2
movie.df$age[movie.df$ID=="sub-NDARYA955CY1"]<-15.4
movie.df$age[movie.df$ID=="sub-NDARYH697TPA"]<-8.9
movie.df$age[movie.df$ID=="sub-NDARYL124VM6"]<-5.8
movie.df$age[movie.df$ID=="sub-NDARYL758JGG"]<-14.6
movie.df$age[movie.df$ID=="sub-NDARYM277DEA"]<-11.3
movie.df$age[movie.df$ID=="sub-NDARYR829KD8"]<-13.7
movie.df$age[movie.df$ID=="sub-NDARYU120NDA"]<-8.8
movie.df$age[movie.df$ID=="sub-NDARZE963MEU"]<-15.3
movie.df$age[movie.df$ID=="sub-NDARZJ016GL0"]<-10.7
movie.df$age[movie.df$ID=="sub-NDARZM903TNL"]<-9.6
movie.df$age[movie.df$ID=="sub-NDARZW930MF2"]<-10.2

#write.csv(movie.df, file = "FD_RU_CBIC_FD005_bold6.bstats.use.header.csv")
tail(movie.df)

std.error <- function(x) sd(x)/sqrt(length(x))
head(movie.df)

# # use ddply() to calculate FC means for each subject, averaging over Networks for both movie and movie
# mean.bySubj <- ddply(movie.df, .(ID, age), summarise,
#                      "MeanDvars" = mean(dvarsme))
# head(mean.bySubj, 44)
# str(mean.bySubj)
#write.csv(mean.bySubj, file = "Dvars_means_FD005_RU_CBIC_bold6.bstats.use.header.csv")

# use ddply() to calculate FC means for each subject, averaging over Networks for both movie and movie
mean.bySubj <- ddply(movie.df, .(ID, age), summarise,
                     "MeanFD" = mean(fd))
head(mean.bySubj, 44)
str(mean.bySubj)
#write.csv(mean.bySubj, file = "FD_means_FD005_RU_CBIC_bold6.bstats.use.header_withZEROS.csv")


# ---------------- Regression with Rest data, FD=0.05 ----------------------------
# --- FD=0.05
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.fd.005 <- read.csv(("FD_means_FD005_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.fd.005)
scatter.smooth(x=rest.fd.005$age, y=rest.fd.005$MeanFD, main="fd ~ Age")  # scatterplot
cor(rest.fd.005$age, rest.fd.005$MeanFD) 
0.1368343

cor.test(rest.fd.005$age, rest.fd.005$MeanFD, method=c("pearson"))
# data:  rest.fd.005$age and rest.fd.005$MeanFD
# t = 1.7197, df = 155, p-value = 0.08747
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   -0.02023756  0.28731433
# sample estimates:
#   cor 
# 0.1368343 

cor.test(rest.fd.005$age, rest.fd.005$MeanFD, method=c("spearman"),  exact=FALSE)
# data:  rest.fd.005$age and rest.fd.005$MeanFD
# S = 525830, p-value = 0.02056
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.1847118 

# --- DVARSME
setwd("/Users/ss2569/Desktop/bold1_rest/3.final_with_means")
rest.dvarsme.005 <- read.csv(("Dvars_means_FD005_RU_CBIC_bold1.bstats.use.header.csv"), header=TRUE)
head(rest.dvarsme.005)
scatter.smooth(x=rest.dvarsme.005$age, y=rest.dvarsme.005$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(rest.dvarsme.005$age, rest.dvarsme.005$MeanDvars) 
0.254539

cor.test(rest.dvarsme.005$age, rest.dvarsme.005$MeanDvars, method=c("pearson"))
# data:  rest.dvarsme.005$age and rest.dvarsme.005$MeanDvars
# t = 3.2769, df = 155, p-value = 0.001295
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   0.1019664 0.3954119
# sample estimates:
#   cor 
# 0.254539 

cor.test(rest.dvarsme.005$age, rest.dvarsme.005$MeanDvars, method=c("spearman"),  exact=FALSE)
# data:  rest.dvarsme.005$age and rest.dvarsme.005$MeanDvars
# S = 352770, p-value = 2.558e-09
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.4530374 

# ---------------- Regression with Movie data, FD=0.05 ----------------------------
# --- FD=0.05
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.fd.005 <- read.csv(("FD_means_FD005_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.fd.005)
scatter.smooth(x=movie.fd.005$age, y=movie.fd.005$MeanFD, main="fd ~ Age")  # scatterplot
cor(movie.fd.005$age, movie.fd.005$MeanFD) 
0.1733993

cor.test(movie.fd.005$age, movie.fd.005$MeanFD, method=c("pearson"))
# t = 2.1347, df = 147, p-value = 0.03444
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   0.01296076 0.32513371
# sample estimates:
#   cor 
# 0.1733993 


cor.test(movie.fd.005$age, movie.fd.005$MeanFD, method=c("spearman"),  exact=FALSE)
# data:  movie.fd.005$age and movie.fd.005$MeanFD
# S = 481060, p-value = 0.1215
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.1274 

# --- DVARSME
setwd("/Users/ss2569/Desktop/bold6_movie/3.final_with_means")
movie.dvarsme.005 <- read.csv(("Dvars_means_FD005_RU_CBIC_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.dvarsme.005)
scatter.smooth(x=movie.dvarsme.005$age, y=movie.dvarsme.005$MeanDvars, main="dvarsme ~ Age")  # scatterplot
cor(movie.dvarsme.005$age, movie.dvarsme.005$MeanDvars) 
0.2710779

cor.test(movie.dvarsme.005$age, movie.dvarsme.005$MeanDvars, method=c("pearson"))
# t = 3.4948, df = 154, p-value = 0.0006197
# alternative hypothesis: true correlation is not equal to 0
# 95 percent confidence interval:
#   0.1190065 0.4107229
# sample estimates:
#   cor 
# 0.2710779 

cor.test(movie.dvarsme.005$age, movie.dvarsme.005$MeanDvars, method=c("spearman"),  exact=FALSE)
# data:  movie.dvarsme.005$age and movie.dvarsme.005$MeanDvars
# S = 417720, p-value = 1.427e-05
# alternative hypothesis: true rho is not equal to 0
# sample estimates:
#   rho 
# 0.3397922 


# ---------------- Number of frames retained per subject after denoising  ----------------------------
# --- FD=0.005
setwd("/Users/ss2569/Desktop/bold6_movie/2.merged_sites")
movie.merged.005 <- read.csv(("FD_RU_CBIC_FD005_bold6.bstats.use.header.csv"), header=TRUE)
head(movie.merged.005)
str(movie.merged.005)
table(movie.merged.005$ID)
movie.frames = data.frame(table(movie.merged.005$ID))

#write.csv(movie.frames, file = "FD_movie.frames.csv")


# ---------- Create csv files with bold use information for bold 1 & 6 -----
# setwd("/Users/ss2569/Desktop/RU_CBIC_boldUse_bstats/boldUse/bold1")
# file_names = list.files(getwd())
# file_names = file_names[grepl(".use",file_names)]
# file_names
# 
# col=1
# bolduse <- matrix(ncol=157, nrow=750)
# for (filename in file_names) {
#   df <- read.table(filename, comment="", header=FALSE)
#   bolduse[,col] <- df[,1]
#   col=col+1
# }
# colnames(bolduse) <- file_names
# write.csv(bolduse, file = "bolduse_bold1.csv")
# 
# 
# # -- bold 6
# setwd("/Users/ss2569/Desktop/RU_CBIC_boldUse_bstats/boldUse/bold6")
# file_names = list.files(getwd())
# file_names = file_names[grepl(".use",file_names)]
# file_names
# 
# col=1
# bolduse <- matrix(ncol=157, nrow=750)
# for (filename in file_names) {
#   df <- read.table(filename, comment="", header=FALSE)
#   bolduse[,col] <- df[,1]
#   col=col+1
# }
# colnames(bolduse) <- file_names
# write.csv(bolduse, file = "bolduse_bold6.csv")
# 
# 
# # -- bold1_025
# setwd("/Users/ss2569/Desktop/RU_CBIC_boldUse_bstats/boldUse/bold1_025")
# file_names = list.files(getwd())
# file_names = file_names[grepl(".use",file_names)]
# file_names
# 
# col=1
# bolduse <- matrix(ncol=157, nrow=750)
# for (filename in file_names) {
#   df <- read.table(filename, comment="", header=FALSE)
#   bolduse[,col] <- df[,1]
#   col=col+1
# }
# colnames(bolduse) <- file_names
# write.csv(bolduse, file = "bolduse_bold1_025.csv")
# 
# 
# # -- bold6_025
# setwd("/Users/ss2569/Desktop/RU_CBIC_boldUse_bstats/boldUse/bold6_025")
# file_names = list.files(getwd())
# file_names = file_names[grepl(".use",file_names)]
# file_names
# 
# col=1
# bolduse <- matrix(ncol=157, nrow=750)
# for (filename in file_names) {
#   df <- read.table(filename, comment="", header=FALSE)
#   bolduse[,col] <- df[,1]
#   col=col+1
# }
# colnames(bolduse) <- file_names
# write.csv(bolduse, file = "bolduse_bold6_025.csv")



# # ---------- Create csv files with dvarsme info per subject ------------
# setwd("/Users/ss2569/Desktop/RU_CBIC_boldUse_bstats/bstats/bold1_bstats")
# file_names = list.files(getwd())
# file_names = file_names[grepl(".bstats",file_names)]
# file_names
# 
# col=1
# dvarsme_tmp <- matrix(ncol=157, nrow=753)
# for (filename in file_names) {
#   df <- read.table(filename, comment="", header=TRUE)
#   vector <- df[,c("dvarsme")]
#   dvarsme_tmp[,col] = vector
#   col=col+1
# }
# colnames(dvarsme_tmp) <- file_names
# write.csv(dvarsme, file = "dvarsme_bold1.csv")
# 
# 
# 
# 
# PreintLang_df <- PreintLang[, c("ID","PreInt_Lang.Child_Lang1", "PreInt_Lang.Child_Lang2","PreInt_Lang.Child_Lang1_Life", "PreInt_Lang.Child_Lang2_Life", 
#                                 "PreInt_Lang.Child_Lang1_Setting", "PreInt_Lang.Child_Lang2_Setting", "PreInt_Lang.P1_Lang1",
#                                 "PreInt_Lang.P2_Lang1", "PreInt_Lang.Home_Lang1")]
# 
# 
# 
# df <- read.table("NDARAE012DGA_bold1.bstats", comment="", header=TRUE)
# str(df)
# nrow(df)
# 
# trail = df[,c("dvarsme")]
# length(trail)
# nrow(dvarsme_tmp)


#---------------------------------------------------------------
#----- QUANTIFY EFFECTS OF TASK on HEAD MOTION PARAMETERS ------
#---------------------------------------------------------------
# Reported in response letter

# ----------------------- ANOVAs --------------------------
# ---- Questions
# Age is a random effect variable because we are not exhausting all levels of the variable and threfore it is not representative
# of the population
# ----
# Load dataset for REST
library(plyr)
library(nlme)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
df <-read.csv(("head_parameters.csv"),header=TRUE)
nrow(df)
str(df)

summary(df)

# --- Compute fixed effects model for the main effect of task
task.fd <- lme(FD ~ Task,  random=~1|ID, data=df)
anova(task.fd)

#             numDF denDF   F-value p-value
# (Intercept)     1   156 303.81479  <.0001
# Task            1   156   3.89011  0.0503
#Mean FD for each subjects by task
std.error <- function(x) sd(x)/sqrt(length(x))
mean.FD <- ddply(df, .(ID,Task), summarise, "Mean_FD" = mean(FD))
se.FD <- ddply(mean.FD, .(Task), summarise,
               "Dvarsme" = mean(Mean_FD),
               "se" = std.error(Mean_FD))
# Task   Dvarsme         se
# 1 movie 0.2741163 0.01982635
# 2  rest 0.2300453 0.01657912


dvars.fd <- lme(Dvars ~ Task,  random=~1|ID, data=df)
anova(dvars.fd)
# numDF denDF  F-value p-value
# (Intercept)     1   156 6728.440  <.0001
# Task            1   156    0.565  0.4536
std.error <- function(x) sd(x)/sqrt(length(x))
mean.Dvars <- ddply(df, .(ID,Task), summarise, "Mean_Dvars" = mean(Dvars))
se.dvars <- ddply(mean.Dvars, .(Task), summarise,
                  "Dvars" = mean(Mean_Dvars),
                  "se" = std.error(Mean_Dvars))
# Task    Dvars       se
# 1 movie 343.3845 4.880090
# 2  rest 339.9745 4.602614

frames.fd <- lme(Frames ~ Task,  random=~1|ID, data=df)
anova(frames.fd)
# numDF denDF   F-value p-value
# (Intercept)     1   156 21477.303  <.0001
# Task            1   156     5.032  0.0263
std.error <- function(x) sd(x)/sqrt(length(x))
mean.frames <- ddply(df, .(ID,Task), summarise, "Mean_frames" = mean(Frames))
se.frames <- ddply(mean.frames, .(Task), summarise,
                   "Frames" = mean(Mean_frames),
                   "se" = std.error(Mean_frames))
# Task   Frames        se
# 1 movie 92.04841 0.8272301
# 2  rest 94.08408 0.7307838



#---------------------------------------------------------------
#----- QUANTIFY EFFECTS OF Age on Behavioral scores ------------
#---------------------------------------------------------------
# Included on response letter
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
df1 <-read.csv(("rest1_movie1_December2019_behavior_n157.csv"),header=TRUE)
head(df1)
colnames(df1)
# [1] "ID"                         "Basic_Demos.Age"            "Age_rounded"                "Basic_Demos.Sex"            "MRI_Track.Scan_Location.x" 
# [6] "SWAN.SWAN_IN"               "SWAN.SWAN_HY"               "SWAN.SWAN_Total"            "RBS.RBS_01"                 "RBS.RBS_02"                
# [11] "RBS.RBS_03"                 "RBS.RBS_04"                 "RBS.RBS_05"                 "ASSQ.ASSQ_Total"            "SCQ.SCQ_Total"             
# [16] "SDQ.SDQ_Conduct_Problems"   "SDQ.SDQ_Difficulties_Total" "SDQ.SDQ_Emotional_Problems" "SDQ.SDQ_Externalizing"      "SDQ.SDQ_Generating_Impact" 
# [21] "SDQ.SDQ_Hyperactivity"      "SDQ.SDQ_Internalizing"      "SDQ.SDQ_Prosocial"          "SDQ.SDQ_Peer_Problems"      "CIS_P.CIS_P_Score"         
# [26] "CIS_SR.CIS_SR_Total"        "WHODAS_P.WHODAS_P_Total"    "ICU_P.ICU_P_Total"          "ICU_SR.ICU_SR_Total"        "SRS.SRS_Total_T"           
# [31] "CBCL.CBCL_Total_T"          "WHODAS_SR.WHODAS_SR_Score" 


# --- 1.	Child Behavior Checklist (CBCL) (5–17): means by age and site
CBCL.CBCL_Total_T_mod <- lm(CBCL.CBCL_Total_T ~ Basic_Demos.Age, data=df1)  # build the model
summary(CBCL.CBCL_Total_T_mod)
df1$Age_rounded

library(dplyr)
group_by(df1, Age_rounded_17) %>%
  summarise(
    count = n(),
    mean = mean(CBCL.CBCL_Total_T, na.rm = TRUE),
    sd = sd(CBCL.CBCL_Total_T, na.rm = TRUE)
  )

# Age_rounded count  mean     sd
# <int> <int> <dbl>  <dbl>
#   1           6     4  52    NA   
# 2           7    12  50.9  10.3 
# 3           8    17  53.2  12.0 
# 4           9    25  51.3   8.91
# 5          10    17  52.8   7.88
# 6          11    15  49.5  12.3 
# 7          12    18  55.6  13.2 
# 8          13    10  51.3   9.17
# 9          14    10  51.4  12.4 
# 10          15    10  49.6  11.4 
# 11          16     7  49.7   7.95
# 12          17     5  57.4  10.9 
# 13          18     4  56    NA   
# 14          20     3 NaN   NaN   

dataframe <- data.frame(df1$CBCL.CBCL_Total_T, df1$Age_rounded)
newdata <- dataframe[ which(dataframe$df1.Age_rounded==6),]

# Site
library(dplyr)
group_by(df1, MRI_Track.Scan_Location.x) %>%
  summarise(
    count = n(),
    mean = mean(CBCL.CBCL_Total_T, na.rm = TRUE),
    sd = sd(CBCL.CBCL_Total_T, na.rm = TRUE)
  )

# MRI_Track.Scan_Location.x count  mean    sd
# <int> <int> <dbl> <dbl>
# 1                         2   102  52.7 10.9 
# 2                         3    55  50.7  9.57


# --- Strengths and Weaknesses of ADHD Symptoms and Normal Behavior Scale (SWAN) (6+)
library(dplyr)
group_by(df1, Age_rounded) %>%
  summarise(
    count = n(),
    mean = mean(SWAN.SWAN_IN, na.rm = TRUE),
    sd = sd(SWAN.SWAN_IN, na.rm = TRUE)
  )
# Age_rounded count     mean      sd
# <int> <int>    <dbl>   <dbl>
#   1           6     4   0.611    1.02 
# 2           7    12   0.273    1.04 
# 3           8    17   0.484    1.20 
# 4           9    25   0.287    1.41 
# 5          10    17   0.250    0.884
# 6          11    15   0.0556   1.09 
# 7          12    18   0.841    1.43 
# 8          13    10   0.411    0.728
# 9          14    10   0.267    1.39 
# 10          15    10  -0.178    1.46 
# 11          16     7   0.222    1.54 
# 12          17     5   1.51     1.10 
# 13          18     4   1.22     1.26 
# 14          20     3 NaN      NaN    


library(dplyr)
group_by(df1, Age_rounded_17) %>%
  summarise(
    count = n(),
    mean = mean(SWAN.SWAN_Total, na.rm = TRUE),
    sd = sd(SWAN.SWAN_Total, na.rm = TRUE)
  )

#   Age_rounded_17 count    mean    sd
# <int> <int>   <dbl> <dbl>
# 1              6     4  0.528  0.746
# 2              7    12  0.146  0.981
# 3              8    17  0.290  0.863
# 4              9    25 -0.0694 1.27 
# 5             10    17  0.212  0.646
# 6             11    15 -0.183  1.10 
# 7             12    18  0.464  1.47 
# 8             13    10  0.0333 0.390
# 9             14    10 -0.0778 1.19 
# 10             15    10 -0.233  1.12 
# 11             16     7 -0.159  1.15 
# 12             17    12  0.857  0.572
# > 

# Site with t-test
library(dplyr)
group_by(df1, MRI_Track.Scan_Location.x) %>%
  summarise(
    count = n(),
    mean = mean(SWAN.SWAN_Total, na.rm = TRUE),
    sd = sd(SWAN.SWAN_Total, na.rm = TRUE)
  )

# MRI_Track.Scan_Location.x count   mean    sd
# <int> <int>  <dbl> <dbl>
# 1                         2   102 0.0884 0.992
# 2                         3    55 0.132  1.16 

# run t-test
rubic = subset(df1, MRI_Track.Scan_Location.x == 2)
cbic = subset(df1, MRI_Track.Scan_Location.x == 3)
SWAN.SWAN_Total.test = t.test(cbic$SWAN.SWAN_Total, rubic$SWAN.SWAN_Total)
SWAN.SWAN_Total.test

# data:  cbic$SWAN.SWAN_Total and rubic$SWAN.SWAN_Total
# t = 0.22409, df = 91.868, p-value = 0.8232
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.3414513  0.4282999
# sample estimates:
#   mean of x  mean of y 
# 0.13180808 0.08838375 


# -----

library(dplyr)
group_by(df1, Age_rounded) %>%
  summarise(
    count = n(),
    mean = mean(SWAN.SWAN_HY, na.rm = TRUE),
    sd = sd(SWAN.SWAN_HY, na.rm = TRUE)
  )

# Age_rounded count     mean      sd
# <int> <int>    <dbl>   <dbl>
#   1           6     4   0.528    0.746
# 2           7    12   0.146    0.981
# 3           8    17   0.290    0.863
# 4           9    25  -0.0694   1.27 
# 5          10    17   0.212    0.646
# 6          11    15  -0.183    1.10 
# 7          12    18   0.464    1.47 
# 8          13    10   0.0333   0.390
# 9          14    10  -0.0778   1.19 
# 10          15    10  -0.233    1.12 
# 11          16     7  -0.159    1.15 
# 12          17     5   0.878    0.634
# 13          18     4   0.806    0.589
# 14          20     3 NaN      NaN    

# -- 3.	Repetitive Behavior Scale (RBS) (5–21)
# [6] "SWAN.SWAN_IN"               "SWAN.SWAN_HY"               "SWAN.SWAN_Total"            "RBS.RBS_01"                 "RBS.RBS_02"                
# [11] "RBS.RBS_03"                 "RBS.RBS_04"                 "RBS.RBS_05"  

library(dplyr)
group_by(df1, Age_rounded) %>%
  summarise(
    count = n(),
    mean = mean(RBS.RBS_01, na.rm = TRUE),
    sd = sd(RBS.RBS_01, na.rm = TRUE)
  )


library(dplyr)
group_by(df1, Age_rounded) %>%
  summarise(
    count = n(),
    mean = mean(RBS.RBS_02, na.rm = TRUE),
    sd = sd(RBS.RBS_02, na.rm = TRUE)
  )

library(dplyr)
group_by(df1, Age_rounded) %>%
  summarise(
    count = n(),
    mean = mean(RBS.RBS_03, na.rm = TRUE),
    sd = sd(RBS.RBS_03, na.rm = TRUE)
  )

library(dplyr)
group_by(df1, Age_rounded) %>%
  summarise(
    count = n(),
    mean = mean(RBS.RBS_04, na.rm = TRUE),
    sd = sd(RBS.RBS_04, na.rm = TRUE)
  )


library(dplyr)
group_by(df1, Age_rounded) %>%
  summarise(
    count = n(),
    mean = mean(RBS.RBS_05, na.rm = TRUE),
    sd = sd(RBS.RBS_05, na.rm = TRUE)
  )

dataframe <- data.frame(df1$RBS.RBS_05, df1$Age_rounded)
newdata <- dataframe[ which(dataframe$df1.Age_rounded==13),]

# --- 4.	Autism Spectrum Screening Questionnaire (ASSQ) (5+) 
"ASSQ.ASSQ_Total"      

library(dplyr)
group_by(df1, Age_rounded_17) %>%
  summarise(
    count = n(),
    mean = mean(ASSQ.ASSQ_Total, na.rm = TRUE),
    sd = sd(ASSQ.ASSQ_Total, na.rm = TRUE)
  )
#   Age_rounded_17 count  mean    sd
# 1              6     4  4.25  5.97
# 2              7    12  2.08  2.43
# 3              8    17  4.5   6.75
# 4              9    25  3.45  4.33
# 5             10    17  3.12  3.32
# 6             11    15  1.64  2.37
# 7             12    18  6.33  6.63
# 8             13    10  3.1   2.60
# 9             14    10  7.2  10.1 
#10             15    10  2.4   2.72
#11             16     7  1.86  1.77
#12             17    12  1.62  1.92


# Site with t-test
library(dplyr)
group_by(df1, MRI_Track.Scan_Location.x) %>%
  summarise(
    count = n(),
    mean = mean(ASSQ.ASSQ_Total, na.rm = TRUE),
    sd = sd(ASSQ.ASSQ_Total, na.rm = TRUE)
  )

# MRI_Track.Scan_Location.x count  mean    sd
# <int> <int> <dbl> <dbl>
# 1                         2   102  3.83  5.26
# 2                         3    55  3     4.45


# run t-test
rubic = subset(df1, MRI_Track.Scan_Location.x == 2)
cbic = subset(df1, MRI_Track.Scan_Location.x == 3)
ASSQ.ASSQ_Total.test = t.test(cbic$ASSQ.ASSQ_Total, rubic$ASSQ.ASSQ_Total)
ASSQ.ASSQ_Total.test

# data:  cbic$ASSQ.ASSQ_Total and rubic$ASSQ.ASSQ_Total
# t = -0.98944, df = 115.81, p-value = 0.3245
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -2.4797507  0.8275768
# sample estimates:
#   mean of x mean of y 
# 3.000000  3.826087 


# --- 5.	Social Communication Questionnaire (SCQ) (5+)
library(dplyr)
group_by(df1, Age_rounded_17) %>%
  summarise(
    count = n(),
    mean = mean(SCQ.SCQ_Total, na.rm = TRUE),
    sd = sd(SCQ.SCQ_Total, na.rm = TRUE)
  )

# A tibble: 12 x 4
# Age_rounded_17 count  mean    sd
# <int> <int> <dbl> <dbl>
# 1              6     4  2     1.41
# 2              7    12  4.33  3.34
# 3              8    17  4.47  2.83
# 4              9    25  6.67  5.62
# 5             10    17  6.25  5.36
# 6             11    15  5.29  4.07
# 7             12    18  7     5.11
# 8             13    10  4.5   2.92
# 9             14    10  8.3   5.01
# 10             15    10  5.5   2.32
# 11             16     7  5.57  2.82
# 12             17    12  7.12  3.31

# Site with t-test
library(dplyr)
group_by(df1, MRI_Track.Scan_Location.x) %>%
  summarise(
    count = n(),
    mean = mean(SCQ.SCQ_Total, na.rm = TRUE),
    sd = sd(SCQ.SCQ_Total, na.rm = TRUE)
  )
# 
# MRI_Track.Scan_Location.x count  mean    sd
# <int> <int> <dbl> <dbl>
# 1                         2   102  6.32  4.66
# 2                         3    55  4.94  3.56

# run t-test
rubic = subset(df1, MRI_Track.Scan_Location.x == 2)
cbic = subset(df1, MRI_Track.Scan_Location.x == 3)
SCQ.SCQ_Total.test = t.test(cbic$SCQ.SCQ_Total, rubic$SCQ.SCQ_Total)
SCQ.SCQ_Total.test

# data:  cbic$SCQ.SCQ_Total and rubic$SCQ.SCQ_Total
# t = -1.9985, df = 129.5, p-value = 0.04775
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -2.74668377 -0.01386213
# sample estimates:
#   mean of x mean of y 
# 4.942308  6.322581 





# -- 6.	Social Responsiveness Scale-2 (SRS-2) (5+)
library(dplyr)
group_by(df1, Age_rounded) %>%
  summarise(
    count = n(),
    mean = mean(SRS.SRS_Total_T, na.rm = TRUE),
    sd = sd(SRS.SRS_Total_T, na.rm = TRUE)
  )


# --- 8.	The Columbia Impairment Scale (CIS) Parent ad self-report (5+)
library(dplyr)
group_by(df1, Age_rounded_17) %>%
  summarise(
    count = n(),
    mean = mean(CIS_P.CIS_P_Score, na.rm = TRUE),
    sd = sd(CIS_P.CIS_P_Score, na.rm = TRUE)
  )
# 
# Age_rounded_17 count  mean    sd
# <int> <int> <dbl> <dbl>
# 1              6     4  7     4.24
# 2              7    12  8     5.67
# 3              8    17  9.07  6.47
# 4              9    25  7.73  7.19
# 5             10    17  6.75  5.17
# 6             11    15  4.69  6.09
# 7             12    18 10.1   6.70
# 8             13    10 10.2   8.07
# 9             14    10  5.7   7.24
# 10             15    10 12.5   6.31
# 11             16     7  9.43  9.11
# 12             17    12 13.5  12.5 


# Site with t-test
library(dplyr)
group_by(df1, MRI_Track.Scan_Location.x) %>%
  summarise(
    count = n(),
    mean = mean(CIS_P.CIS_P_Score, na.rm = TRUE),
    sd = sd(CIS_P.CIS_P_Score, na.rm = TRUE)
  )
# 
# MRI_Track.Scan_Location.x count  mean    sd
# <int> <int> <dbl> <dbl>
# 1                         2   102  8.11  6.96
# 2                         3    55  9.16  7.68


# run t-test
rubic = subset(df1, MRI_Track.Scan_Location.x == 2)
cbic = subset(df1, MRI_Track.Scan_Location.x == 3)
CIS_P.CIS_P_Score.test = t.test(cbic$CIS_P.CIS_P_Score, rubic$CIS_P.CIS_P_Score)
CIS_P.CIS_P_Score.test
# 
# data:  cbic$CIS_P.CIS_P_Score and rubic$CIS_P.CIS_P_Score
# t = 0.80094, df = 96.055, p-value = 0.4251
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -1.544083  3.633090
# sample estimates:
#   mean of x mean of y 
# 9.156863  8.112360 




library(dplyr)
group_by(df1, Age_rounded_17) %>%
  summarise(
    count = n(),
    mean = mean(CIS_SR.CIS_SR_Total, na.rm = TRUE),
    sd = sd(CIS_SR.CIS_SR_Total, na.rm = TRUE)
  )
# 
# Age_rounded_17 count  mean    sd
# <int> <int> <dbl> <dbl>
# 1              6     4 17     2.83
# 2              7    12  6.67  7.09
# 3              8    17 13.8   7.94
# 4              9    25 10     7.13
# 5             10    17  9.76  8.67
# 6             11    15  8.57  8.05
# 7             12    18  8.12  6.22
# 8             13    10 11.9  11.2 
# 9             14    10  6.67  5.79
# 10             15    10  7.4   6.90
# 11             16     7  7.29  7.32
# 12             17    12 10.5   7.79


# --- 9.	WHO Disability Assessment Schedule (WHODAS) Parent and Self-Report (5+)
library(dplyr)
group_by(df1, Age_rounded_17) %>%
  summarise(
    count = n(),
    mean = mean(WHODAS_P.WHODAS_P_Total, na.rm = TRUE),
    sd = sd(WHODAS_P.WHODAS_P_Total, na.rm = TRUE)
  )
# Age_rounded_17 count  mean    sd
# <int> <int> <dbl> <dbl>
# 1              6     4  5.21  6.91
# 2              7    12 11.1  19.8 
# 3              8    17 11.3  10.7 
# 4              9    25  8.06  8.60
# 5             10    17  4.82  8.53
# 6             11    15  5.13  6.73
# 7             12    18 13.5  15.2 
# 8             13    10  4.58  5.96
# 9             14    10 12.1  18.5 
# 10             15    10  1.25  2.63
# 11             16     7  8.93  7.39
# 12             17    12  7.03  9.77


# Site with t-test
library(dplyr)
group_by(df1, MRI_Track.Scan_Location.x) %>%
  summarise(
    count = n(),
    mean = mean(WHODAS_P.WHODAS_P_Total, na.rm = TRUE),
    sd = sd(WHODAS_P.WHODAS_P_Total, na.rm = TRUE)
  )
# 
# MRI_Track.Scan_Location.x count  mean    sd
# <int> <int> <dbl> <dbl>
# 1                         2   102  8.75 12.9 
# 2                         3    55  6.85  8.43


# run t-test
rubic = subset(df1, MRI_Track.Scan_Location.x == 2)
cbic = subset(df1, MRI_Track.Scan_Location.x == 3)
WHODAS_P.WHODAS_P_Total.test = t.test(cbic$WHODAS_P.WHODAS_P_Total, rubic$WHODAS_P.WHODAS_P_Total)
WHODAS_P.WHODAS_P_Total.test
# 
# data:  cbic$WHODAS_P.WHODAS_P_Total and rubic$WHODAS_P.WHODAS_P_Total
# t = -1.0587, df = 138.47, p-value = 0.2916
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -5.432782  1.643717
# sample estimates:
#   mean of x mean of y 
# 6.850962  8.745495 

library(dplyr)
group_by(df1, Age_rounded) %>%
  summarise(
    count = n(),
    mean = mean(WHODAS_SR.WHODAS_SR_Score, na.rm = TRUE),
    sd = sd(WHODAS_SR.WHODAS_SR_Score, na.rm = TRUE)
  )
# Age_rounded count  mean    sd
# <int> <int> <dbl> <dbl>
#   1           6     4 18.8  23.6 
# 2           7    12 14.2  20.3 
# 3           8    17 21.9  20.1 
# 4           9    25 13.4  15.7 
# 5          10    17 10.9  15.1 
# 6          11    15  8.01  7.69
# 7          12    18 12.5  13.4 
# 8          13    10 14.4  19.8 
# 9          14    10 10.7   9.21
# 10          15    10 12.9  10.4 
# 11          16     7  8.93  7.29
# 12          17     5  7.08  8.91
# 13          18     4  8.33  9.92
# 14          20     3 25    20.5 
# [1] "ID"                         "Basic_Demos.Age"            "Age_rounded"                "Basic_Demos.Sex"            "MRI_Track.Scan_Location.x" 
# [6] "SWAN.SWAN_IN"               "SWAN.SWAN_HY"               "SWAN.SWAN_Total"            "RBS.RBS_01"                 "RBS.RBS_02"                
# [11] "RBS.RBS_03"                 "RBS.RBS_04"                 "RBS.RBS_05"                 "ASSQ.ASSQ_Total"            "SCQ.SCQ_Total"             
# [16] "SDQ.SDQ_Conduct_Problems"   "SDQ.SDQ_Difficulties_Total" "SDQ.SDQ_Emotional_Problems" "SDQ.SDQ_Externalizing"      "SDQ.SDQ_Generating_Impact" 
# [21] "SDQ.SDQ_Hyperactivity"      "SDQ.SDQ_Internalizing"      "SDQ.SDQ_Prosocial"          "SDQ.SDQ_Peer_Problems"      "CIS_P.CIS_P_Score"         
# [26] "CIS_SR.CIS_SR_Total"        "WHODAS_P.WHODAS_P_Total"    "ICU_P.ICU_P_Total"          "ICU_SR.ICU_SR_Total"        "SRS.SRS_Total_T"           
# [31] "CBCL.CBCL_Total_T"          "WHODAS_SR.WHODAS_SR_Score" 


# --- 10.	Inventory of Callous-Unemotional Traits—Parent Report (5+)
library(dplyr)
group_by(df1, Age_rounded_17) %>%
  summarise(
    count = n(),
    mean = mean(ICU_P.ICU_P_Total, na.rm = TRUE),
    sd = sd(ICU_P.ICU_P_Total, na.rm = TRUE)
  )

# 
# Age_rounded_17 count  mean    sd
# <int> <int> <dbl> <dbl>
# 1              6     4  21.2 14.1 
# 2              7    12  22.8  5.37
# 3              8    17  19.3  7.42
# 4              9    25  22.0  8.68
# 5             10    17  19.6  8.94
# 6             11    15  22.4  7.69
# 7             12    18  19.6  9.00
# 8             13    10  18.6  6.67
# 9             14    10  23.4 12.7 
# 10             15    10  25.6  7.43
# 11             16     7  24.1 10.5 
# 12             17    12  29.8 12.4 

# Site with t-test
library(dplyr)
group_by(df1, MRI_Track.Scan_Location.x) %>%
  summarise(
    count = n(),
    mean = mean(ICU_P.ICU_P_Total, na.rm = TRUE),
    sd = sd(ICU_P.ICU_P_Total, na.rm = TRUE)
  )
# 
# MRI_Track.Scan_Location.x count  mean    sd
# <int> <int> <dbl> <dbl>
# 1                         2   102  23.0  8.76
# 2                         3    55  20.1  9.20


# run t-test
rubic = subset(df1, MRI_Track.Scan_Location.x == 2)
cbic = subset(df1, MRI_Track.Scan_Location.x == 3)
ICU_P.ICU_P_Total.test = t.test(cbic$ICU_P.ICU_P_Total, rubic$ICU_P.ICU_P_Total)
ICU_P.ICU_P_Total.test
# 
# data:  cbic$ICU_P.ICU_P_Total and rubic$ICU_P.ICU_P_Total
# t = -1.8763, df = 101.68, p-value = 0.06348
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -6.0580007  0.1683686
# sample estimates:
#   mean of x mean of y 
# 20.07692  23.02174 

library(dplyr)
group_by(df1, Age_rounded) %>%
  summarise(
    count = n(),
    mean = mean(ICU_SR.ICU_SR_Total, na.rm = TRUE),
    sd = sd(ICU_SR.ICU_SR_Total, na.rm = TRUE)
  )



#--- Additional tests
library(lme4)
# --- Compute the analysis of variance for SWAN-IN
diag.0 <- glm(Diagnosis ~ 1, data = df, family = "binomial")
diag.1 <- glmer(Diagnosis ~  (1 | Age), data = df, family = "binomial")
anova(diag.1, diag.0)

df_new = data.frame(df1$SWAN.SWAN_IN, df1$Basic_Demos.Age)
colnames(df_new) = c("SWAN_IN", "Age")
str(df_new)
df_new <- na.omit(df_new)

library(nlme)
str(df1)
baseline <- lm(SWAN_IN ~ 1, data = df_new)
SWANin <- lme(SWAN_IN ~ 1, random=~1|Age, data = df_new)
anova(SWANin, baseline)
# Model df      AIC      BIC    logLik   Test      L.Ratio p-value
# SWANin       1  3 459.5186 468.3004 -226.7593                            
# baseline     2  2 457.5186 463.3731 -226.7593 1 vs 2 7.671298e-08  0.9998


SWAN_IN_mod <- lm(SWAN.SWAN_IN ~ Basic_Demos.Age, data=df1)  # build the model
summary(SWAN_IN_mod)
# Call:
#   lm(formula = SWAN.SWAN_IN ~ Basic_Demos.Age, data = df1)
# 
# Residuals:
#   Min      1Q  Median      3Q     Max 
# -3.4593 -0.5379  0.0475  0.8320  2.6789 
# 
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)
# (Intercept)      0.06628    0.40350   0.164    0.870
# Basic_Demos.Age  0.02710    0.03514   0.771    0.442
# 
# Residual standard error: 1.231 on 137 degrees of freedom
# (18 observations deleted due to missingness)
# Multiple R-squared:  0.004324,	Adjusted R-squared:  -0.002944 
# F-statistic: 0.5949 on 1 and 137 DF,  p-value: 0.4418


# ---- SWAN_HY
df_new = data.frame(df1$SWAN.SWAN_HY, df1$Basic_Demos.Age)
colnames(df_new) = c("SWAN_HY", "Age")
str(df_new)
df_new <- na.omit(df_new)

library(nlme)
str(df1)
diag.0 <- lm(SWAN_HY ~ 1, data = df_new)
diag.1 <- lme(SWAN_HY ~ 1, random=~1|Age, data = df_new)
anova(diag.1, diag.0)
# Model df      AIC      BIC    logLik   Test      L.Ratio p-value
# diag.1     1  3 426.7343 435.5161 -210.3672                            
# diag.0     2  2 424.7343 430.5888 -210.3672 1 vs 2 6.258563e-08  0.9998


SWAN.SWAN_HY_mod <- lm(SWAN.SWAN_HY ~ Basic_Demos.Age, data=df1)  # build the model
summary(SWAN.SWAN_HY_mod)


# --- SWAN Total
df_new = data.frame(df1$SWAN.SWAN_Total, df1$Basic_Demos.Age)
colnames(df_new) = c("SWAN_Total", "Age")
str(df_new)
df_new <- na.omit(df_new)

library(nlme)
str(df1)
SWAN_Total.0 <- lm(SWAN_Total ~ 1, data = df_new)
SWAN_Total.1 <- lme(SWAN_Total ~ 1, random=~1|Age, data = df_new)
anova(SWAN_Total.1, SWAN_Total.0)

SWAN.SWAN_Total.mod <- lm(SWAN.SWAN_Total ~ Basic_Demos.Age, data=df1)  # build the model
summary(SWAN.SWAN_Total.mod)

# Model df     AIC      BIC   logLik   Test      L.Ratio p-value
# SWAN_Total.1     1  3 416.692 425.4738 -205.346                            
# SWAN_Total.0     2  2 414.692 420.5465 -205.346 1 vs 2 6.372557e-08  0.9998




# --- RBS.RBS_01 --- Model overfits
RBS_01_mod_new = data.frame(as.factor(df1$RBS.RBS_01), df1$Basic_Demos.Age)
colnames(RBS_01_mod_new) = c("RBS_01_mod", "Age")
str(RBS_01_mod_new)
RBS_01_mod_new <- na.omit(RBS_01_mod_new)

library(nlme)
RBS_01_mod.0 <- glm(RBS_01_mod ~ 1, data = RBS_01_mod_new, family = "binomial")
RBS_01_mod.1 <- glmer(RBS_01_mod ~ (1 | Age), data = RBS_01_mod_new, family = "binomial")
anova(RBS_01_mod.1, RBS_01_mod.0)

RBS.RBS_01_mod <- lm(RBS.RBS_01 ~ Basic_Demos.Age, data=df1)  # build the model
summary(RBS.RBS_01_mod)

# --- RBS.RBS_02_mod --- Model overfits
RBS.RBS_02_mod <- lm(RBS.RBS_02 ~ Basic_Demos.Age, data=df1)  # build the model
summary(RBS.RBS_02_mod)

# --- RBS.RBS_03_mod --- Model overfits
RBS.RBS_03_mod <- lm(RBS.RBS_03 ~ Basic_Demos.Age, data=df1)  # build the model
summary(RBS.RBS_03_mod)

# --- RBS.RBS_04_mod --- Model overfits
RBS.RBS_04_mod = data.frame(as.factor(df1$RBS.RBS_04), df1$Basic_Demos.Age)
colnames(RBS.RBS_04_mod) = c("RBS_01_mod", "Age")
str(RBS.RBS_04_mod)
RBS.RBS_04_mod <- na.omit(RBS.RBS_04_mod)

# --- RBS.RBS_05_mod --- Model overfits
RBS.RBS_05_mod <- lm(RBS.RBS_05 ~ Basic_Demos.Age, data=df1)  # build the model
summary(RBS.RBS_05_mod)


# --- ASSQ Total
ASSQ.ASSQ_Total_mod <- lm(ASSQ.ASSQ_Total ~ Basic_Demos.Age, data=df1)  # build the model
summary(ASSQ.ASSQ_Total_mod)

ASSQ.ASSQ_Total_new = data.frame(df1$ASSQ.ASSQ_Total, df1$Basic_Demos.Age)
colnames(ASSQ.ASSQ_Total_new) = c("ASSQ.ASSQ_Total", "Age")
str(ASSQ.ASSQ_Total_new)
ASSQ.ASSQ_Total_new <- na.omit(ASSQ.ASSQ_Total_new)
str(ASSQ.ASSQ_Total_new)
is.na(ASSQ.ASSQ_Total_new)

library(nlme)
ASSQ.ASSQ_Total.0 <- lm(ASSQ.ASSQ_Total ~ 1, data = ASSQ.ASSQ_Total_new)
ASSQ.ASSQ_Total.1 <- lme(ASSQ.ASSQ_Total ~ 1, random=~1|Age, data = ASSQ.ASSQ_Total_new)
anova(ASSQ.ASSQ_Total.1, ASSQ.ASSQ_Total.0)
# Model df      AIC      BIC    logLik   Test  L.Ratio p-value
# ASSQ.ASSQ_Total.1     1  3 864.3423 873.1886 -429.1712                        
# ASSQ.ASSQ_Total.0     2  2 862.4902 868.3877 -429.2451 1 vs 2 0.147845  0.7006



# --- SCQ Total
SCQ.SCQ_Total_mod <- lm(SCQ.SCQ_Total ~ Basic_Demos.Age, data=df1)  # build the model
summary(SCQ.SCQ_Total_mod)

SCQ.SCQ_Total_new = data.frame(df1$SCQ.SCQ_Total, df1$Basic_Demos.Age)
colnames(SCQ.SCQ_Total_new) = c("SCQ.SCQ_Total", "Age")
str(SCQ.SCQ_Total_new)
SCQ.SCQ_Total_new <- na.omit(SCQ.SCQ_Total_new)
str(SCQ.SCQ_Total_new)
#is.na(SCQ.SCQ_Total_new)

library(nlme)
SCQ.SCQ_Total.0 <- lm(SCQ.SCQ_Total ~ 1, data = SCQ.SCQ_Total_new)
SCQ.SCQ_Total.1 <- lme(SCQ.SCQ_Total ~ 1, random=~1|Age, data = SCQ.SCQ_Total_new)
anova(SCQ.SCQ_Total.1, SCQ.SCQ_Total.0)
# Model df      AIC      BIC    logLik   Test     L.Ratio p-value
# SCQ.SCQ_Total.1     1  3 841.9663 850.8757 -417.9831                           
# SCQ.SCQ_Total.0     2  2 839.9728 845.9125 -417.9864 1 vs 2 0.006554474  0.9355

SDQ.SDQ_Conduct_Problems_mod <- lm(SDQ.SDQ_Conduct_Problems ~ Basic_Demos.Age, data=df1)  # build the model
summary(SDQ.SDQ_Conduct_Problems_mod)

SDQ.SDQ_Difficulties_Total_mod <- lm(SDQ.SDQ_Difficulties_Total ~ Basic_Demos.Age, data=df1)  # build the model
summary(SDQ.SDQ_Difficulties_Total_mod)

SDQ.SDQ_Emotional_Problems_mod <- lm(SDQ.SDQ_Emotional_Problems ~ Basic_Demos.Age, data=df1)  # build the model
summary(SDQ.SDQ_Emotional_Problems_mod)

SDQ.SDQ_Externalizing_mod <- lm(SDQ.SDQ_Externalizing ~ Basic_Demos.Age, data=df1)  # build the model
summary(SDQ.SDQ_Externalizing_mod)

SDQ.SDQ_Generating_Impact_mod <- lm(SDQ.SDQ_Generating_Impact ~ Basic_Demos.Age, data=df1)  # build the model
summary(SDQ.SDQ_Generating_Impact_mod)

SDQ.SDQ_Hyperactivity_mod <- lm(SDQ.SDQ_Hyperactivity ~ Basic_Demos.Age, data=df1)  # build the model
summary(SDQ.SDQ_Hyperactivity_mod)

SDQ.SDQ_Internalizing_mod <- lm(SDQ.SDQ_Internalizing ~ Basic_Demos.Age, data=df1)  # build the model
summary(SDQ.SDQ_Internalizing_mod)

SDQ.SDQ_Prosocial_mod <- lm(SDQ.SDQ_Prosocial ~ Basic_Demos.Age, data=df1)  # build the model
summary(SDQ.SDQ_Prosocial_mod)

SDQ.SDQ_Peer_Problems_mod <- lm(SDQ.SDQ_Peer_Problems ~ Basic_Demos.Age, data=df1)  # build the model
summary(SDQ.SDQ_Peer_Problems_mod)






# Significant
CIS_P.CIS_P_Score_mod <- lm(CIS_P.CIS_P_Score ~ Basic_Demos.Age, data=df1)  # build the model
summary(CIS_P.CIS_P_Score_mod)
# Call:
#   lm(formula = CIS_P.CIS_P_Score ~ Basic_Demos.Age, data = df1)
# 
# Residuals:
#   Min      1Q  Median      3Q     Max 
# -10.744  -5.437  -1.847   3.860  30.056 
# 
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)  
# (Intercept)       4.0750     2.2360   1.822   0.0706 .
# Basic_Demos.Age   0.3994     0.1946   2.052   0.0421 *
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 7.139 on 138 degrees of freedom
# (17 observations deleted due to missingness)
# Multiple R-squared:  0.0296,	Adjusted R-squared:  0.02257 
# F-statistic:  4.21 on 1 and 138 DF,  p-value: 0.04208



# --- CIS_SR.CIS_SR_Total
CIS_SR.CIS_SR_Total_mod <- lm(CIS_SR.CIS_SR_Total ~ Basic_Demos.Age, data=df1)  # build the model
summary(CIS_SR.CIS_SR_Total_mod)

CIS_SR.CIS_SR_Total.1_new = data.frame(df1$CIS_SR.CIS_SR_Total, df1$Basic_Demos.Age)
colnames(CIS_SR.CIS_SR_Total.1_new) = c("CIS_SR.CIS_SR_Total", "Age")
str(CIS_SR.CIS_SR_Total.1_new)
CIS_SR.CIS_SR_Total.1_new <- na.omit(CIS_SR.CIS_SR_Total.1_new)
str(CIS_SR.CIS_SR_Total.1_new)
#is.na(SCQ.SCQ_Total_new)

library(nlme)
CIS_SR.CIS_SR_Total.0 <- lm(CIS_SR.CIS_SR_Total ~ 1, data = CIS_SR.CIS_SR_Total.1_new)
CIS_SR.CIS_SR_Total.1 <- lme(CIS_SR.CIS_SR_Total ~ 1, random=~1|Age, data = CIS_SR.CIS_SR_Total.1_new)
anova(CIS_SR.CIS_SR_Total.1, CIS_SR.CIS_SR_Total.0)
# Model df      AIC      BIC    logLik   Test    L.Ratio p-value
# CIS_SR.CIS_SR_Total.1     1  3 868.2582 876.7191 -431.1291                          
# CIS_SR.CIS_SR_Total.0     2  2 866.2795 871.9201 -431.1397 1 vs 2 0.02127371   0.884

WHODAS_P.WHODAS_P_Total_mod <- lm(WHODAS_P.WHODAS_P_Total ~ Basic_Demos.Age, data=df1)  # build the model
summary(WHODAS_P.WHODAS_P_Total_mod)

# Significant variables 
ICU_P.ICU_P_Total_mod <- lm(ICU_P.ICU_P_Total ~ Basic_Demos.Age, data=df1)  # build the model
summary(ICU_P.ICU_P_Total_mod)
# Call:
#   lm(formula = ICU_P.ICU_P_Total ~ Basic_Demos.Age, data = df1)
# 
# Residuals:
#   Min       1Q   Median       3Q      Max 
# -19.4750  -6.0043  -0.5073   6.2058  27.3674 
# 
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept)      16.1738     2.7517   5.878 2.84e-08 ***
#   Basic_Demos.Age   0.5253     0.2407   2.183   0.0307 *  
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 8.888 on 142 degrees of freedom
# (13 observations deleted due to missingness)
# Multiple R-squared:  0.03246,	Adjusted R-squared:  0.02565 
# F-statistic: 4.764 on 1 and 142 DF,  p-value: 0.0307



ICU_SR.ICU_SR_Total_mod <- lm(ICU_SR.ICU_SR_Total ~ Basic_Demos.Age, data=df1)  # build the model
summary(ICU_SR.ICU_SR_Total_mod)

SRS.SRS_Total_T_mod <- lm(SRS.SRS_Total_T ~ Basic_Demos.Age, data=df1)  # build the model
summary(SRS.SRS_Total_T_mod)



WHODAS_SR.WHODAS_SR_Score_mod <- lm(WHODAS_SR.WHODAS_SR_Score ~ Basic_Demos.Age, data=df1)  # build the model
summary(WHODAS_SR.WHODAS_SR_Score_mod)



# -------- Significant tests
# RBS = data.frame(df1$Basic_Demos.Age, df1$RBS.RBS_04)
# RBS <- na.omit(RBS)
# colnames(RBS) = c("RBS", "Age")
# str(RBS)
# 
# RBS.RBS_04_mod <- lm(RBS ~ Age, data=RBS)  # build the model
# summary(RBS.RBS_04_mod)
# scatter.smooth(x=df1$Basic_Demos.Age, y=df1$RBS.RBS_04, main="RBS ~ Age")  # scatterplot
# cor(df1$Basic_Demos.Age, df1$RBS.RBS_04) 
cor(RBS$RBS, RBS$Age)
#-0.186463


CIS = data.frame(df1$Basic_Demos.Age, df1$CIS_P.CIS_P_Score)
CIS <- na.omit(CIS)
colnames(CIS) = c("CIS", "Age")
CIS_P.CIS_P_Score_mod <- lm(CIS ~ Age, data=CIS)  # build the model
summary(CIS_P.CIS_P_Score_mod)
scatter.smooth(x=CIS$CIS, y=CIS$Age, main="CIS ~ Age")  # scatterplot
cor(CIS$CIS, CIS$Age) 
# 0.1720594


ICU_P.ICU_P_Total_mod <- lm(ICU ~ Age, data=ICU)  # build the model
summary(ICU_P.ICU_P_Total_mod)
scatter.smooth(x=df1$Basic_Demos.Age, y=df1$ICU_P.ICU_P_Total, main="ICU ~ Age")  # scatterplot
cor(ICU$Age, ICU$ICU)
#0.1801686

ICU = data.frame(df1$Basic_Demos.Age, df1$ICU_P.ICU_P_Total)
ICU <- na.omit(ICU)
colnames(ICU) = c("ICU", "Age")

ICU_P.ICU_P_Total_mod <- lm(ICU ~ Age, data=ICU)  # build the model
summary(ICU_P.ICU_P_Total_mod)
scatter.smooth(x=df1$Basic_Demos.Age, y=df1$ICU_P.ICU_P_Total, main="ICU ~ Age")  # scatterplot
cor(ICU$Age, ICU$ICU)
#0.1801686




#---------------------------------------------------------------
#-------- QUANTIFYING EFFECTS OF AGE ON DIAGNOSIS --------------
#---------------------------------------------------------------
# Included in response letter
#--------- Model --------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
cont.long <- read.csv("rest1_movie1_June2019_selection_n157.csv", header=TRUE)
str(cont.long)
colnames(cont.long)

# Age as continuous variable
df = data.frame(cont.long$ID, cont.long$Basic_Demos.Age, as.factor(cont.long$Diagnosis_ClinicianConsensus.NoDX))
colnames(df) <- c("ID", "Age", "Diagnosis")
str(df)

# Age as a categorical variables
# df = data.frame(cont.long$ID, as.factor(cont.long$Age_rounded), as.factor(cont.long$Diagnosis_ClinicianConsensus.NoDX))
# colnames(df) <- c("ID", "Age", "Diagnosis")
# str(df)


# I am looking at the effects of age as a random effect on behavior. You want to use age as categorical and logistic regression with
# diagnosis as a dependen tvariable would not work because you want age to be a random effect. That means that you need to use a 
# genealized mixed model analsis and use likelihood ratio tests to estimate significance of random effects

library(lme4)
# --- Compute the analysis of variance for dvars
diag.0 <- glm(Diagnosis ~ 1, data = df, family = "binomial")
diag.1 <- glmer(Diagnosis ~  (1 | Age), data = df, family = "binomial")
anova(diag.1, diag.0)

# Data: df
# Models:
# diag.0: Diagnosis ~ 1
# diag.1: Diagnosis ~ (1 | Age)
#         npar    AIC    BIC  logLik deviance  Chisq Df Pr(>Chisq)
# diag.0    1 213.49 216.54 -105.74   211.49                     
# diag.1    2 215.45 221.57 -105.73   211.45 0.0336  1     0.8546

summary(diag.1)


library(lme4)
# --- Compute the analysis of variance for dvars
diag.1 <- lm (Age ~  Diagnosis, data = df)
# Call:
#   lm(formula = Age ~ Diagnosis, data = df)
# 
# Residuals:
#   Min      1Q  Median      3Q     Max 
# -6.1317 -2.5968 -0.3968  2.2032  9.2032 
# 
# Coefficients:
#   Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  11.3317     0.4141  27.365   <2e-16 ***
#   Diagnosis2   -0.2349     0.5352  -0.439    0.661    
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 3.287 on 155 degrees of freedom
# Multiple R-squared:  0.001242,	Adjusted R-squared:  -0.005202 
# F-statistic: 0.1927 on 1 and 155 DF,  p-value: 0.6613
# anova(diag.1, diag.0)


diag.1 <- glm(Diagnosis ~  Age, data = df, family = "binomial")
summary(diag.1)

# Call:
#   glm(formula = Diagnosis ~ Age, family = "binomial", data = df)
# 
# Deviance Residuals: 
#   Min       1Q   Median       3Q      Max  
# -1.4101  -1.3466   0.9835   1.0154   1.0934  
# 
# Coefficients:
#   Estimate Std. Error z value Pr(>|z|)
# (Intercept)  0.64607    0.58161   1.111    0.267
# Age         -0.02193    0.04969  -0.441    0.659
# 
# (Dispersion parameter for binomial family taken to be 1)
# 
# Null deviance: 211.49  on 156  degrees of freedom
# Residual deviance: 211.29  on 155  degrees of freedom
# AIC: 215.29
# 
# Number of Fisher Scoring iterations: 4

#--------- Percentage of healhty/diagnosies by age --------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
cat.dvs <- read.csv("rest1_movie1_June2019_selection_n157.csv", header=TRUE)
str(cat.dvs)
colnames(cat.dvs)

df = data.frame(cat.dvs$ID, as.factor(cat.dvs$Age_rounded), as.factor(cat.dvs$Diagnosis_ClinicianConsensus.NoDX))
colnames(df) <- c("ID", "Age", "Diagnosis")
str(df)
levels(df$Age)


# subset by age
six = subset(df, Age == 6)
seven = subset(df, Age == 7)
eight = subset(df, Age == 8)
nine = subset(df, Age == 9)
ten = subset(df, Age == 10)
eleven = subset(df, Age == 11)
twelve = subset(df, Age == 12)
thirteen = subset(df, Age == 13)
fourteen = subset(df, Age == 14)
fifteen = subset(df, Age == 15)
sixteen = subset(df, Age == 16)
seventeen = subset(df, Age == 17)

# 1= healthy, 2=diagnosed
six.diag <- table(six$Diagnosis); prop.table(six.diag)
# 1    2 
# 0.25 0.75 

seven.diag <- table(seven$Diagnosis); prop.table(seven.diag)
# 1         2 
# 0.4166667 0.5833333 

eight.diag <- table(eight$Diagnosis); prop.table(eight.diag)
# 1         2 
# 0.4117647 0.5882353 

nine.diag <- table(nine$Diagnosis); prop.table(nine.diag)
# 1   2 
# 0.4 0.6 

ten.diag <- table(ten$Diagnosis); prop.table(ten.diag)
# 1         2 
# 0.3529412 0.6470588 

eleven.diag <- table(eleven$Diagnosis); prop.table(eleven.diag)
# 1         2 
# 0.4666667 0.5333333 

twelve.diag <- table(twelve$Diagnosis); prop.table(twelve.diag)
# 1         2 
# 0.3333333 0.6666667 

thirteen.diag <- table(thirteen$Diagnosis); prop.table(thirteen.diag)
# 1   2 
# 0.5 0.5 

fourteen.diag <- table(fourteen$Diagnosis); prop.table(fourteen.diag)
# 1   2 
# 0.4 0.6

fifteen.diag <- table(fifteen$Diagnosis); prop.table(fifteen.diag)
# 1   2 
# 0.3 0.7 

sixteen.diag <- table(sixteen$Diagnosis); prop.table(sixteen.diag)
# 1         2 
# 0.4285714 0.5714286 

seventeen.diag <- table(seventeen$Diagnosis); prop.table(seventeen.diag)
# 1   2 
# 0.4 0.6


#---------------------------------------------------------------
#------- Include covariates in FC by Network file --------------
#---------------------------------------------------------------
# This script adds age as numeric and also adds the following variables: 1) DIAGNOSIS, 2) SITE, 3) FD, 4) DVARS.
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
setwd("/Users/ss2569/Desktop/bolds1-6_FD020")
#age.df <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
age.df <- read.csv("fc_byParcel_FD020_Mask020_difference__n126_withNetworks_LONG_Final.csv", header=TRUE)
str(age.df)
colnames(age.df)
head(age.df)

# --- Introduce age variable ---
# FD=0.5, n=157
age.df$age.Numeric[age.df$Subject==1]<-6.9; age.df$age.Numeric[age.df$Subject==2]<-10.7; age.df$age.Numeric[age.df$Subject==3]<-11.7; age.df$age.Numeric[age.df$Subject==4]<-8.7; age.df$age.Numeric[age.df$Subject==5]<-12.9; age.df$age.Numeric[age.df$Subject==6]<-8.4; age.df$age.Numeric[age.df$Subject==7]<-8.8; age.df$age.Numeric[age.df$Subject==8]<-8.8; age.df$age.Numeric[age.df$Subject==9]<-6.7; age.df$age.Numeric[age.df$Subject==10]<-12.3; age.df$age.Numeric[age.df$Subject==11]<-11.8; age.df$age.Numeric[age.df$Subject==12]<-10; age.df$age.Numeric[age.df$Subject==13]<-9.5; age.df$age.Numeric[age.df$Subject==14]<-12; age.df$age.Numeric[age.df$Subject==15]<-7.8; age.df$age.Numeric[age.df$Subject==16]<-13.3; age.df$age.Numeric[age.df$Subject==17]<-15.6; age.df$age.Numeric[age.df$Subject==18]<-9.2; age.df$age.Numeric[age.df$Subject==19]<-11.3; age.df$age.Numeric[age.df$Subject==20]<-13.7; age.df$age.Numeric[age.df$Subject==21]<-7.6; age.df$age.Numeric[age.df$Subject==22]<-9.5; age.df$age.Numeric[age.df$Subject==23]<-10.2; age.df$age.Numeric[age.df$Subject==24]<-10.8; age.df$age.Numeric[age.df$Subject==25]<-7.9; age.df$age.Numeric[age.df$Subject==26]<-12.4; age.df$age.Numeric[age.df$Subject==27]<-8.4; age.df$age.Numeric[age.df$Subject==28]<-11.5; age.df$age.Numeric[age.df$Subject==29]<-7.4; age.df$age.Numeric[age.df$Subject==30]<-15.9; age.df$age.Numeric[age.df$Subject==31]<-16.4; age.df$age.Numeric[age.df$Subject==32]<-7.7; age.df$age.Numeric[age.df$Subject==33]<-9.4; age.df$age.Numeric[age.df$Subject==34]<-12.4; age.df$age.Numeric[age.df$Subject==35]<-10.7; age.df$age.Numeric[age.df$Subject==36]<-11.9; age.df$age.Numeric[age.df$Subject==37]<-19.5; age.df$age.Numeric[age.df$Subject==38]<-9.4; age.df$age.Numeric[age.df$Subject==39]<-14.5; age.df$age.Numeric[age.df$Subject==40]<-11.6; age.df$age.Numeric[age.df$Subject==41]<-5.2; age.df$age.Numeric[age.df$Subject==42]<-9.1; age.df$age.Numeric[age.df$Subject==43]<-7.9; age.df$age.Numeric[age.df$Subject==44]<-7.5; age.df$age.Numeric[age.df$Subject==45]<-13.1; age.df$age.Numeric[age.df$Subject==46]<-8.9; age.df$age.Numeric[age.df$Subject==47]<-7.1; age.df$age.Numeric[age.df$Subject==48]<-14.9; age.df$age.Numeric[age.df$Subject==49]<-11.7; age.df$age.Numeric[age.df$Subject==50]<-8.5; age.df$age.Numeric[age.df$Subject==51]<-9.6; age.df$age.Numeric[age.df$Subject==52]<-15.2; age.df$age.Numeric[age.df$Subject==53]<-7.6; age.df$age.Numeric[age.df$Subject==54]<-10.4; age.df$age.Numeric[age.df$Subject==55]<-13.5; age.df$age.Numeric[age.df$Subject==56]<-8.7; age.df$age.Numeric[age.df$Subject==57]<-9.8; age.df$age.Numeric[age.df$Subject==58]<-7.1; age.df$age.Numeric[age.df$Subject==59]<-8.8; age.df$age.Numeric[age.df$Subject==60]<-13.2; age.df$age.Numeric[age.df$Subject==61]<-11.6; age.df$age.Numeric[age.df$Subject==62]<-7.3; age.df$age.Numeric[age.df$Subject==63]<-6.3; age.df$age.Numeric[age.df$Subject==64]<-18.1; age.df$age.Numeric[age.df$Subject==65]<-9; age.df$age.Numeric[age.df$Subject==66]<-6.6; age.df$age.Numeric[age.df$Subject==67]<-10.7; age.df$age.Numeric[age.df$Subject==68]<-14.2; age.df$age.Numeric[age.df$Subject==69]<-15.5; age.df$age.Numeric[age.df$Subject==70]<-13.3; age.df$age.Numeric[age.df$Subject==71]<-16.3; age.df$age.Numeric[age.df$Subject==72]<-11.6; age.df$age.Numeric[age.df$Subject==73]<-15.2; age.df$age.Numeric[age.df$Subject==74]<-11.8; age.df$age.Numeric[age.df$Subject==75]<-10.8; age.df$age.Numeric[age.df$Subject==76]<-8.4; age.df$age.Numeric[age.df$Subject==77]<-9.4; age.df$age.Numeric[age.df$Subject==78]<-20.5; age.df$age.Numeric[age.df$Subject==79]<-14.4; age.df$age.Numeric[age.df$Subject==80]<-8.7; age.df$age.Numeric[age.df$Subject==81]<-8.8; age.df$age.Numeric[age.df$Subject==82]<-11; age.df$age.Numeric[age.df$Subject==83]<-17.1; age.df$age.Numeric[age.df$Subject==84]<-8.1; age.df$age.Numeric[age.df$Subject==85]<-8.5; age.df$age.Numeric[age.df$Subject==86]<-11.7; age.df$age.Numeric[age.df$Subject==87]<-13.9; age.df$age.Numeric[age.df$Subject==88]<-14.5; age.df$age.Numeric[age.df$Subject==89]<-14.2; age.df$age.Numeric[age.df$Subject==90]<-10.2; age.df$age.Numeric[age.df$Subject==91]<-10.3; age.df$age.Numeric[age.df$Subject==92]<-9.9; age.df$age.Numeric[age.df$Subject==93]<-9.7; age.df$age.Numeric[age.df$Subject==94]<-12.5; age.df$age.Numeric[age.df$Subject==95]<-13; age.df$age.Numeric[age.df$Subject==96]<-11.2; age.df$age.Numeric[age.df$Subject==97]<-18.3; age.df$age.Numeric[age.df$Subject==98]<-10.4; age.df$age.Numeric[age.df$Subject==99]<-11.7; age.df$age.Numeric[age.df$Subject==100]<-13.7; age.df$age.Numeric[age.df$Subject==101]<-11.9; age.df$age.Numeric[age.df$Subject==102]<-8.9; age.df$age.Numeric[age.df$Subject==103]<-12.4; age.df$age.Numeric[age.df$Subject==104]<-9.4; age.df$age.Numeric[age.df$Subject==105]<-10.2; age.df$age.Numeric[age.df$Subject==106]<-7.9; age.df$age.Numeric[age.df$Subject==107]<-8.1; age.df$age.Numeric[age.df$Subject==108]<-16.7; age.df$age.Numeric[age.df$Subject==109]<-11.4; age.df$age.Numeric[age.df$Subject==110]<-9.7; age.df$age.Numeric[age.df$Subject==111]<-14.5; age.df$age.Numeric[age.df$Subject==112]<-8.8; age.df$age.Numeric[age.df$Subject==113]<-16.3; age.df$age.Numeric[age.df$Subject==114]<-17.7; age.df$age.Numeric[age.df$Subject==115]<-6.5; age.df$age.Numeric[age.df$Subject==116]<-11.5; age.df$age.Numeric[age.df$Subject==117]<-8.7; age.df$age.Numeric[age.df$Subject==118]<-20.3; age.df$age.Numeric[age.df$Subject==119]<-13.1; age.df$age.Numeric[age.df$Subject==120]<-12.7; age.df$age.Numeric[age.df$Subject==121]<-15; age.df$age.Numeric[age.df$Subject==122]<-6.7; age.df$age.Numeric[age.df$Subject==123]<-7.1; age.df$age.Numeric[age.df$Subject==124]<-7.3; age.df$age.Numeric[age.df$Subject==125]<-17; age.df$age.Numeric[age.df$Subject==126]<-7.4; age.df$age.Numeric[age.df$Subject==127]<-17.6; age.df$age.Numeric[age.df$Subject==128]<-8.2; age.df$age.Numeric[age.df$Subject==129]<-13.6; age.df$age.Numeric[age.df$Subject==130]<-9.8; age.df$age.Numeric[age.df$Subject==131]<-10.5; age.df$age.Numeric[age.df$Subject==132]<-8.8; age.df$age.Numeric[age.df$Subject==133]<-16.5; age.df$age.Numeric[age.df$Subject==134]<-16.1; age.df$age.Numeric[age.df$Subject==135]<-5.9; age.df$age.Numeric[age.df$Subject==136]<-8.2; age.df$age.Numeric[age.df$Subject==137]<-8.5; age.df$age.Numeric[age.df$Subject==138]<-13.8; age.df$age.Numeric[age.df$Subject==139]<-10.9; age.df$age.Numeric[age.df$Subject==140]<-7.7; age.df$age.Numeric[age.df$Subject==141]<-12.5; age.df$age.Numeric[age.df$Subject==142]<-7.5; age.df$age.Numeric[age.df$Subject==143]<-17.2; age.df$age.Numeric[age.df$Subject==144]<-8.5; age.df$age.Numeric[age.df$Subject==145]<-11.1; age.df$age.Numeric[age.df$Subject==146]<-11.2; age.df$age.Numeric[age.df$Subject==147]<-15.4; age.df$age.Numeric[age.df$Subject==148]<-8.9; age.df$age.Numeric[age.df$Subject==149]<-5.8; age.df$age.Numeric[age.df$Subject==150]<-14.6; age.df$age.Numeric[age.df$Subject==151]<-11.3; age.df$age.Numeric[age.df$Subject==152]<-13.7; age.df$age.Numeric[age.df$Subject==153]<-8.8; age.df$age.Numeric[age.df$Subject==154]<-15.3; age.df$age.Numeric[age.df$Subject==155]<-10.7; age.df$age.Numeric[age.df$Subject==156]<-9.6; age.df$age.Numeric[age.df$Subject==157]<-10.2 

# FD=0.20, n=126
age.df$age.Numeric[age.df$Subject==1]<-10.7
age.df$age.Numeric[age.df$Subject==2]<-11.7
age.df$age.Numeric[age.df$Subject==3]<-8.7
age.df$age.Numeric[age.df$Subject==4]<-8.4
age.df$age.Numeric[age.df$Subject==5]<-12.3
age.df$age.Numeric[age.df$Subject==6]<-11.8
age.df$age.Numeric[age.df$Subject==7]<-10
age.df$age.Numeric[age.df$Subject==8]<-9.5
age.df$age.Numeric[age.df$Subject==9]<-12
age.df$age.Numeric[age.df$Subject==10]<-13.3
age.df$age.Numeric[age.df$Subject==11]<-15.6
age.df$age.Numeric[age.df$Subject==12]<-11.3
age.df$age.Numeric[age.df$Subject==13]<-13.7
age.df$age.Numeric[age.df$Subject==14]<-9.5
age.df$age.Numeric[age.df$Subject==15]<-10.2
age.df$age.Numeric[age.df$Subject==16]<-12.4
age.df$age.Numeric[age.df$Subject==17]<-8.4
age.df$age.Numeric[age.df$Subject==18]<-11.5
age.df$age.Numeric[age.df$Subject==19]<-15.9
age.df$age.Numeric[age.df$Subject==20]<-16.4
age.df$age.Numeric[age.df$Subject==21]<-7.7
age.df$age.Numeric[age.df$Subject==22]<-9.4
age.df$age.Numeric[age.df$Subject==23]<-12.4
age.df$age.Numeric[age.df$Subject==24]<-10.7
age.df$age.Numeric[age.df$Subject==25]<-19.5
age.df$age.Numeric[age.df$Subject==26]<-9.4
age.df$age.Numeric[age.df$Subject==27]<-14.5
age.df$age.Numeric[age.df$Subject==28]<-11.6
age.df$age.Numeric[age.df$Subject==29]<-5.2
age.df$age.Numeric[age.df$Subject==30]<-9.1
age.df$age.Numeric[age.df$Subject==31]<-7.1
age.df$age.Numeric[age.df$Subject==32]<-14.9
age.df$age.Numeric[age.df$Subject==33]<-11.7
age.df$age.Numeric[age.df$Subject==34]<-8.5
age.df$age.Numeric[age.df$Subject==35]<-9.6
age.df$age.Numeric[age.df$Subject==36]<-15.2
age.df$age.Numeric[age.df$Subject==37]<-7.6
age.df$age.Numeric[age.df$Subject==38]<-10.4
age.df$age.Numeric[age.df$Subject==39]<-13.5
age.df$age.Numeric[age.df$Subject==40]<-9.8
age.df$age.Numeric[age.df$Subject==41]<-7.1
age.df$age.Numeric[age.df$Subject==42]<-13.2
age.df$age.Numeric[age.df$Subject==43]<-11.6
age.df$age.Numeric[age.df$Subject==44]<-6.3
age.df$age.Numeric[age.df$Subject==45]<-18.1
age.df$age.Numeric[age.df$Subject==46]<-9
age.df$age.Numeric[age.df$Subject==47]<-6.6
age.df$age.Numeric[age.df$Subject==48]<-10.7
age.df$age.Numeric[age.df$Subject==49]<-14.2
age.df$age.Numeric[age.df$Subject==50]<-15.5
age.df$age.Numeric[age.df$Subject==51]<-13.3
age.df$age.Numeric[age.df$Subject==52]<-16.3
age.df$age.Numeric[age.df$Subject==53]<-11.6
age.df$age.Numeric[age.df$Subject==54]<-15.2
age.df$age.Numeric[age.df$Subject==55]<-11.8
age.df$age.Numeric[age.df$Subject==56]<-10.8
age.df$age.Numeric[age.df$Subject==57]<-8.4
age.df$age.Numeric[age.df$Subject==58]<-20.5
age.df$age.Numeric[age.df$Subject==59]<-14.4
age.df$age.Numeric[age.df$Subject==60]<-8.7
age.df$age.Numeric[age.df$Subject==61]<-8.8
age.df$age.Numeric[age.df$Subject==62]<-11
age.df$age.Numeric[age.df$Subject==63]<-17.1
age.df$age.Numeric[age.df$Subject==64]<-8.1
age.df$age.Numeric[age.df$Subject==65]<-8.5
age.df$age.Numeric[age.df$Subject==66]<-11.7
age.df$age.Numeric[age.df$Subject==67]<-13.9
age.df$age.Numeric[age.df$Subject==68]<-14.5
age.df$age.Numeric[age.df$Subject==69]<-14.2
age.df$age.Numeric[age.df$Subject==70]<-10.2
age.df$age.Numeric[age.df$Subject==71]<-10.3
age.df$age.Numeric[age.df$Subject==72]<-9.9
age.df$age.Numeric[age.df$Subject==73]<-9.7
age.df$age.Numeric[age.df$Subject==74]<-12.5
age.df$age.Numeric[age.df$Subject==75]<-11.2
age.df$age.Numeric[age.df$Subject==76]<-18.3
age.df$age.Numeric[age.df$Subject==77]<-10.4
age.df$age.Numeric[age.df$Subject==78]<-11.7
age.df$age.Numeric[age.df$Subject==79]<-13.7
age.df$age.Numeric[age.df$Subject==80]<-11.9
age.df$age.Numeric[age.df$Subject==81]<-8.9
age.df$age.Numeric[age.df$Subject==82]<-12.4
age.df$age.Numeric[age.df$Subject==83]<-9.4
age.df$age.Numeric[age.df$Subject==84]<-7.9
age.df$age.Numeric[age.df$Subject==85]<-8.1
age.df$age.Numeric[age.df$Subject==86]<-16.7
age.df$age.Numeric[age.df$Subject==87]<-11.4
age.df$age.Numeric[age.df$Subject==88]<-14.5
age.df$age.Numeric[age.df$Subject==89]<-16.3
age.df$age.Numeric[age.df$Subject==90]<-17.7
age.df$age.Numeric[age.df$Subject==91]<-11.5
age.df$age.Numeric[age.df$Subject==92]<-8.7
age.df$age.Numeric[age.df$Subject==93]<-20.3
age.df$age.Numeric[age.df$Subject==94]<-13.1
age.df$age.Numeric[age.df$Subject==95]<-12.7
age.df$age.Numeric[age.df$Subject==96]<-15
age.df$age.Numeric[age.df$Subject==97]<-6.7
age.df$age.Numeric[age.df$Subject==98]<-7.1
age.df$age.Numeric[age.df$Subject==99]<-17
age.df$age.Numeric[age.df$Subject==100]<-7.4
age.df$age.Numeric[age.df$Subject==101]<-8.2
age.df$age.Numeric[age.df$Subject==102]<-13.6
age.df$age.Numeric[age.df$Subject==103]<-10.5
age.df$age.Numeric[age.df$Subject==104]<-8.8
age.df$age.Numeric[age.df$Subject==105]<-16.5
age.df$age.Numeric[age.df$Subject==106]<-16.1
age.df$age.Numeric[age.df$Subject==107]<-5.9
age.df$age.Numeric[age.df$Subject==108]<-8.5
age.df$age.Numeric[age.df$Subject==109]<-13.8
age.df$age.Numeric[age.df$Subject==110]<-10.9
age.df$age.Numeric[age.df$Subject==111]<-7.7
age.df$age.Numeric[age.df$Subject==112]<-12.5
age.df$age.Numeric[age.df$Subject==113]<-7.5
age.df$age.Numeric[age.df$Subject==114]<-17.2
age.df$age.Numeric[age.df$Subject==115]<-8.5
age.df$age.Numeric[age.df$Subject==116]<-11.1
age.df$age.Numeric[age.df$Subject==117]<-11.2
age.df$age.Numeric[age.df$Subject==118]<-15.4
age.df$age.Numeric[age.df$Subject==119]<-8.9
age.df$age.Numeric[age.df$Subject==120]<-14.6
age.df$age.Numeric[age.df$Subject==121]<-11.3
age.df$age.Numeric[age.df$Subject==122]<-8.8
age.df$age.Numeric[age.df$Subject==123]<-15.3
age.df$age.Numeric[age.df$Subject==124]<-10.7
age.df$age.Numeric[age.df$Subject==125]<-9.6
age.df$age.Numeric[age.df$Subject==126]<-10.2

head(age.df)
tail(age.df)
age.df$age.Numeric[age.df$Subject==80]

# --- Introduce Diagnosis ---
# FD=0.5, n=157
age.df$Diagnosis[age.df$Subject==1]<-1; age.df$Diagnosis[age.df$Subject==2]<-0; age.df$Diagnosis[age.df$Subject==3]<-1; age.df$Diagnosis[age.df$Subject==4]<-1; age.df$Diagnosis[age.df$Subject==5]<-0; age.df$Diagnosis[age.df$Subject==6]<-1; age.df$Diagnosis[age.df$Subject==7]<-0; age.df$Diagnosis[age.df$Subject==8]<-1; age.df$Diagnosis[age.df$Subject==9]<-0; age.df$Diagnosis[age.df$Subject==10]<-1; age.df$Diagnosis[age.df$Subject==11]<-0; age.df$Diagnosis[age.df$Subject==12]<-0; age.df$Diagnosis[age.df$Subject==13]<-1; age.df$Diagnosis[age.df$Subject==14]<-0; age.df$Diagnosis[age.df$Subject==15]<-0; age.df$Diagnosis[age.df$Subject==16]<-1; age.df$Diagnosis[age.df$Subject==17]<-0; age.df$Diagnosis[age.df$Subject==18]<-0; age.df$Diagnosis[age.df$Subject==19]<-0; age.df$Diagnosis[age.df$Subject==20]<-1; age.df$Diagnosis[age.df$Subject==21]<-0; age.df$Diagnosis[age.df$Subject==22]<-1; age.df$Diagnosis[age.df$Subject==23]<-1; age.df$Diagnosis[age.df$Subject==24]<-0; age.df$Diagnosis[age.df$Subject==25]<-0; age.df$Diagnosis[age.df$Subject==26]<-0; age.df$Diagnosis[age.df$Subject==27]<-1; age.df$Diagnosis[age.df$Subject==28]<-0; age.df$Diagnosis[age.df$Subject==29]<-0; age.df$Diagnosis[age.df$Subject==30]<-1; age.df$Diagnosis[age.df$Subject==31]<-0; age.df$Diagnosis[age.df$Subject==32]<-1; age.df$Diagnosis[age.df$Subject==33]<-0; age.df$Diagnosis[age.df$Subject==34]<-0; age.df$Diagnosis[age.df$Subject==35]<-0; age.df$Diagnosis[age.df$Subject==36]<-0; age.df$Diagnosis[age.df$Subject==37]<-1; age.df$Diagnosis[age.df$Subject==38]<-0; age.df$Diagnosis[age.df$Subject==39]<-0; age.df$Diagnosis[age.df$Subject==40]<-1; age.df$Diagnosis[age.df$Subject==41]<-1; age.df$Diagnosis[age.df$Subject==42]<-0; age.df$Diagnosis[age.df$Subject==43]<-1; age.df$Diagnosis[age.df$Subject==44]<-0; age.df$Diagnosis[age.df$Subject==45]<-1; age.df$Diagnosis[age.df$Subject==46]<-0; age.df$Diagnosis[age.df$Subject==47]<-0; age.df$Diagnosis[age.df$Subject==48]<-0; age.df$Diagnosis[age.df$Subject==49]<-1; age.df$Diagnosis[age.df$Subject==50]<-1; age.df$Diagnosis[age.df$Subject==51]<-0; age.df$Diagnosis[age.df$Subject==52]<-0; age.df$Diagnosis[age.df$Subject==53]<-0; age.df$Diagnosis[age.df$Subject==54]<-0; age.df$Diagnosis[age.df$Subject==55]<-0; age.df$Diagnosis[age.df$Subject==56]<-0; age.df$Diagnosis[age.df$Subject==57]<-0; age.df$Diagnosis[age.df$Subject==58]<-1; age.df$Diagnosis[age.df$Subject==59]<-0; age.df$Diagnosis[age.df$Subject==60]<-0; age.df$Diagnosis[age.df$Subject==61]<-1; age.df$Diagnosis[age.df$Subject==62]<-1; age.df$Diagnosis[age.df$Subject==63]<-0; age.df$Diagnosis[age.df$Subject==64]<-0; age.df$Diagnosis[age.df$Subject==65]<-1; age.df$Diagnosis[age.df$Subject==66]<-0; age.df$Diagnosis[age.df$Subject==67]<-1; age.df$Diagnosis[age.df$Subject==68]<-0; age.df$Diagnosis[age.df$Subject==69]<-0; age.df$Diagnosis[age.df$Subject==70]<-0; age.df$Diagnosis[age.df$Subject==71]<-1; age.df$Diagnosis[age.df$Subject==72]<-0; age.df$Diagnosis[age.df$Subject==73]<-0; age.df$Diagnosis[age.df$Subject==74]<-0; age.df$Diagnosis[age.df$Subject==75]<-0; age.df$Diagnosis[age.df$Subject==76]<-0; age.df$Diagnosis[age.df$Subject==77]<-0; age.df$Diagnosis[age.df$Subject==78]<-1; age.df$Diagnosis[age.df$Subject==79]<-1; age.df$Diagnosis[age.df$Subject==80]<-1; age.df$Diagnosis[age.df$Subject==81]<-0; age.df$Diagnosis[age.df$Subject==82]<-0; age.df$Diagnosis[age.df$Subject==83]<-0; age.df$Diagnosis[age.df$Subject==84]<-1; age.df$Diagnosis[age.df$Subject==85]<-1; age.df$Diagnosis[age.df$Subject==86]<-0; age.df$Diagnosis[age.df$Subject==87]<-0; age.df$Diagnosis[age.df$Subject==88]<-1; age.df$Diagnosis[age.df$Subject==89]<-1; age.df$Diagnosis[age.df$Subject==90]<-0; age.df$Diagnosis[age.df$Subject==91]<-0; age.df$Diagnosis[age.df$Subject==92]<-0; age.df$Diagnosis[age.df$Subject==93]<-0; age.df$Diagnosis[age.df$Subject==94]<-0; age.df$Diagnosis[age.df$Subject==95]<-1; age.df$Diagnosis[age.df$Subject==96]<-1; age.df$Diagnosis[age.df$Subject==97]<-1; age.df$Diagnosis[age.df$Subject==98]<-1; age.df$Diagnosis[age.df$Subject==99]<-1; age.df$Diagnosis[age.df$Subject==100]<-0; age.df$Diagnosis[age.df$Subject==101]<-0; age.df$Diagnosis[age.df$Subject==102]<-1; age.df$Diagnosis[age.df$Subject==103]<-0; age.df$Diagnosis[age.df$Subject==104]<-0; age.df$Diagnosis[age.df$Subject==105]<-1; age.df$Diagnosis[age.df$Subject==106]<-1; age.df$Diagnosis[age.df$Subject==107]<-0; age.df$Diagnosis[age.df$Subject==108]<-0; age.df$Diagnosis[age.df$Subject==109]<-1; age.df$Diagnosis[age.df$Subject==110]<-0; age.df$Diagnosis[age.df$Subject==111]<-1; age.df$Diagnosis[age.df$Subject==112]<-1; age.df$Diagnosis[age.df$Subject==113]<-0; age.df$Diagnosis[age.df$Subject==114]<-1; age.df$Diagnosis[age.df$Subject==115]<-1; age.df$Diagnosis[age.df$Subject==116]<-0; age.df$Diagnosis[age.df$Subject==117]<-1; age.df$Diagnosis[age.df$Subject==118]<-0; age.df$Diagnosis[age.df$Subject==119]<-1; age.df$Diagnosis[age.df$Subject==120]<-1; age.df$Diagnosis[age.df$Subject==121]<-0; age.df$Diagnosis[age.df$Subject==122]<-0; age.df$Diagnosis[age.df$Subject==123]<-1; age.df$Diagnosis[age.df$Subject==124]<-0; age.df$Diagnosis[age.df$Subject==125]<-1; age.df$Diagnosis[age.df$Subject==126]<-0; age.df$Diagnosis[age.df$Subject==127]<-0; age.df$Diagnosis[age.df$Subject==128]<-0; age.df$Diagnosis[age.df$Subject==129]<-0; age.df$Diagnosis[age.df$Subject==130]<-0; age.df$Diagnosis[age.df$Subject==131]<-1; age.df$Diagnosis[age.df$Subject==132]<-0; age.df$Diagnosis[age.df$Subject==133]<-1; age.df$Diagnosis[age.df$Subject==134]<-1; age.df$Diagnosis[age.df$Subject==135]<-0; age.df$Diagnosis[age.df$Subject==136]<-1; age.df$Diagnosis[age.df$Subject==137]<-0; age.df$Diagnosis[age.df$Subject==138]<-1; age.df$Diagnosis[age.df$Subject==139]<-1; age.df$Diagnosis[age.df$Subject==140]<-0; age.df$Diagnosis[age.df$Subject==141]<-0; age.df$Diagnosis[age.df$Subject==142]<-0; age.df$Diagnosis[age.df$Subject==143]<-0; age.df$Diagnosis[age.df$Subject==144]<-0; age.df$Diagnosis[age.df$Subject==145]<-1; age.df$Diagnosis[age.df$Subject==146]<-1; age.df$Diagnosis[age.df$Subject==147]<-0; age.df$Diagnosis[age.df$Subject==148]<-1; age.df$Diagnosis[age.df$Subject==149]<-0; age.df$Diagnosis[age.df$Subject==150]<-1; age.df$Diagnosis[age.df$Subject==151]<-0; age.df$Diagnosis[age.df$Subject==152]<-0; age.df$Diagnosis[age.df$Subject==153]<-0; age.df$Diagnosis[age.df$Subject==154]<-0; age.df$Diagnosis[age.df$Subject==155]<-0; age.df$Diagnosis[age.df$Subject==156]<-1; age.df$Diagnosis[age.df$Subject==157]<-0

# FD=0.20, n=126
age.df$Diagnosis[age.df$Subject==1]<-2
age.df$Diagnosis[age.df$Subject==2]<-1
age.df$Diagnosis[age.df$Subject==3]<-1
age.df$Diagnosis[age.df$Subject==4]<-1
age.df$Diagnosis[age.df$Subject==5]<-1
age.df$Diagnosis[age.df$Subject==6]<-2
age.df$Diagnosis[age.df$Subject==7]<-2
age.df$Diagnosis[age.df$Subject==8]<-1
age.df$Diagnosis[age.df$Subject==9]<-2
age.df$Diagnosis[age.df$Subject==10]<-1
age.df$Diagnosis[age.df$Subject==11]<-2
age.df$Diagnosis[age.df$Subject==12]<-2
age.df$Diagnosis[age.df$Subject==13]<-1
age.df$Diagnosis[age.df$Subject==14]<-1
age.df$Diagnosis[age.df$Subject==15]<-1
age.df$Diagnosis[age.df$Subject==16]<-2
age.df$Diagnosis[age.df$Subject==17]<-1
age.df$Diagnosis[age.df$Subject==18]<-2
age.df$Diagnosis[age.df$Subject==19]<-1
age.df$Diagnosis[age.df$Subject==20]<-2
age.df$Diagnosis[age.df$Subject==21]<-1
age.df$Diagnosis[age.df$Subject==22]<-2
age.df$Diagnosis[age.df$Subject==23]<-2
age.df$Diagnosis[age.df$Subject==24]<-2
age.df$Diagnosis[age.df$Subject==25]<-1
age.df$Diagnosis[age.df$Subject==26]<-2
age.df$Diagnosis[age.df$Subject==27]<-2
age.df$Diagnosis[age.df$Subject==28]<-1
age.df$Diagnosis[age.df$Subject==29]<-1
age.df$Diagnosis[age.df$Subject==30]<-2
age.df$Diagnosis[age.df$Subject==31]<-2
age.df$Diagnosis[age.df$Subject==32]<-2
age.df$Diagnosis[age.df$Subject==33]<-1
age.df$Diagnosis[age.df$Subject==34]<-1
age.df$Diagnosis[age.df$Subject==35]<-2
age.df$Diagnosis[age.df$Subject==36]<-2
age.df$Diagnosis[age.df$Subject==37]<-2
age.df$Diagnosis[age.df$Subject==38]<-2
age.df$Diagnosis[age.df$Subject==39]<-2
age.df$Diagnosis[age.df$Subject==40]<-2
age.df$Diagnosis[age.df$Subject==41]<-1
age.df$Diagnosis[age.df$Subject==42]<-2
age.df$Diagnosis[age.df$Subject==43]<-1
age.df$Diagnosis[age.df$Subject==44]<-2
age.df$Diagnosis[age.df$Subject==45]<-2
age.df$Diagnosis[age.df$Subject==46]<-1
age.df$Diagnosis[age.df$Subject==47]<-2
age.df$Diagnosis[age.df$Subject==48]<-1
age.df$Diagnosis[age.df$Subject==49]<-2
age.df$Diagnosis[age.df$Subject==50]<-2
age.df$Diagnosis[age.df$Subject==51]<-2
age.df$Diagnosis[age.df$Subject==52]<-1
age.df$Diagnosis[age.df$Subject==53]<-2
age.df$Diagnosis[age.df$Subject==54]<-2
age.df$Diagnosis[age.df$Subject==55]<-2
age.df$Diagnosis[age.df$Subject==56]<-2
age.df$Diagnosis[age.df$Subject==57]<-2
age.df$Diagnosis[age.df$Subject==58]<-1
age.df$Diagnosis[age.df$Subject==59]<-1
age.df$Diagnosis[age.df$Subject==60]<-1
age.df$Diagnosis[age.df$Subject==61]<-2
age.df$Diagnosis[age.df$Subject==62]<-2
age.df$Diagnosis[age.df$Subject==63]<-2
age.df$Diagnosis[age.df$Subject==64]<-1
age.df$Diagnosis[age.df$Subject==65]<-1
age.df$Diagnosis[age.df$Subject==66]<-2
age.df$Diagnosis[age.df$Subject==67]<-2
age.df$Diagnosis[age.df$Subject==68]<-1
age.df$Diagnosis[age.df$Subject==69]<-1
age.df$Diagnosis[age.df$Subject==70]<-2
age.df$Diagnosis[age.df$Subject==71]<-2
age.df$Diagnosis[age.df$Subject==72]<-2
age.df$Diagnosis[age.df$Subject==73]<-2
age.df$Diagnosis[age.df$Subject==74]<-2
age.df$Diagnosis[age.df$Subject==75]<-1
age.df$Diagnosis[age.df$Subject==76]<-1
age.df$Diagnosis[age.df$Subject==77]<-1
age.df$Diagnosis[age.df$Subject==78]<-1
age.df$Diagnosis[age.df$Subject==79]<-2
age.df$Diagnosis[age.df$Subject==80]<-2
age.df$Diagnosis[age.df$Subject==81]<-1
age.df$Diagnosis[age.df$Subject==82]<-2
age.df$Diagnosis[age.df$Subject==83]<-2
age.df$Diagnosis[age.df$Subject==84]<-1
age.df$Diagnosis[age.df$Subject==85]<-2
age.df$Diagnosis[age.df$Subject==86]<-2
age.df$Diagnosis[age.df$Subject==87]<-1
age.df$Diagnosis[age.df$Subject==88]<-1
age.df$Diagnosis[age.df$Subject==89]<-2
age.df$Diagnosis[age.df$Subject==90]<-1
age.df$Diagnosis[age.df$Subject==91]<-2
age.df$Diagnosis[age.df$Subject==92]<-1
age.df$Diagnosis[age.df$Subject==93]<-2
age.df$Diagnosis[age.df$Subject==94]<-1
age.df$Diagnosis[age.df$Subject==95]<-1
age.df$Diagnosis[age.df$Subject==96]<-2
age.df$Diagnosis[age.df$Subject==97]<-2
age.df$Diagnosis[age.df$Subject==98]<-1
age.df$Diagnosis[age.df$Subject==99]<-1
age.df$Diagnosis[age.df$Subject==100]<-2
age.df$Diagnosis[age.df$Subject==101]<-2
age.df$Diagnosis[age.df$Subject==102]<-2
age.df$Diagnosis[age.df$Subject==103]<-1
age.df$Diagnosis[age.df$Subject==104]<-2
age.df$Diagnosis[age.df$Subject==105]<-1
age.df$Diagnosis[age.df$Subject==106]<-1
age.df$Diagnosis[age.df$Subject==107]<-2
age.df$Diagnosis[age.df$Subject==108]<-2
age.df$Diagnosis[age.df$Subject==109]<-1
age.df$Diagnosis[age.df$Subject==110]<-1
age.df$Diagnosis[age.df$Subject==111]<-2
age.df$Diagnosis[age.df$Subject==112]<-2
age.df$Diagnosis[age.df$Subject==113]<-2
age.df$Diagnosis[age.df$Subject==114]<-2
age.df$Diagnosis[age.df$Subject==115]<-2
age.df$Diagnosis[age.df$Subject==116]<-1
age.df$Diagnosis[age.df$Subject==117]<-1
age.df$Diagnosis[age.df$Subject==118]<-2
age.df$Diagnosis[age.df$Subject==119]<-1
age.df$Diagnosis[age.df$Subject==120]<-1
age.df$Diagnosis[age.df$Subject==121]<-2
age.df$Diagnosis[age.df$Subject==122]<-2
age.df$Diagnosis[age.df$Subject==123]<-2
age.df$Diagnosis[age.df$Subject==124]<-2
age.df$Diagnosis[age.df$Subject==125]<-1
age.df$Diagnosis[age.df$Subject==126]<-2
head(age.df)

# --- Introduce Site ---
# FD=0.5, n=157
age.df$Site[age.df$Subject==1]<-2; age.df$Site[age.df$Subject==2]<-2; age.df$Site[age.df$Subject==3]<-2; age.df$Site[age.df$Subject==4]<-2; age.df$Site[age.df$Subject==5]<-3; age.df$Site[age.df$Subject==6]<-2; age.df$Site[age.df$Subject==7]<-3; age.df$Site[age.df$Subject==8]<-2; age.df$Site[age.df$Subject==9]<-2; age.df$Site[age.df$Subject==10]<-2; age.df$Site[age.df$Subject==11]<-3; age.df$Site[age.df$Subject==12]<-3; age.df$Site[age.df$Subject==13]<-3; age.df$Site[age.df$Subject==14]<-2; age.df$Site[age.df$Subject==15]<-2; age.df$Site[age.df$Subject==16]<-2; age.df$Site[age.df$Subject==17]<-3; age.df$Site[age.df$Subject==18]<-2; age.df$Site[age.df$Subject==19]<-2; age.df$Site[age.df$Subject==20]<-2; age.df$Site[age.df$Subject==21]<-2; age.df$Site[age.df$Subject==22]<-3; age.df$Site[age.df$Subject==23]<-2; age.df$Site[age.df$Subject==24]<-2; age.df$Site[age.df$Subject==25]<-3; age.df$Site[age.df$Subject==26]<-2; age.df$Site[age.df$Subject==27]<-2; age.df$Site[age.df$Subject==28]<-3; age.df$Site[age.df$Subject==29]<-2; age.df$Site[age.df$Subject==30]<-3; age.df$Site[age.df$Subject==31]<-3; age.df$Site[age.df$Subject==32]<-3; age.df$Site[age.df$Subject==33]<-2; age.df$Site[age.df$Subject==34]<-2; age.df$Site[age.df$Subject==35]<-2; age.df$Site[age.df$Subject==36]<-3; age.df$Site[age.df$Subject==37]<-2; age.df$Site[age.df$Subject==38]<-2; age.df$Site[age.df$Subject==39]<-2; age.df$Site[age.df$Subject==40]<-2; age.df$Site[age.df$Subject==41]<-2; age.df$Site[age.df$Subject==42]<-3; age.df$Site[age.df$Subject==43]<-2; age.df$Site[age.df$Subject==44]<-2; age.df$Site[age.df$Subject==45]<-2; age.df$Site[age.df$Subject==46]<-3; age.df$Site[age.df$Subject==47]<-3; age.df$Site[age.df$Subject==48]<-2; age.df$Site[age.df$Subject==49]<-3; age.df$Site[age.df$Subject==50]<-3; age.df$Site[age.df$Subject==51]<-3; age.df$Site[age.df$Subject==52]<-3; age.df$Site[age.df$Subject==53]<-2; age.df$Site[age.df$Subject==54]<-3; age.df$Site[age.df$Subject==55]<-2; age.df$Site[age.df$Subject==56]<-2; age.df$Site[age.df$Subject==57]<-2; age.df$Site[age.df$Subject==58]<-2; age.df$Site[age.df$Subject==59]<-3; age.df$Site[age.df$Subject==60]<-2; age.df$Site[age.df$Subject==61]<-2; age.df$Site[age.df$Subject==62]<-2; age.df$Site[age.df$Subject==63]<-2; age.df$Site[age.df$Subject==64]<-2; age.df$Site[age.df$Subject==65]<-3; age.df$Site[age.df$Subject==66]<-2; age.df$Site[age.df$Subject==67]<-3; age.df$Site[age.df$Subject==68]<-2; age.df$Site[age.df$Subject==69]<-2; age.df$Site[age.df$Subject==70]<-3; age.df$Site[age.df$Subject==71]<-2; age.df$Site[age.df$Subject==72]<-3; age.df$Site[age.df$Subject==73]<-2; age.df$Site[age.df$Subject==74]<-3; age.df$Site[age.df$Subject==75]<-2; age.df$Site[age.df$Subject==76]<-2; age.df$Site[age.df$Subject==77]<-2; age.df$Site[age.df$Subject==78]<-3; age.df$Site[age.df$Subject==79]<-3; age.df$Site[age.df$Subject==80]<-2; age.df$Site[age.df$Subject==81]<-2; age.df$Site[age.df$Subject==82]<-2; age.df$Site[age.df$Subject==83]<-3; age.df$Site[age.df$Subject==84]<-3; age.df$Site[age.df$Subject==85]<-2; age.df$Site[age.df$Subject==86]<-2; age.df$Site[age.df$Subject==87]<-2; age.df$Site[age.df$Subject==88]<-2; age.df$Site[age.df$Subject==89]<-2; age.df$Site[age.df$Subject==90]<-3; age.df$Site[age.df$Subject==91]<-3; age.df$Site[age.df$Subject==92]<-2; age.df$Site[age.df$Subject==93]<-2; age.df$Site[age.df$Subject==94]<-3; age.df$Site[age.df$Subject==95]<-2; age.df$Site[age.df$Subject==96]<-2; age.df$Site[age.df$Subject==97]<-2; age.df$Site[age.df$Subject==98]<-2; age.df$Site[age.df$Subject==99]<-2; age.df$Site[age.df$Subject==100]<-2; age.df$Site[age.df$Subject==101]<-3; age.df$Site[age.df$Subject==102]<-2; age.df$Site[age.df$Subject==103]<-3; age.df$Site[age.df$Subject==104]<-2; age.df$Site[age.df$Subject==105]<-3; age.df$Site[age.df$Subject==106]<-2; age.df$Site[age.df$Subject==107]<-2; age.df$Site[age.df$Subject==108]<-3; age.df$Site[age.df$Subject==109]<-2; age.df$Site[age.df$Subject==110]<-2; age.df$Site[age.df$Subject==111]<-2; age.df$Site[age.df$Subject==112]<-2; age.df$Site[age.df$Subject==113]<-2; age.df$Site[age.df$Subject==114]<-2; age.df$Site[age.df$Subject==115]<-2; age.df$Site[age.df$Subject==116]<-2; age.df$Site[age.df$Subject==117]<-2; age.df$Site[age.df$Subject==118]<-2; age.df$Site[age.df$Subject==119]<-2; age.df$Site[age.df$Subject==120]<-2; age.df$Site[age.df$Subject==121]<-2; age.df$Site[age.df$Subject==122]<-3; age.df$Site[age.df$Subject==123]<-2; age.df$Site[age.df$Subject==124]<-3; age.df$Site[age.df$Subject==125]<-3; age.df$Site[age.df$Subject==126]<-3; age.df$Site[age.df$Subject==127]<-2; age.df$Site[age.df$Subject==128]<-2; age.df$Site[age.df$Subject==129]<-2; age.df$Site[age.df$Subject==130]<-2; age.df$Site[age.df$Subject==131]<-2; age.df$Site[age.df$Subject==132]<-2; age.df$Site[age.df$Subject==133]<-3; age.df$Site[age.df$Subject==134]<-2; age.df$Site[age.df$Subject==135]<-3; age.df$Site[age.df$Subject==136]<-2; age.df$Site[age.df$Subject==137]<-3; age.df$Site[age.df$Subject==138]<-2; age.df$Site[age.df$Subject==139]<-2; age.df$Site[age.df$Subject==140]<-3; age.df$Site[age.df$Subject==141]<-2; age.df$Site[age.df$Subject==142]<-2; age.df$Site[age.df$Subject==143]<-3; age.df$Site[age.df$Subject==144]<-3; age.df$Site[age.df$Subject==145]<-3; age.df$Site[age.df$Subject==146]<-2; age.df$Site[age.df$Subject==147]<-3; age.df$Site[age.df$Subject==148]<-3; age.df$Site[age.df$Subject==149]<-2; age.df$Site[age.df$Subject==150]<-2; age.df$Site[age.df$Subject==151]<-3; age.df$Site[age.df$Subject==152]<-2; age.df$Site[age.df$Subject==153]<-3; age.df$Site[age.df$Subject==154]<-3; age.df$Site[age.df$Subject==155]<-2; age.df$Site[age.df$Subject==156]<-3; age.df$Site[age.df$Subject==157]<-2

# FD=0.20, n=126
head(age.df)
age.df$Site[age.df$Subject==1]<-2
age.df$Site[age.df$Subject==2]<-2
age.df$Site[age.df$Subject==3]<-2
age.df$Site[age.df$Subject==4]<-2
age.df$Site[age.df$Subject==5]<-2
age.df$Site[age.df$Subject==6]<-3
age.df$Site[age.df$Subject==7]<-3
age.df$Site[age.df$Subject==8]<-3
age.df$Site[age.df$Subject==9]<-2
age.df$Site[age.df$Subject==10]<-2
age.df$Site[age.df$Subject==11]<-3
age.df$Site[age.df$Subject==12]<-2
age.df$Site[age.df$Subject==13]<-2
age.df$Site[age.df$Subject==14]<-3
age.df$Site[age.df$Subject==15]<-2
age.df$Site[age.df$Subject==16]<-2
age.df$Site[age.df$Subject==17]<-2
age.df$Site[age.df$Subject==18]<-3
age.df$Site[age.df$Subject==19]<-3
age.df$Site[age.df$Subject==20]<-3
age.df$Site[age.df$Subject==21]<-3
age.df$Site[age.df$Subject==22]<-2
age.df$Site[age.df$Subject==23]<-2
age.df$Site[age.df$Subject==24]<-2
age.df$Site[age.df$Subject==25]<-2
age.df$Site[age.df$Subject==26]<-2
age.df$Site[age.df$Subject==27]<-2
age.df$Site[age.df$Subject==28]<-2
age.df$Site[age.df$Subject==29]<-2
age.df$Site[age.df$Subject==30]<-3
age.df$Site[age.df$Subject==31]<-3
age.df$Site[age.df$Subject==32]<-2
age.df$Site[age.df$Subject==33]<-3
age.df$Site[age.df$Subject==34]<-3
age.df$Site[age.df$Subject==35]<-3
age.df$Site[age.df$Subject==36]<-3
age.df$Site[age.df$Subject==37]<-2
age.df$Site[age.df$Subject==38]<-3
age.df$Site[age.df$Subject==39]<-2
age.df$Site[age.df$Subject==40]<-2
age.df$Site[age.df$Subject==41]<-2
age.df$Site[age.df$Subject==42]<-2
age.df$Site[age.df$Subject==43]<-2
age.df$Site[age.df$Subject==44]<-2
age.df$Site[age.df$Subject==45]<-2
age.df$Site[age.df$Subject==46]<-3
age.df$Site[age.df$Subject==47]<-2
age.df$Site[age.df$Subject==48]<-3
age.df$Site[age.df$Subject==49]<-2
age.df$Site[age.df$Subject==50]<-2
age.df$Site[age.df$Subject==51]<-3
age.df$Site[age.df$Subject==52]<-2
age.df$Site[age.df$Subject==53]<-3
age.df$Site[age.df$Subject==54]<-2
age.df$Site[age.df$Subject==55]<-3
age.df$Site[age.df$Subject==56]<-2
age.df$Site[age.df$Subject==57]<-2
age.df$Site[age.df$Subject==58]<-3
age.df$Site[age.df$Subject==59]<-3
age.df$Site[age.df$Subject==60]<-2
age.df$Site[age.df$Subject==61]<-2
age.df$Site[age.df$Subject==62]<-2
age.df$Site[age.df$Subject==63]<-3
age.df$Site[age.df$Subject==64]<-3
age.df$Site[age.df$Subject==65]<-2
age.df$Site[age.df$Subject==66]<-2
age.df$Site[age.df$Subject==67]<-2
age.df$Site[age.df$Subject==68]<-2
age.df$Site[age.df$Subject==69]<-2
age.df$Site[age.df$Subject==70]<-3
age.df$Site[age.df$Subject==71]<-3
age.df$Site[age.df$Subject==72]<-2
age.df$Site[age.df$Subject==73]<-2
age.df$Site[age.df$Subject==74]<-3
age.df$Site[age.df$Subject==75]<-2
age.df$Site[age.df$Subject==76]<-2
age.df$Site[age.df$Subject==77]<-2
age.df$Site[age.df$Subject==78]<-2
age.df$Site[age.df$Subject==79]<-2
age.df$Site[age.df$Subject==80]<-3
age.df$Site[age.df$Subject==81]<-2
age.df$Site[age.df$Subject==82]<-3
age.df$Site[age.df$Subject==83]<-2
age.df$Site[age.df$Subject==84]<-2
age.df$Site[age.df$Subject==85]<-2
age.df$Site[age.df$Subject==86]<-3
age.df$Site[age.df$Subject==87]<-2
age.df$Site[age.df$Subject==88]<-2
age.df$Site[age.df$Subject==89]<-2
age.df$Site[age.df$Subject==90]<-2
age.df$Site[age.df$Subject==91]<-2
age.df$Site[age.df$Subject==92]<-2
age.df$Site[age.df$Subject==93]<-2
age.df$Site[age.df$Subject==94]<-2
age.df$Site[age.df$Subject==95]<-2
age.df$Site[age.df$Subject==96]<-2
age.df$Site[age.df$Subject==97]<-3
age.df$Site[age.df$Subject==98]<-2
age.df$Site[age.df$Subject==99]<-3
age.df$Site[age.df$Subject==100]<-3
age.df$Site[age.df$Subject==101]<-2
age.df$Site[age.df$Subject==102]<-2
age.df$Site[age.df$Subject==103]<-2
age.df$Site[age.df$Subject==104]<-2
age.df$Site[age.df$Subject==105]<-3
age.df$Site[age.df$Subject==106]<-2
age.df$Site[age.df$Subject==107]<-3
age.df$Site[age.df$Subject==108]<-3
age.df$Site[age.df$Subject==109]<-2
age.df$Site[age.df$Subject==110]<-2
age.df$Site[age.df$Subject==111]<-3
age.df$Site[age.df$Subject==112]<-2
age.df$Site[age.df$Subject==113]<-2
age.df$Site[age.df$Subject==114]<-3
age.df$Site[age.df$Subject==115]<-3
age.df$Site[age.df$Subject==116]<-3
age.df$Site[age.df$Subject==117]<-2
age.df$Site[age.df$Subject==118]<-3
age.df$Site[age.df$Subject==119]<-3
age.df$Site[age.df$Subject==120]<-2
age.df$Site[age.df$Subject==121]<-3
age.df$Site[age.df$Subject==122]<-3
age.df$Site[age.df$Subject==123]<-3
age.df$Site[age.df$Subject==124]<-2
age.df$Site[age.df$Subject==125]<-3
age.df$Site[age.df$Subject==126]<-2
head(age.df)

# --- Introduce FD ---
# FD=0.5, n=157
age.df$FD[age.df$Subject==1]<-0.035203982; age.df$FD[age.df$Subject==2]<--0.023320368; age.df$FD[age.df$Subject==3]<-0.029083239; age.df$FD[age.df$Subject==4]<-0.025834228; age.df$FD[age.df$Subject==5]<-0.07425463; age.df$FD[age.df$Subject==6]<-0.037912101; age.df$FD[age.df$Subject==7]<--0.026328525; age.df$FD[age.df$Subject==8]<-0.011451167; age.df$FD[age.df$Subject==9]<--0.085019788; age.df$FD[age.df$Subject==10]<-0.015706124; age.df$FD[age.df$Subject==11]<-0.025607958; age.df$FD[age.df$Subject==12]<--0.031781108; age.df$FD[age.df$Subject==13]<--0.008873112; age.df$FD[age.df$Subject==14]<--0.036115015; age.df$FD[age.df$Subject==15]<-0.057278231; age.df$FD[age.df$Subject==16]<-0.026033693; age.df$FD[age.df$Subject==17]<-0.010224151; age.df$FD[age.df$Subject==18]<-0.006496922; age.df$FD[age.df$Subject==19]<--0.015100493; age.df$FD[age.df$Subject==20]<-0.015192664; age.df$FD[age.df$Subject==21]<--0.00627111; age.df$FD[age.df$Subject==22]<--0.010614656; age.df$FD[age.df$Subject==23]<--0.003953619; age.df$FD[age.df$Subject==24]<--0.046057518; age.df$FD[age.df$Subject==25]<--0.041411181; age.df$FD[age.df$Subject==26]<--0.006817713; age.df$FD[age.df$Subject==27]<-0.008047506; age.df$FD[age.df$Subject==28]<-0.105878389; age.df$FD[age.df$Subject==29]<-0.086143488; age.df$FD[age.df$Subject==30]<--0.001832104; age.df$FD[age.df$Subject==31]<-0.045680972; age.df$FD[age.df$Subject==32]<--0.012493203; age.df$FD[age.df$Subject==33]<--0.021718797; age.df$FD[age.df$Subject==34]<-0.01781525; age.df$FD[age.df$Subject==35]<--0.006256835; age.df$FD[age.df$Subject==36]<-0.041067195; age.df$FD[age.df$Subject==37]<--0.007462123; age.df$FD[age.df$Subject==38]<-0.006409591; age.df$FD[age.df$Subject==39]<-0.095652116; age.df$FD[age.df$Subject==40]<--0.003794544; age.df$FD[age.df$Subject==41]<-0.018634487; age.df$FD[age.df$Subject==42]<--0.038107811; age.df$FD[age.df$Subject==43]<-0.041769886; age.df$FD[age.df$Subject==44]<--0.091481438; age.df$FD[age.df$Subject==45]<-0.026669023; age.df$FD[age.df$Subject==46]<--0.006825105; age.df$FD[age.df$Subject==47]<-0.046776308; age.df$FD[age.df$Subject==48]<--0.043360796; age.df$FD[age.df$Subject==49]<-0.035513651; age.df$FD[age.df$Subject==50]<--0.060108294; age.df$FD[age.df$Subject==51]<-0.019689394; age.df$FD[age.df$Subject==52]<--0.020245777; age.df$FD[age.df$Subject==53]<-0.001452747; age.df$FD[age.df$Subject==54]<--0.057277011; age.df$FD[age.df$Subject==55]<--0.0383014; age.df$FD[age.df$Subject==56]<--0.03681932; age.df$FD[age.df$Subject==57]<-0.00374794; age.df$FD[age.df$Subject==58]<--0.057193858; age.df$FD[age.df$Subject==59]<-0.082821299; age.df$FD[age.df$Subject==60]<--0.014216898; age.df$FD[age.df$Subject==61]<--0.016960653; age.df$FD[age.df$Subject==62]<-0.042158233; age.df$FD[age.df$Subject==63]<-0.040223802; age.df$FD[age.df$Subject==64]<-0.004723282; age.df$FD[age.df$Subject==65]<-0.101771857; age.df$FD[age.df$Subject==66]<--0.033231159; age.df$FD[age.df$Subject==67]<-0.007940574; age.df$FD[age.df$Subject==68]<-0.037988622; age.df$FD[age.df$Subject==69]<-0.005444987; age.df$FD[age.df$Subject==70]<-0.010601611; age.df$FD[age.df$Subject==71]<-0.037006644; age.df$FD[age.df$Subject==72]<--0.00190648; age.df$FD[age.df$Subject==73]<-0.078737385; age.df$FD[age.df$Subject==74]<-0.007435378; age.df$FD[age.df$Subject==75]<-0.037113681; age.df$FD[age.df$Subject==76]<-0.01583595; age.df$FD[age.df$Subject==77]<-0.055358835; age.df$FD[age.df$Subject==78]<-0.005655843; age.df$FD[age.df$Subject==79]<--0.004536319; age.df$FD[age.df$Subject==80]<--0.049869207; age.df$FD[age.df$Subject==81]<--0.02578745; age.df$FD[age.df$Subject==82]<--0.014096445; age.df$FD[age.df$Subject==83]<--0.01154399; age.df$FD[age.df$Subject==84]<-0.008282809; age.df$FD[age.df$Subject==85]<-0.042345929; age.df$FD[age.df$Subject==86]<-0.013281816; age.df$FD[age.df$Subject==87]<--0.003902234; age.df$FD[age.df$Subject==88]<-0.007657435; age.df$FD[age.df$Subject==89]<-0.001316543; age.df$FD[age.df$Subject==90]<-0.002403014; age.df$FD[age.df$Subject==91]<-0.025572579; age.df$FD[age.df$Subject==92]<-0.003336785; age.df$FD[age.df$Subject==93]<--0.045277257; age.df$FD[age.df$Subject==94]<-0.042957573; age.df$FD[age.df$Subject==95]<--0.029159457; age.df$FD[age.df$Subject==96]<--0.003691584; age.df$FD[age.df$Subject==97]<--0.037127004; age.df$FD[age.df$Subject==98]<--0.006570322; age.df$FD[age.df$Subject==99]<-0.004008073; age.df$FD[age.df$Subject==100]<--0.012615428; age.df$FD[age.df$Subject==101]<-0.018194513; age.df$FD[age.df$Subject==102]<--0.057114555; age.df$FD[age.df$Subject==103]<--0.02548156; age.df$FD[age.df$Subject==104]<--0.028739874; age.df$FD[age.df$Subject==105]<-0.083661965; age.df$FD[age.df$Subject==106]<--0.008482754; age.df$FD[age.df$Subject==107]<--0.010890766; age.df$FD[age.df$Subject==108]<-0.048498031; age.df$FD[age.df$Subject==109]<-0.062857356; age.df$FD[age.df$Subject==110]<-0.030427878; age.df$FD[age.df$Subject==111]<-0.009982066; age.df$FD[age.df$Subject==112]<--0.064923712; age.df$FD[age.df$Subject==113]<-0.016796556; age.df$FD[age.df$Subject==114]<-0.054387498; age.df$FD[age.df$Subject==115]<-0.028344206; age.df$FD[age.df$Subject==116]<--0.059989462; age.df$FD[age.df$Subject==117]<--0.003467177; age.df$FD[age.df$Subject==118]<--0.007069294; age.df$FD[age.df$Subject==119]<-0.012450655; age.df$FD[age.df$Subject==120]<--0.002216944; age.df$FD[age.df$Subject==121]<--0.02328502; age.df$FD[age.df$Subject==122]<--0.01824636; age.df$FD[age.df$Subject==123]<--0.0245253; age.df$FD[age.df$Subject==124]<--0.039364685; age.df$FD[age.df$Subject==125]<--0.01284374; age.df$FD[age.df$Subject==126]<-0.047454483; age.df$FD[age.df$Subject==127]<-0.023408511; age.df$FD[age.df$Subject==128]<-0.008167258; age.df$FD[age.df$Subject==129]<-0.000550267; age.df$FD[age.df$Subject==130]<--0.044523599; age.df$FD[age.df$Subject==131]<-0.001623996; age.df$FD[age.df$Subject==132]<-0.055012895; age.df$FD[age.df$Subject==133]<-0.003992002; age.df$FD[age.df$Subject==134]<-0.021523407; age.df$FD[age.df$Subject==135]<--0.01021114; age.df$FD[age.df$Subject==136]<-0.071589852; age.df$FD[age.df$Subject==137]<--0.009851689; age.df$FD[age.df$Subject==138]<-0.038253017; age.df$FD[age.df$Subject==139]<--0.052150825; age.df$FD[age.df$Subject==140]<-0.004216025; age.df$FD[age.df$Subject==141]<--0.01898908; age.df$FD[age.df$Subject==142]<-0.012351659; age.df$FD[age.df$Subject==143]<-0.005761356; age.df$FD[age.df$Subject==144]<-0.008088157; age.df$FD[age.df$Subject==145]<-0.020852561; age.df$FD[age.df$Subject==146]<-0.071552109; age.df$FD[age.df$Subject==147]<-0.009156244; age.df$FD[age.df$Subject==148]<--0.060727896; age.df$FD[age.df$Subject==149]<-0.112730488; age.df$FD[age.df$Subject==150]<-0.061449015; age.df$FD[age.df$Subject==151]<-0.002357423; age.df$FD[age.df$Subject==152]<-0.060660872; age.df$FD[age.df$Subject==153]<-0.046885452; age.df$FD[age.df$Subject==154]<-0.013055237; age.df$FD[age.df$Subject==155]<-0.057618369; age.df$FD[age.df$Subject==156]<-0.032095146; age.df$FD[age.df$Subject==157]<-0.021039768

# FD=0.20, n=126
age.df$FD[age.df$Subject==1]<--0.015875203
age.df$FD[age.df$Subject==2]<-0.013836127
age.df$FD[age.df$Subject==3]<--0.009362873
age.df$FD[age.df$Subject==4]<-0.015314511
age.df$FD[age.df$Subject==5]<--0.006322066
age.df$FD[age.df$Subject==6]<-0.014720744
age.df$FD[age.df$Subject==7]<--0.011143561
age.df$FD[age.df$Subject==8]<--0.003773184
age.df$FD[age.df$Subject==9]<--0.009448699
age.df$FD[age.df$Subject==10]<-0.023011159
age.df$FD[age.df$Subject==11]<-0.004700283
age.df$FD[age.df$Subject==12]<--0.003256878
age.df$FD[age.df$Subject==13]<--0.004031669
age.df$FD[age.df$Subject==14]<--0.007369357
age.df$FD[age.df$Subject==15]<--0.002149122
age.df$FD[age.df$Subject==16]<--0.002853112
age.df$FD[age.df$Subject==17]<-0.017567287
age.df$FD[age.df$Subject==18]<-0.031457365
age.df$FD[age.df$Subject==19]<-0.004471146
age.df$FD[age.df$Subject==20]<-0.02954948
age.df$FD[age.df$Subject==21]<--0.011043358
age.df$FD[age.df$Subject==22]<--0.012223313
age.df$FD[age.df$Subject==23]<-0.002067659
age.df$FD[age.df$Subject==24]<-0.000930673
age.df$FD[age.df$Subject==25]<--0.015562968
age.df$FD[age.df$Subject==26]<-0.000678148
age.df$FD[age.df$Subject==27]<-0.026766412
age.df$FD[age.df$Subject==28]<--0.004901488
age.df$FD[age.df$Subject==29]<--0.016188169
age.df$FD[age.df$Subject==30]<--0.022409817
age.df$FD[age.df$Subject==31]<-0.01303111
age.df$FD[age.df$Subject==32]<--0.018841815
age.df$FD[age.df$Subject==33]<-0.001062129
age.df$FD[age.df$Subject==34]<--0.01729943
age.df$FD[age.df$Subject==35]<-0.020806905
age.df$FD[age.df$Subject==36]<--0.003054503
age.df$FD[age.df$Subject==37]<--0.001510072
age.df$FD[age.df$Subject==38]<--0.019694226
age.df$FD[age.df$Subject==39]<--0.008482778
age.df$FD[age.df$Subject==40]<--0.012096755
age.df$FD[age.df$Subject==41]<--0.017935654
age.df$FD[age.df$Subject==42]<--0.003045643
age.df$FD[age.df$Subject==43]<--0.001960822
age.df$FD[age.df$Subject==44]<-0.005889975
age.df$FD[age.df$Subject==45]<--0.00126793
age.df$FD[age.df$Subject==46]<-0.043368903
age.df$FD[age.df$Subject==47]<--0.004248957
age.df$FD[age.df$Subject==48]<-0.005030048
age.df$FD[age.df$Subject==49]<-0.015740559
age.df$FD[age.df$Subject==50]<-0.003727431
age.df$FD[age.df$Subject==51]<-0.003392275
age.df$FD[age.df$Subject==52]<-0.005954447
age.df$FD[age.df$Subject==53]<--0.011338547
age.df$FD[age.df$Subject==54]<-0.028155404
age.df$FD[age.df$Subject==55]<-0.003288385
age.df$FD[age.df$Subject==56]<-0.032708807
age.df$FD[age.df$Subject==57]<-0.000969665
age.df$FD[age.df$Subject==58]<-0.002398914
age.df$FD[age.df$Subject==59]<--0.004806209
age.df$FD[age.df$Subject==60]<--0.021533693
age.df$FD[age.df$Subject==61]<--0.009677849
age.df$FD[age.df$Subject==62]<--0.003010873
age.df$FD[age.df$Subject==63]<--0.009972977
age.df$FD[age.df$Subject==64]<-0.009380771
age.df$FD[age.df$Subject==65]<--0.007330899
age.df$FD[age.df$Subject==66]<-0.009401109
age.df$FD[age.df$Subject==67]<--0.011590965
age.df$FD[age.df$Subject==68]<-0.006368505
age.df$FD[age.df$Subject==69]<-0.0018195
age.df$FD[age.df$Subject==70]<-0.009351538
age.df$FD[age.df$Subject==71]<-0.005750093
age.df$FD[age.df$Subject==72]<-0.019428732
age.df$FD[age.df$Subject==73]<--0.020136579
age.df$FD[age.df$Subject==74]<-0.033094501
age.df$FD[age.df$Subject==75]<--0.004177816
age.df$FD[age.df$Subject==76]<--0.022653594
age.df$FD[age.df$Subject==77]<--0.00367722
age.df$FD[age.df$Subject==78]<-0.001831443
age.df$FD[age.df$Subject==79]<--0.008904808
age.df$FD[age.df$Subject==80]<-0.011419099
age.df$FD[age.df$Subject==81]<--0.011976906
age.df$FD[age.df$Subject==82]<--0.008056103
age.df$FD[age.df$Subject==83]<--0.00689201
age.df$FD[age.df$Subject==84]<--0.005528724
age.df$FD[age.df$Subject==85]<-0.009401553
age.df$FD[age.df$Subject==86]<-0.012683819
age.df$FD[age.df$Subject==87]<-0.01047284
age.df$FD[age.df$Subject==88]<--0.004670964
age.df$FD[age.df$Subject==89]<-0.003067153
age.df$FD[age.df$Subject==90]<-0.02251846
age.df$FD[age.df$Subject==91]<--0.022973149
age.df$FD[age.df$Subject==92]<-0.008189596
age.df$FD[age.df$Subject==93]<--0.001494738
age.df$FD[age.df$Subject==94]<-0.004150583
age.df$FD[age.df$Subject==95]<--0.008070588
age.df$FD[age.df$Subject==96]<--0.019998207
age.df$FD[age.df$Subject==97]<--0.002565868
age.df$FD[age.df$Subject==98]<--0.00856505
age.df$FD[age.df$Subject==99]<--0.008891475
age.df$FD[age.df$Subject==100]<-0.00539295
age.df$FD[age.df$Subject==101]<-0.009677667
age.df$FD[age.df$Subject==102]<-0.001244862
age.df$FD[age.df$Subject==103]<--0.00097968
age.df$FD[age.df$Subject==104]<-0.011319999
age.df$FD[age.df$Subject==105]<-0.007413809
age.df$FD[age.df$Subject==106]<-0.007983927
age.df$FD[age.df$Subject==107]<-0.001395682
age.df$FD[age.df$Subject==108]<--0.001221921
age.df$FD[age.df$Subject==109]<-0.020645194
age.df$FD[age.df$Subject==110]<--0.015140739
age.df$FD[age.df$Subject==111]<--0.014598021
age.df$FD[age.df$Subject==112]<--0.002289196
age.df$FD[age.df$Subject==113]<-0.006453667
age.df$FD[age.df$Subject==114]<-0.005572241
age.df$FD[age.df$Subject==115]<-0.006671371
age.df$FD[age.df$Subject==116]<-0.001963295
age.df$FD[age.df$Subject==117]<-0.017994747
age.df$FD[age.df$Subject==118]<-0.003888957
age.df$FD[age.df$Subject==119]<--0.004310237
age.df$FD[age.df$Subject==120]<-0.024806996
age.df$FD[age.df$Subject==121]<-0.011081206
age.df$FD[age.df$Subject==122]<-0.014142279
age.df$FD[age.df$Subject==123]<--0.002817368
age.df$FD[age.df$Subject==124]<-0.010225198
age.df$FD[age.df$Subject==125]<-0.014816459
age.df$FD[age.df$Subject==126]<--0.003126089
head(age.df)
tail(age.df)
                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                             
# --- Introduce dvarsme ---
# FD=0.5, n=157
age.df$dvarsme[age.df$Subject==1]<--0.019838483; age.df$dvarsme[age.df$Subject==2]<--0.000292302; age.df$dvarsme[age.df$Subject==3]<--0.001289513; age.df$dvarsme[age.df$Subject==4]<--0.00548203; age.df$dvarsme[age.df$Subject==5]<--0.027231202; age.df$dvarsme[age.df$Subject==6]<--0.007446; age.df$dvarsme[age.df$Subject==7]<-0.05424221; age.df$dvarsme[age.df$Subject==8]<-0.000877034; age.df$dvarsme[age.df$Subject==9]<-0.102664707; age.df$dvarsme[age.df$Subject==10]<--0.031626852; age.df$dvarsme[age.df$Subject==11]<-0.009983635; age.df$dvarsme[age.df$Subject==12]<--0.015228855; age.df$dvarsme[age.df$Subject==13]<--0.010503362; age.df$dvarsme[age.df$Subject==14]<-0.004125671; age.df$dvarsme[age.df$Subject==15]<--0.057603516; age.df$dvarsme[age.df$Subject==16]<--0.0045503; age.df$dvarsme[age.df$Subject==17]<-0.002198642; age.df$dvarsme[age.df$Subject==18]<--0.006628284; age.df$dvarsme[age.df$Subject==19]<-0.00616592; age.df$dvarsme[age.df$Subject==20]<--0.028983162; age.df$dvarsme[age.df$Subject==21]<-0.006664401; age.df$dvarsme[age.df$Subject==22]<-0.00924067; age.df$dvarsme[age.df$Subject==23]<--0.000691588; age.df$dvarsme[age.df$Subject==24]<--0.005316318; age.df$dvarsme[age.df$Subject==25]<--0.005236602; age.df$dvarsme[age.df$Subject==26]<--0.010105173; age.df$dvarsme[age.df$Subject==27]<-0.002161165; age.df$dvarsme[age.df$Subject==28]<--0.002334222; age.df$dvarsme[age.df$Subject==29]<--0.049544623; age.df$dvarsme[age.df$Subject==30]<-0.000679437; age.df$dvarsme[age.df$Subject==31]<-0.004252677; age.df$dvarsme[age.df$Subject==32]<-0.020020929; age.df$dvarsme[age.df$Subject==33]<--0.00902221; age.df$dvarsme[age.df$Subject==34]<--0.004145443; age.df$dvarsme[age.df$Subject==35]<--0.002209634; age.df$dvarsme[age.df$Subject==36]<--0.018028267; age.df$dvarsme[age.df$Subject==37]<-0.017609298; age.df$dvarsme[age.df$Subject==38]<-0.010974088; age.df$dvarsme[age.df$Subject==39]<-0.002690872; age.df$dvarsme[age.df$Subject==40]<--0.006044491; age.df$dvarsme[age.df$Subject==41]<--0.003118513; age.df$dvarsme[age.df$Subject==42]<--0.004425286; age.df$dvarsme[age.df$Subject==43]<--0.006550816; age.df$dvarsme[age.df$Subject==44]<--0.000699838; age.df$dvarsme[age.df$Subject==45]<--0.024011425; age.df$dvarsme[age.df$Subject==46]<-0.017446623; age.df$dvarsme[age.df$Subject==47]<--0.008783001; age.df$dvarsme[age.df$Subject==48]<--0.013758289; age.df$dvarsme[age.df$Subject==49]<-0.001909828; age.df$dvarsme[age.df$Subject==50]<--0.005593905; age.df$dvarsme[age.df$Subject==51]<--0.011439146; age.df$dvarsme[age.df$Subject==52]<--0.002357202; age.df$dvarsme[age.df$Subject==53]<-0.009365022; age.df$dvarsme[age.df$Subject==54]<-0.00577736; age.df$dvarsme[age.df$Subject==55]<--0.005980382; age.df$dvarsme[age.df$Subject==56]<-0.101383583; age.df$dvarsme[age.df$Subject==57]<-0.005132786; age.df$dvarsme[age.df$Subject==58]<--0.012043083; age.df$dvarsme[age.df$Subject==59]<--0.017816499; age.df$dvarsme[age.df$Subject==60]<--0.006430546; age.df$dvarsme[age.df$Subject==61]<--0.003954887; age.df$dvarsme[age.df$Subject==62]<--0.012466057; age.df$dvarsme[age.df$Subject==63]<-0.002852897; age.df$dvarsme[age.df$Subject==64]<--0.005727212; age.df$dvarsme[age.df$Subject==65]<-0.006211012; age.df$dvarsme[age.df$Subject==66]<--0.000637399; age.df$dvarsme[age.df$Subject==67]<--0.006623985; age.df$dvarsme[age.df$Subject==68]<--0.002631512; age.df$dvarsme[age.df$Subject==69]<-0.001848658; age.df$dvarsme[age.df$Subject==70]<--0.005791949; age.df$dvarsme[age.df$Subject==71]<--0.005716467; age.df$dvarsme[age.df$Subject==72]<-0.013771588; age.df$dvarsme[age.df$Subject==73]<-0.003404574; age.df$dvarsme[age.df$Subject==74]<--0.001297271; age.df$dvarsme[age.df$Subject==75]<--0.014009716; age.df$dvarsme[age.df$Subject==76]<--0.010407638; age.df$dvarsme[age.df$Subject==77]<--0.079457692; age.df$dvarsme[age.df$Subject==78]<-0.001042103; age.df$dvarsme[age.df$Subject==79]<-0.005072976; age.df$dvarsme[age.df$Subject==80]<--0.007222947; age.df$dvarsme[age.df$Subject==81]<--0.003286387; age.df$dvarsme[age.df$Subject==82]<-0.008588536; age.df$dvarsme[age.df$Subject==83]<-0.002658608; age.df$dvarsme[age.df$Subject==84]<--0.002385286; age.df$dvarsme[age.df$Subject==85]<--0.010663912; age.df$dvarsme[age.df$Subject==86]<-0.012582164; age.df$dvarsme[age.df$Subject==87]<-0.005482157; age.df$dvarsme[age.df$Subject==88]<-0.009670085; age.df$dvarsme[age.df$Subject==89]<--0.008944188; age.df$dvarsme[age.df$Subject==90]<-9.9785E-05; age.df$dvarsme[age.df$Subject==91]<--0.00138011; age.df$dvarsme[age.df$Subject==92]<--0.03027942; age.df$dvarsme[age.df$Subject==93]<--0.012512599; age.df$dvarsme[age.df$Subject==94]<--0.005090039; age.df$dvarsme[age.df$Subject==95]<--0.013402221; age.df$dvarsme[age.df$Subject==96]<-0.012387104; age.df$dvarsme[age.df$Subject==97]<--0.010605973; age.df$dvarsme[age.df$Subject==98]<--0.006666233; age.df$dvarsme[age.df$Subject==99]<--0.023686312; age.df$dvarsme[age.df$Subject==100]<--0.001221136; age.df$dvarsme[age.df$Subject==101]<--0.01307138; age.df$dvarsme[age.df$Subject==102]<-0.021237079; age.df$dvarsme[age.df$Subject==103]<-0.037901341; age.df$dvarsme[age.df$Subject==104]<--0.012501691; age.df$dvarsme[age.df$Subject==105]<--0.036781848; age.df$dvarsme[age.df$Subject==106]<--0.005051468; age.df$dvarsme[age.df$Subject==107]<--0.001926427; age.df$dvarsme[age.df$Subject==108]<--0.021691129; age.df$dvarsme[age.df$Subject==109]<--0.000131024; age.df$dvarsme[age.df$Subject==110]<--0.062689895; age.df$dvarsme[age.df$Subject==111]<--0.018978009; age.df$dvarsme[age.df$Subject==112]<-0.009245963; age.df$dvarsme[age.df$Subject==113]<-0.027977164; age.df$dvarsme[age.df$Subject==114]<--0.012651702; age.df$dvarsme[age.df$Subject==115]<-0.108392493; age.df$dvarsme[age.df$Subject==116]<--0.008373533; age.df$dvarsme[age.df$Subject==117]<--0.005453236; age.df$dvarsme[age.df$Subject==118]<--0.005058414; age.df$dvarsme[age.df$Subject==119]<-0.015612225; age.df$dvarsme[age.df$Subject==120]<-0.006286639; age.df$dvarsme[age.df$Subject==121]<--0.007541613; age.df$dvarsme[age.df$Subject==122]<-0.007543503; age.df$dvarsme[age.df$Subject==123]<-0.007422004; age.df$dvarsme[age.df$Subject==124]<-0.06756112; age.df$dvarsme[age.df$Subject==125]<--0.015608717; age.df$dvarsme[age.df$Subject==126]<--0.045833931; age.df$dvarsme[age.df$Subject==127]<-0.047006584; age.df$dvarsme[age.df$Subject==128]<--0.006259086; age.df$dvarsme[age.df$Subject==129]<--0.012528633; age.df$dvarsme[age.df$Subject==130]<--0.00147046; age.df$dvarsme[age.df$Subject==131]<--0.008648636; age.df$dvarsme[age.df$Subject==132]<-0.002861303; age.df$dvarsme[age.df$Subject==133]<--0.004414886; age.df$dvarsme[age.df$Subject==134]<-0.006927033; age.df$dvarsme[age.df$Subject==135]<--0.016511635; age.df$dvarsme[age.df$Subject==136]<--0.014731283; age.df$dvarsme[age.df$Subject==137]<--0.003527099; age.df$dvarsme[age.df$Subject==138]<-0.003734949; age.df$dvarsme[age.df$Subject==139]<--0.007021303; age.df$dvarsme[age.df$Subject==140]<--0.002091623; age.df$dvarsme[age.df$Subject==141]<-0.001447007; age.df$dvarsme[age.df$Subject==142]<--0.000959206; age.df$dvarsme[age.df$Subject==143]<-0.000489971; age.df$dvarsme[age.df$Subject==144]<--0.001142506; age.df$dvarsme[age.df$Subject==145]<--0.010428344; age.df$dvarsme[age.df$Subject==146]<--0.017234257; age.df$dvarsme[age.df$Subject==147]<-0.006068826; age.df$dvarsme[age.df$Subject==148]<-0.007280671; age.df$dvarsme[age.df$Subject==149]<--0.18977649; age.df$dvarsme[age.df$Subject==150]<--0.010040795; age.df$dvarsme[age.df$Subject==151]<-5.5423E-05; age.df$dvarsme[age.df$Subject==152]<--0.023761382; age.df$dvarsme[age.df$Subject==153]<--0.005180721; age.df$dvarsme[age.df$Subject==154]<-0.006158004; age.df$dvarsme[age.df$Subject==155]<--0.02944387; age.df$dvarsme[age.df$Subject==156]<-0.007930282; age.df$dvarsme[age.df$Subject==157]<-0.013426204

# FD=0.20, n=126
age.df$dvarsme[age.df$Subject==1]<-0.000316525
age.df$dvarsme[age.df$Subject==2]<--0.01070477
age.df$dvarsme[age.df$Subject==3]<--0.009736676
age.df$dvarsme[age.df$Subject==4]<--0.019909577
age.df$dvarsme[age.df$Subject==5]<--0.041122059
age.df$dvarsme[age.df$Subject==6]<-0.011748028
age.df$dvarsme[age.df$Subject==7]<-0.002206999
age.df$dvarsme[age.df$Subject==8]<-0.001483928
age.df$dvarsme[age.df$Subject==9]<-0.008275132
age.df$dvarsme[age.df$Subject==10]<--0.004076373
age.df$dvarsme[age.df$Subject==11]<--0.002465084
age.df$dvarsme[age.df$Subject==12]<-0.012885934
age.df$dvarsme[age.df$Subject==13]<--0.043932558
age.df$dvarsme[age.df$Subject==14]<--0.002834167
age.df$dvarsme[age.df$Subject==15]<--0.00511785
age.df$dvarsme[age.df$Subject==16]<-0.005187277
age.df$dvarsme[age.df$Subject==17]<-0.000257749
age.df$dvarsme[age.df$Subject==18]<--0.028535725
age.df$dvarsme[age.df$Subject==19]<-0.002072269
age.df$dvarsme[age.df$Subject==20]<--0.00843488
age.df$dvarsme[age.df$Subject==21]<-2.0292E-05
age.df$dvarsme[age.df$Subject==22]<-0.000117766
age.df$dvarsme[age.df$Subject==23]<--0.016281585
age.df$dvarsme[age.df$Subject==24]<-0.003299351
age.df$dvarsme[age.df$Subject==25]<-0.006581705
age.df$dvarsme[age.df$Subject==26]<--0.002895851
age.df$dvarsme[age.df$Subject==27]<--0.052511731
age.df$dvarsme[age.df$Subject==28]<-0.001664672
age.df$dvarsme[age.df$Subject==29]<--0.015581986
age.df$dvarsme[age.df$Subject==30]<--0.000460953
age.df$dvarsme[age.df$Subject==31]<--0.058312465
age.df$dvarsme[age.df$Subject==32]<-0.012336128
age.df$dvarsme[age.df$Subject==33]<--0.013054368
age.df$dvarsme[age.df$Subject==34]<-0.014972601
age.df$dvarsme[age.df$Subject==35]<--0.01280586
age.df$dvarsme[age.df$Subject==36]<--0.003521875
age.df$dvarsme[age.df$Subject==37]<-0.021074172
age.df$dvarsme[age.df$Subject==38]<-0.035757956
age.df$dvarsme[age.df$Subject==39]<--0.004731454
age.df$dvarsme[age.df$Subject==40]<-0.002242924
age.df$dvarsme[age.df$Subject==41]<-0.014988537
age.df$dvarsme[age.df$Subject==42]<-0.000423794
age.df$dvarsme[age.df$Subject==43]<-0.002092079
age.df$dvarsme[age.df$Subject==44]<-0.008804375
age.df$dvarsme[age.df$Subject==45]<--0.007363166
age.df$dvarsme[age.df$Subject==46]<--0.018321083
age.df$dvarsme[age.df$Subject==47]<-0.027016983
age.df$dvarsme[age.df$Subject==48]<--0.01155439
age.df$dvarsme[age.df$Subject==49]<--0.01920793
age.df$dvarsme[age.df$Subject==50]<--0.00247107
age.df$dvarsme[age.df$Subject==51]<--0.000239577
age.df$dvarsme[age.df$Subject==52]<--0.007465243
age.df$dvarsme[age.df$Subject==53]<--0.006609227
age.df$dvarsme[age.df$Subject==54]<--0.006709571
age.df$dvarsme[age.df$Subject==55]<--0.004425815
age.df$dvarsme[age.df$Subject==56]<--0.01672236
age.df$dvarsme[age.df$Subject==57]<--0.025385283
age.df$dvarsme[age.df$Subject==58]<--9.3027E-05
age.df$dvarsme[age.df$Subject==59]<-0.003998192
age.df$dvarsme[age.df$Subject==60]<-0.008909526
age.df$dvarsme[age.df$Subject==61]<-0.007061795
age.df$dvarsme[age.df$Subject==62]<-0.004433225
age.df$dvarsme[age.df$Subject==63]<--0.000193923
age.df$dvarsme[age.df$Subject==64]<--0.001765562
age.df$dvarsme[age.df$Subject==65]<--0.018459907
age.df$dvarsme[age.df$Subject==66]<-0.00895276
age.df$dvarsme[age.df$Subject==67]<--0.000209352
age.df$dvarsme[age.df$Subject==68]<--0.002824796
age.df$dvarsme[age.df$Subject==69]<--0.00871223
age.df$dvarsme[age.df$Subject==70]<-0.006358743
age.df$dvarsme[age.df$Subject==71]<--0.010335358
age.df$dvarsme[age.df$Subject==72]<--0.019007688
age.df$dvarsme[age.df$Subject==73]<-0.00924201
age.df$dvarsme[age.df$Subject==74]<--0.01128879
age.df$dvarsme[age.df$Subject==75]<-0.012653314
age.df$dvarsme[age.df$Subject==76]<--0.00755873
age.df$dvarsme[age.df$Subject==77]<--0.002779033
age.df$dvarsme[age.df$Subject==78]<--0.022457532
age.df$dvarsme[age.df$Subject==79]<--0.000404997
age.df$dvarsme[age.df$Subject==80]<--0.009502249
age.df$dvarsme[age.df$Subject==81]<-0.054065824
age.df$dvarsme[age.df$Subject==82]<-0.053635017
age.df$dvarsme[age.df$Subject==83]<-0.004744149
age.df$dvarsme[age.df$Subject==84]<--0.003921745
age.df$dvarsme[age.df$Subject==85]<-0.003478727
age.df$dvarsme[age.df$Subject==86]<--0.039518963
age.df$dvarsme[age.df$Subject==87]<--0.020012106
age.df$dvarsme[age.df$Subject==88]<--0.016204859
age.df$dvarsme[age.df$Subject==89]<-0.002510187
age.df$dvarsme[age.df$Subject==90]<--0.016557771
age.df$dvarsme[age.df$Subject==91]<-0.00599941
age.df$dvarsme[age.df$Subject==92]<-0.006380861
age.df$dvarsme[age.df$Subject==93]<--0.002994566
age.df$dvarsme[age.df$Subject==94]<-0.004281278
age.df$dvarsme[age.df$Subject==95]<--0.007501556
age.df$dvarsme[age.df$Subject==96]<--0.004725816
age.df$dvarsme[age.df$Subject==97]<-0.008768249
age.df$dvarsme[age.df$Subject==98]<-0.012826596
age.df$dvarsme[age.df$Subject==99]<--0.004255064
age.df$dvarsme[age.df$Subject==100]<--0.07005916
age.df$dvarsme[age.df$Subject==101]<--0.004230615
age.df$dvarsme[age.df$Subject==102]<--0.012164899
age.df$dvarsme[age.df$Subject==103]<--0.001833004
age.df$dvarsme[age.df$Subject==104]<--0.004024583
age.df$dvarsme[age.df$Subject==105]<--0.000496445
age.df$dvarsme[age.df$Subject==106]<--0.004025162
age.df$dvarsme[age.df$Subject==107]<--0.00713655
age.df$dvarsme[age.df$Subject==108]<--0.001754419
age.df$dvarsme[age.df$Subject==109]<--0.005274075
age.df$dvarsme[age.df$Subject==110]<-0.009399433
age.df$dvarsme[age.df$Subject==111]<--0.016353444
age.df$dvarsme[age.df$Subject==112]<-0.007958167
age.df$dvarsme[age.df$Subject==113]<--0.019931713
age.df$dvarsme[age.df$Subject==114]<-0.001884889
age.df$dvarsme[age.df$Subject==115]<--0.007402615
age.df$dvarsme[age.df$Subject==116]<--0.012313862
age.df$dvarsme[age.df$Subject==117]<--0.043478738
age.df$dvarsme[age.df$Subject==118]<-0.000744146
age.df$dvarsme[age.df$Subject==119]<-0.031660957
age.df$dvarsme[age.df$Subject==120]<--0.017958101
age.df$dvarsme[age.df$Subject==121]<-0.001806202
age.df$dvarsme[age.df$Subject==122]<--0.017735335
age.df$dvarsme[age.df$Subject==123]<--0.007248974
age.df$dvarsme[age.df$Subject==124]<--0.069791998
age.df$dvarsme[age.df$Subject==125]<--0.004143081
age.df$dvarsme[age.df$Subject==126]<--0.03062805

head(age.df)
tail(age.df)
write.csv(age.df, file = "fc_byAgeGroup_FD020_Mask020_n126_withNetworks_withCovariates.csv")
#write.csv(age.df, file = "fc_byAgeGroup_n157_withNetworks_FINAL_ageNumeric_withCovariates.csv")


#---------------------------------------------------------------
#------------- Plot Age times FC for LN/PMM --------------------
#---------------------------------------------------------------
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


#---------------------------------------------------------------
#- SCATTERPLOT with Mean FC for Language Network by Age Group --
#---------------------------------------------------------------
# ---- Plot Movie-Rest Difference
library(ggplot2)
library(ggridges)
theme_set(theme_ridges())
library(viridis)
library(dplyr)

setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL_ageNumeric.csv", header=TRUE)

head(FCmean.byAge)
FCmean.byAge$Age = as.factor(FCmean.byAge$Age)
FCmean.Difference = data.frame(Network = FCmean.byAge$Network, Subject = FCmean.byAge$Subject, FCDifference = FCmean.byAge$FCDifference, 
                               Age = FCmean.byAge$age.Numeric)
FCmean.Language = FCmean.Difference[ which(FCmean.Difference$Network=="Language"),]
head(FCmean.Language)

library(plotrix) #std.error(x,na.rm)

# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.Language, .(Network, Subject, Age), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

plot(mean.bySubj$Age, mean.bySubj$FCDifference)

scatterLang <- lm(MeanFC~Age,data=mean.bySubj) 
summary(scatterLang)

with(mean.bySubj, plot(Age, MeanFC))
abline(scatterLang)
dev.off()

scatter.smooth(x=mean.bySubj$Age, y=mean.bySubj$MeanFC, main="MeanFC ~ Age")  # scatterplot
cor(mean.bySubj$MeanFC, mean.bySubj$Age) 
#0.173231



#---------------------------------------------------------------
#------------------- Set diagonal to 1 -------------------------
#---------------------------------------------------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
pmask_mat <- read.csv("iter1__CVresults_pmat_term2___N125_80perc_all_CV-9e-07-LOOCV-157.csv", header=FALSE)
pmask_mat=as.matrix(pmask_mat, header=FALSE)
head(pmask_mat); class(pmask_mat)
diag(pmask_mat) <- 1 
write.table(pmask_mat, file = "iter1__CVresults_pmat_term2___N125_80perc_all_CV-9e-07-LOOCV-157_scalar.csv", row.names=FALSE, col.names=FALSE, sep=",")


#---------------------------------------------------------------
#------------------- Select specific rows from dataset ---------
#---------------------------------------------------------------
# This code select subject IDs used for training for each FD value
setwd("/Users/ss2569/Desktop/FD05")
subjects <- read.csv("rest1_movie1_selection_MatchedDemographics.csv", header=TRUE)
head(subjects) # 157
# FD=0.5, n=125 (80% of sample)
subset_sub <- subjects[c(156, 147, 25, 84, 139, 126, 128, 45, 150, 56, 155, 149, 22, 24, 113, 19, 146, 95, 36, 8, 77, 93, 101, 123, 141, 119, 70, 47, 57, 33, 152, 67, 111, 118, 50, 54, 71, 59, 2, 21, 131, 38, 122, 72, 29, 10, 41, 154, 76, 132, 13, 42, 1, 87, 157, 53, 64, 18, 83, 85, 61, 26, 75, 112, 9, 102, 105, 68, 92, 145, 151, 100, 43, 39, 60, 69, 4, 148, 7, 48, 115, 88, 44, 103, 97, 134, 144, 133, 52, 63, 96, 138, 34, 3, 65, 55, 106, 127, 74, 73, 121, 140, 107, 23, 78, 130, 46, 17, 109, 153, 14, 16, 94, 104, 40, 79, 37, 28, 12, 35, 116, 129, 110, 86, 108), ]
head(subset_sub)
write.table(subset_sub, file = "subjects_training_FD0.5.csv", row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/FD025")
subjects <- read.csv("rest1_movie1_selection_MatchedDemographics.csv", header=TRUE)
head(subjects)
nrow(subjects) # 141
# FD=0.25, n=112 (80% of sample)
subset_sub <- subjects[c(120, 52, 105, 79, 64, 11, 14, 66, 15, 125, 56, 90, 99, 133, 62, 65, 76, 118, 122, 59, 26, 5, 89, 38, 98, 72, 83, 135, 54, 114, 130, 109, 116, 127, 46, 39, 31, 37, 6, 95, 50, 13, 121, 25, 75, 77, 58, 73, 93, 104, 43, 57, 61, 117, 139, 28, 137, 27, 101, 42, 131, 81, 22, 106, 49, 87, 84, 29, 47, 30, 69, 45, 97, 111, 17, 44, 55, 141, 136, 108, 12, 140, 8, 92, 71, 53, 4, 19, 88, 10, 112, 113, 40, 51, 9, 67, 23, 32, 132, 96, 78, 134, 126, 100, 86, 107, 7, 80, 48, 94, 21, 63), ]
head(subset_sub)
write.table(subset_sub, file = "subjects_training_FD0.25.csv", row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/FD022")
subjects <- read.csv("rest1_movie1_selection_MatchedDemographics.csv", header=TRUE)
head(subjects)
nrow(subjects)  # 133
# FD=0.22, n=106 (80% of sample)
subset_sub <- subjects[c(104, 131, 88, 114, 16, 75, 84, 55, 111, 5, 127, 86, 54, 35, 19, 61, 125, 129, 53, 50, 113, 46, 76, 79, 89, 52, 91, 49, 45, 122, 6, 37, 62, 9, 20, 29, 63, 26, 47, 4, 65, 22, 133, 83, 7, 115, 56, 39, 120, 77, 87, 1, 48, 24, 103, 117, 13, 99, 58, 18, 78, 92, 43, 116, 72, 28, 90, 95, 68, 106, 41, 36, 123, 105, 70, 27, 81, 69, 74, 59, 126, 108, 64, 73, 102, 2, 57, 93, 80, 32, 31, 94, 119, 15, 128, 12, 17, 98, 118, 40, 130, 14, 42, 60, 3, 30), ]
head(subset_sub)
write.table(subset_sub, file = "subjects_training_FD0.22.csv", row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/FD020")
subjects <- read.csv("rest1_movie1_selection_MatchedDemographics.csv", header=TRUE)
head(subjects)
nrow(subjects)  # 126
# FD=0.20, n=100 (80% of sample)
subset_sub <- subjects[c(12, 50, 21, 90, 107, 116, 81, 71, 76, 18, 36, 73, 100, 48, 85, 89, 68, 31, 64, 54, 66, 59, 15, 114, 6, 98, 8, 55, 121, 3, 95, 69, 13, 30, 37, 9, 72, 109, 92, 29, 7, 65, 38, 126, 125, 34, 99, 105, 122, 101, 33, 57, 75, 46, 14, 35, 19, 83, 108, 80, 123, 23, 43, 74, 17, 5, 79, 86, 91, 84, 22, 67, 2, 25, 96, 124, 51, 10, 93, 20, 103, 56, 11, 16, 52, 113, 41, 119, 26, 118, 112, 45, 110, 94, 60, 24, 78, 104, 58, 82), ]
head(subset_sub)
nrow(subset_sub)
write.table(subset_sub, file = "subjects_training_FD0.20.csv", row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/FD018")
subjects <- read.csv("rest1_movie1_selection_MatchedDemographics.csv", header=TRUE)
head(subjects)
nrow(subjects)  # 114
# FD=0.18, n=91 (80% of sample)
subset_sub <- subjects[c(100, 78, 19, 66, 113, 47, 40, 2, 76, 86, 93, 3, 97, 61, 73, 90, 6, 65, 87, 42, 70, 53, 55, 1, 13, 74, 5, 63, 45, 98, 16, 109, 110, 31, 35, 22, 112, 24, 23, 11, 4, 108, 41, 60, 102, 21, 79, 58, 36, 7, 26, 94, 114, 82, 44, 8, 37, 75, 69, 27, 62, 25, 18, 46, 107, 52, 49, 80, 51, 54, 64, 17, 67, 95, 111, 10, 88, 89, 38, 29, 99, 57, 85, 28, 103, 30, 96, 33, 15, 83, 77), ]
head(subset_sub)
nrow(subset_sub)
write.table(subset_sub, file = "subjects_training_FD0.18.csv", row.names=FALSE, col.names=FALSE, sep=",")


setwd("/Users/ss2569/Desktop/FD015")
subjects <- read.csv("rest1_movie1_selection_MatchedDemographics.csv", header=TRUE)
head(subjects)
nrow(subjects)  # 83
# FD=0.15, n=66 (80% of sample)
subset_sub <- subjects[c(79, 19, 9, 56, 28, 41, 43, 66, 25, 36, 67, 31, 32, 34, 6, 39, 38, 81, 26, 50, 46, 75, 83, 52, 16, 15, 80, 48, 63, 74, 8, 21, 7, 49, 57, 18, 12, 33, 40, 65, 68, 42, 60, 73, 70, 47, 62, 78, 64, 54, 11, 20, 13, 61, 71, 29, 17, 24, 35, 3, 37, 44, 4, 72, 53, 69), ]
head(subset_sub)
nrow(subset_sub)
write.table(subset_sub, file = "subjects_training_FD0.15.csv", row.names=FALSE, col.names=FALSE, sep=",")



#---------------------------------------------------------------
#---------- Calculate correlations between matrices ------------
#---------------------------------------------------------------
# Calculate correlation across average matrixes with FC data denoised according to different FD Values
setwd("/Users/ss2569/Desktop/fcmatrices_movie-rest")
FD_0.5_fcmatrix <- read.csv("fcmatrix_FD05_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE)
FD_0.25_fcmatrix <- read.csv("fcmatrix_FD025_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE)
FD_0.22_fcmatrix <- read.csv("fcmatrix_FD022_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE)
FD_0.20_fcmatrix <- read.csv("fcmatrix_FD020_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE)
FD_0.18_fcmatrix <- read.csv("fcmatrix_FD018_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE)
FD_0.15_fcmatrix <- read.csv("fcmatrix_FD015_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE)

FD_0.5_fcmatrix = as.matrix(FD_0.5_fcmatrix)
FD_0.25_fcmatrix = as.matrix(FD_0.25_fcmatrix)
FD_0.22_fcmatrix = as.matrix(FD_0.22_fcmatrix)
FD_0.20_fcmatrix = as.matrix(FD_0.20_fcmatrix)
FD_0.18_fcmatrix = as.matrix(FD_0.18_fcmatrix)
FD_0.15_fcmatrix = as.matrix(FD_0.15_fcmatrix)

# cor(c(FD_0.5_fcmatrix), c(FD_0.25_fcmatrix)) # 0.7159644
# cor(c(FD_0.5_fcmatrix), c(FD_0.22_fcmatrix)) # 0.5976164
# cor(c(FD_0.5_fcmatrix), c(FD_0.20_fcmatrix)) # 0.5593037
# cor(c(FD_0.5_fcmatrix), c(FD_0.18_fcmatrix)) # 0.5043726
# cor(c(FD_0.5_fcmatrix), c(FD_0.15_fcmatrix)) # 0.4792506

library(gdata)
lower_mat_FD_0.5 <- lowerTriangle(FD_0.5_fcmatrix, byrow=FALSE)
lower_mat_FD_0.25 <- lowerTriangle(FD_0.25_fcmatrix, byrow=FALSE)
lower_mat_FD_0.22 <- lowerTriangle(FD_0.22_fcmatrix, byrow=FALSE)
lower_mat_FD_0.20 <- lowerTriangle(FD_0.20_fcmatrix, byrow=FALSE)
lower_mat_FD_0.18 <- lowerTriangle(FD_0.18_fcmatrix, byrow=FALSE)
lower_mat_FD_0.15 <- lowerTriangle(FD_0.15_fcmatrix, byrow=FALSE)

# These are the result using the off diagonal
# FD-0.5 comparisons
cor(c(lower_mat_FD_0.5), c(lower_mat_FD_0.25)) # 0.7159644
cor(c(lower_mat_FD_0.5), c(lower_mat_FD_0.22)) # 0.5976163
cor(c(lower_mat_FD_0.5), c(lower_mat_FD_0.20)) # 0.5593036
cor(c(lower_mat_FD_0.5), c(lower_mat_FD_0.18)) # 0.5043725
cor(c(lower_mat_FD_0.5), c(lower_mat_FD_0.15)) # 0.4792505

# FD-0.25 comparisons
cor(c(lower_mat_FD_0.25), c(lower_mat_FD_0.22)) # 0.7265966
cor(c(lower_mat_FD_0.25), c(lower_mat_FD_0.20)) # 0.6392087
cor(c(lower_mat_FD_0.25), c(lower_mat_FD_0.18)) # 0.5210059
cor(c(lower_mat_FD_0.25), c(lower_mat_FD_0.15)) # 0.39628

# FD-0.22 comparisons
cor(c(lower_mat_FD_0.22), c(lower_mat_FD_0.20)) # 0.732119
cor(c(lower_mat_FD_0.22), c(lower_mat_FD_0.18)) # 0.4913676
cor(c(lower_mat_FD_0.22), c(lower_mat_FD_0.15)) # 0.353222

# FD-0.20 comparisons
cor(c(lower_mat_FD_0.20), c(lower_mat_FD_0.18)) # 0.5871631
cor(c(lower_mat_FD_0.20), c(lower_mat_FD_0.15)) # 0.364095

# FD-0.18 comparisons
cor(c(lower_mat_FD_0.18), c(lower_mat_FD_0.15)) # 0.4561568


# ---- Thresholded matrixes
setwd("/Users/ss2569/Desktop/fcmatrices_movie-rest")
FD_0.5_fcmatrix <- read.csv("fcmatrix_FD05_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE)
FD_0.25_fcmatrix <- read.csv("fcmatrix_FD025_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE)
FD_0.22_fcmatrix <- read.csv("fcmatrix_FD022_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE)
FD_0.20_fcmatrix <- read.csv("fcmatrix_FD020_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE)
FD_0.18_fcmatrix <- read.csv("fcmatrix_FD018_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE)
FD_0.15_fcmatrix <- read.csv("fcmatrix_FD015_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE)

FD_0.5_fcmatrix = as.matrix(FD_0.5_fcmatrix)
FD_0.25_fcmatrix = as.matrix(FD_0.25_fcmatrix)
FD_0.22_fcmatrix = as.matrix(FD_0.22_fcmatrix)
FD_0.20_fcmatrix = as.matrix(FD_0.20_fcmatrix)
FD_0.18_fcmatrix = as.matrix(FD_0.18_fcmatrix)
FD_0.15_fcmatrix = as.matrix(FD_0.15_fcmatrix)

setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar_withDiagonal.csv", header=FALSE)
mask <- as.matrix(mask)

# -- FD = 0.5
masked_FD_0.5_fcmatrix <-matrix(0,nrow=718,ncol=718)
masked_FD_0.5_fcmatrix<-ifelse(mask==1,FD_0.5_fcmatrix,NA)
#write.table(masked_FD_0.5_fcmatrix, paste0("masked_FD_0.5_fcmatrix.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# -- FD = 0.25
masked_FD_0.25_fcmatrix <-matrix(0,nrow=718,ncol=718)
masked_FD_0.25_fcmatrix<-ifelse(mask==1,FD_0.25_fcmatrix,NA)
#write.table(masked_FD_0.25_fcmatrix, paste0("masked_FD_0.25_fcmatrix.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# -- FD = 0.22
masked_FD_0.22_fcmatrix <-matrix(0,nrow=718,ncol=718)
masked_FD_0.22_fcmatrix<-ifelse(mask==1,FD_0.22_fcmatrix,NA)
#write.table(masked_FD_0.22_fcmatrix, paste0("masked_FD_0.22_fcmatrix.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# -- FD = 0.20
masked_FD_0.20_fcmatrix <-matrix(0,nrow=718,ncol=718)
masked_FD_0.20_fcmatrix<-ifelse(mask==1,FD_0.20_fcmatrix,NA)
#write.table(masked_FD_0.20_fcmatrix, paste0("masked_FD_0.20_fcmatrix.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# -- FD = 0.18
masked_FD_0.18_fcmatrix <-matrix(0,nrow=718,ncol=718)
masked_FD_0.18_fcmatrix<-ifelse(mask==1,FD_0.18_fcmatrix,NA)
#write.table(masked_FD_0.18_fcmatrix, paste0("masked_FD_0.18_fcmatrix.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# -- FD = 0.15
masked_FD_0.15_fcmatrix <-matrix(0,nrow=718,ncol=718)
masked_FD_0.15_fcmatrix<-ifelse(mask==1,FD_0.15_fcmatrix,NA)
#write.table(masked_FD_0.15_fcmatrix, paste0("masked_FD_0.15_fcmatrix.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# Extract lower matrix and keep only relevant edges
lower_mat_FD_0.5 <- lowerTriangle(masked_FD_0.5_fcmatrix, byrow=FALSE)
lower_mat_FD_0.25 <- lowerTriangle(masked_FD_0.25_fcmatrix, byrow=FALSE)
lower_mat_FD_0.22 <- lowerTriangle(masked_FD_0.22_fcmatrix, byrow=FALSE)
lower_mat_FD_0.20 <- lowerTriangle(masked_FD_0.20_fcmatrix, byrow=FALSE)
lower_mat_FD_0.18 <- lowerTriangle(masked_FD_0.18_fcmatrix, byrow=FALSE)
lower_mat_FD_0.15 <- lowerTriangle(masked_FD_0.15_fcmatrix, byrow=FALSE)

# vector.FD_0.5 = c(lower_mat_FD_0.5); vector.FD_0.5 <- vector.FD_0.5[!is.na(vector.FD_0.5)]
# vector.FD_0.25 = c(lower_mat_FD_0.5); vector.FD_0.25 <- vector.FD_0.25[!is.na(vector.FD_0.25)]
# vector.FD_0.22 = c(lower_mat_FD_0.22); vector.FD_0.22 <- vector.FD_0.22[!is.na(vector.FD_0.22)]
# vector.FD_0.20 = c(lower_mat_FD_0.20); vector.FD_0.20 <- vector.FD_0.20[!is.na(vector.FD_0.20)]
# vector.FD_0.18 = c(lower_mat_FD_0.18); vector.FD_0.18 <- vector.FD_0.18[!is.na(vector.FD_0.18)]
# vector.FD_0.15 = c(lower_mat_FD_0.15); vector.FD_0.15 <- vector.FD_0.15[!is.na(vector.FD_0.15)]
# #write.table(vector.FD_0.5, paste0("vector.FD_0.5.csv"), row.names=FALSE, col.names=FALSE, sep=",")
# 
# # FD-0.5 comparisons
# cor(vector.FD_0.5, vector.FD_0.25) # 1
# cor(vector.FD_0.5, vector.FD_0.22) # 0.9632056
# cor(vector.FD_0.5, vector.FD_0.20) # 0.9532516
# cor(vector.FD_0.5, vector.FD_0.18) # 0.9469221
# cor(vector.FD_0.5, vector.FD_0.15) # 0.9439428

cor(c(lower_mat_FD_0.5), c(lower_mat_FD_0.25), use="complete.obs") # 0.9759794
cor(c(lower_mat_FD_0.5), c(lower_mat_FD_0.22), use="complete.obs") # 0.9632056
cor(c(lower_mat_FD_0.5), c(lower_mat_FD_0.20), use="complete.obs") # 0.9532516
cor(c(lower_mat_FD_0.5), c(lower_mat_FD_0.18), use="complete.obs") # 0.9469221
cor(c(lower_mat_FD_0.5), c(lower_mat_FD_0.15), use="complete.obs") # 0.9439428

cor(c(lower_mat_FD_0.25), c(lower_mat_FD_0.22), use="complete.obs") # 0.974049
cor(c(lower_mat_FD_0.25), c(lower_mat_FD_0.20), use="complete.obs") # 0.9577128
cor(c(lower_mat_FD_0.25), c(lower_mat_FD_0.18), use="complete.obs") # 0.9364472
cor(c(lower_mat_FD_0.25), c(lower_mat_FD_0.15), use="complete.obs") #  0.9341156

cor(c(lower_mat_FD_0.22), c(lower_mat_FD_0.20), use="complete.obs") # 0.9664874
cor(c(lower_mat_FD_0.22), c(lower_mat_FD_0.18), use="complete.obs") # 0.9287975
cor(c(lower_mat_FD_0.22), c(lower_mat_FD_0.15), use="complete.obs") # 0.9199531

cor(c(lower_mat_FD_0.20), c(lower_mat_FD_0.18), use="complete.obs") # 0.9389464
cor(c(lower_mat_FD_0.20), c(lower_mat_FD_0.15), use="complete.obs") # 0.9157866

cor(c(lower_mat_FD_0.18), c(lower_mat_FD_0.15), use="complete.obs") # 0.9200523



#---------------------------------------------------------------
#--- Ttest for diagnosis/healthy group and age -----------------
#---------------------------------------------------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
diagnosis <- read.csv("diagnosis_ttest.csv", header=TRUE)
head(diagnosis)
attach(diagnosis)

diagnosed_age <- diagnosis[ which(Group=='diagnosed'),]
healthy_age <- diagnosis[ which(Group=='healthy'),]
mean(diagnosed_age$Age); sd(diagnosed_age$Age)
mean(healthy_age$Age); sd(healthy_age$Age)

test <- t.test(diagnosed_age$Age, healthy_age$Age)
# Welch Two Sample t-test
# 
# data:  diagnosed_age$Age and healthy_age$Age
# t = -0.43244, df = 126.08, p-value = 0.6662
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -1.3100807  0.8402057
# sample estimates:
#   mean of x mean of y 
# 11.09681  11.33175 

# Summary statistics by group
library(dplyr)
group_by(diagnosis, Group) %>%
  summarise(
    count = n(),
    mean = mean(Age, na.rm = TRUE),
    sd = sd(Age, na.rm = TRUE)
  )

# Group     count  mean    sd
# <fct>     <int> <dbl> <dbl>
# 1 diagnosed    94  11.1  3.18
# 2 healthy      63  11.3  3.44

library("ggpubr")
plot <- ggboxplot(diagnosis, x = "Group", y = "Age", 
          color = "Group", palette = c("#00AFBB", "#E7B800"),
          ylab = "Age", xlab = "Group")

png("boxplot_agebyDiagnosis.png", width = 4, height = 4, units = 'in', res = 800)
plot
dev.off()


#---------------------------------------------------------------
#--------- Calculate FD/DVARS means by group -------------------
#---------------------------------------------------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
demo <- read.csv("rest1_movie1_June2019_selection_n157.csv", header=TRUE)
head(demo)
colnames(demo)

motion <- data.frame(demo$Age_rounded, demo$fd1, demo$dvarsme1, demo$fd3, demo$dvarsme3)
colnames(motion) <- c("Age", "fd1", "dvarsme1", "fd3", "dvarsme3")
head(motion)

library(dplyr)
motion.group <- motion %>% group_by(Age)
head(motion.group)


motion.means <- as.data.frame(summarise(motion.group,  
                                      fd1.mean = mean(fd1),
                                      fd1.sd = sd(fd1),
                                      dvarsme1.mean = mean(dvarsme1),
                                      dvarsme1.sd = sd(dvarsme1),
                                      fd3.mean = mean(fd3), 
                                      fd3.sd = sd(fd3),
                                      dvarsme3.mean = mean(dvarsme3),
                                      dvarsme3.sd = sd(dvarsme3)))

write.csv(motion.means, file="motion.means.csv")


# Site with t-test
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
demo <- read.csv("rest1_movie1_June2019_selection_n157.csv", header=TRUE)
head(demo)
colnames(demo)

motion <- data.frame(demo$MRI_Track.Scan_Location.x, demo$fd1, demo$dvarsme1, demo$fd3, demo$dvarsme3)
colnames(motion) <- c("Site", "fd1", "dvarsme1", "fd3", "dvarsme3")
head(motion)

library(dplyr)
motion.group <- motion %>% group_by(Site)
head(motion.group)


motion.means <- as.data.frame(summarise(motion.group,  
                                        fd1.mean = mean(fd1),
                                        fd1.sd = sd(fd1),
                                        dvarsme1.mean = mean(dvarsme1),
                                        dvarsme1.sd = sd(dvarsme1),
                                        fd3.mean = mean(fd3), 
                                        fd3.sd = sd(fd3),
                                        dvarsme3.mean = mean(dvarsme3),
                                        dvarsme3.sd = sd(dvarsme3)))

# run t-test
rubic = subset(motion, Site == 2)
cbic = subset(motion, Site == 3)
fd1.test = t.test(cbic$fd1, rubic$fd1)
fd1.test
# 
# data:  cbic$fd1 and rubic$fd1
# t = -0.69491, df = 133.5, p-value = 0.4883
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.08693831  0.04173146
# sample estimates:
#   mean of x mean of y 
# 0.2153603 0.2379637 


fd3.test = t.test(cbic$fd3, rubic$fd3)
fd3.test

# data:  cbic$fd3 and rubic$fd3
# t = 0.3943, df = 87.874, p-value = 0.6943
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.07209934  0.10779131
# sample estimates:
#   mean of x mean of y 
# 0.2857105 0.2678645 


dvarsme1.test = t.test(cbic$dvarsme1, rubic$dvarsme1)
dvarsme1.test

# data:  cbic$dvarsme1 and rubic$dvarsme1
# t = -0.70318, df = 138.3, p-value = 0.4831
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.03611966  0.01716853
# sample estimates:
#   mean of x mean of y 
# 1.047056  1.056531 


dvarsme3.test = t.test(cbic$dvarsme3, rubic$dvarsme3)
dvarsme3.test
# data:  cbic$dvarsme3 and rubic$dvarsme3
# t = 0.75622, df = 85.944, p-value = 0.4516
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -0.02696278  0.06007002
# sample estimates:
#   mean of x mean of y 
# 1.088952  1.072398


#---------------------------------------------------------------
#------------------------ OLDER CODE ---------------------------
#---------------------------------------------------------------

#---------------------------------------------------------------
#--------- Create plots with head motion parameters ------------
#---------------------------------------------------------------
# --- This is to create a bar graph plot

# ----------------------- REST Scan -----------------------
# 
# # --- FD
# library(plyr)
# setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
# df1 <-read.csv(("rest1_movie1_June2019_selection_n157.csv"),header=TRUE)
# head(df1)
# str(df1)
# max(df1$fd1_rounded)
# 
# # Remove outliers if needed
# #df<-df1[!(df1$fd1_rounded>0.5),]
# #max(df$fd1_rounded)
# df <- df1
# 
# # Save outliers
# # rest.outliers<-df1[(df1$fd1_rounded>0.5),]
# # nrow(rest.outliers)
# # write.csv(rest.outliers, file="Rest_outliers.csv")
# 
# 
# df_new <- data.frame(df$ID, df$fd1_rounded,as.factor(df$Age_rounded), df$dvarsme1, df$rest1_mov)
# str(df_new)
# colnames(df_new) = c("ID", "fd1", "Age", "dvars", "mov")
# nrow(df_new)
# 
# # use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# mean.byfd1 <- ddply(df_new, .(ID, Age), summarise,
#                     "MeanFD1" = mean(fd1))
# 
# ## calculate grand means and SE of the mean
# std.error <- function(x) sd(x)/sqrt(length(x))
# grand.means <- ddply(mean.byfd1, .(Age), summarise,
#                      "FD" = mean(MeanFD1),
#                      "se" = std.error(MeanFD1))
# 
# # Calculate SD
# # grand.means <- ddply(mean.byfd1, .(Age), summarise,
# #                      "FD" = mean(MeanFD1),
# #                      "sd" = sd(MeanFD1))
# head(grand.means)
# grand.means
# str(grand.means)
# 
# 
# library(ggplot2)
# # get the limits for the SD bars
# #grand.means$lower = grand.means$FD + grand.means$sd
# #grand.means$upper = grand.means$FD - grand.means$sd
# 
# #get limits for the SE bars
# grand.means$lower = grand.means$FD + grand.means$se
# grand.means$upper = grand.means$FD - grand.means$se
# 
# 
# p <- ggplot(grand.means, aes(Age, FD, na.rm=FALSE))
# dodge <- position_dodge(width=0.8)
# p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge")
# p = p + geom_bar(position=dodge, stat="identity") +  theme_classic()  +
#   geom_errorbar(aes(ymin=lower, ymax=upper), position=dodge, width=0.25) +
#   theme(axis.text.x = element_text(size=20, angle=45, hjust = 1)) +
#   theme(axis.title.x = element_text(size=24, vjust=.45,family="Arial")) +
#   theme(axis.text.y = element_text(size=20, angle=0, hjust = 1)) +
#   theme(axis.title.y = element_text(size=24, vjust=.45,family="Arial")) +
#   theme(legend.text = element_text(size=16,family="Arial")) +
#   theme(legend.title = element_text(size=24, face="bold", vjust=1,family="Arial"), legend.position="right") + 
#   labs(x = "Age", y = "Mean FD", fill = "FD")   +  
#   scale_y_continuous(limits = c(0,0.9), breaks=scales::pretty_breaks(n=4)) 
# p
# 
# #   scale_y_continuous(limits = c(-0.5,0.6), breaks=scales::pretty_breaks(n=2)) +
# #   #scale_x_continuous(limits = c(6,17), breaks=scales::pretty_breaks(n=11)) +
# #   scale_fill_manual(values = c("#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"))
# # p
# 
# png("REST_FD_se_with_outliers.png", width = 10, height = 4, units = 'in', res = 800)
# p
# dev.off()
# 
# # --- sample
# #png("OutputROC/ROC_SVM_term2_N125_80perc_all_CV--3e-07-LOOCV-157_train_fittedValues_1598pvalues.png", width = 6, height = 5, units = 'in', res = 300)
# #ROCViri
# #dev.off()
# 
# 
# 
# 
# # ----- Dvarsme
# # Use the same dataset as for FD above (df_new)
# nrow(df_new)
# 
# # use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# mean.byDvars <- ddply(df_new, .(ID, Age), summarise,
#                       "MeanDvars" = mean(dvars))
# 
# ## Calculate grand means and SE of the mean
# std.error <- function(x) sd(x)/sqrt(length(x))
# grand.means <- ddply(mean.byDvars, .(Age), summarise,
#                      "Dvars" = mean(MeanDvars),
#                      "se" = std.error(MeanDvars))
# 
# ## Calculate SD
# # grand.means <- ddply(mean.byDvars, .(Age), summarise,
# #                      "Dvars" = mean(MeanDvars),
# #                      "sd" = sd(MeanDvars))
# head(grand.means)
# grand.means
# str(grand.means)
# 
# 
# library(ggplot2)
# # get the limits for the SD bars
# #grand.means$lower = grand.means$Dvars + grand.means$sd
# #grand.means$upper = grand.means$Dvars - grand.means$sd
# 
# 
# # get the limits for the SE bars
# grand.means$lower = grand.means$Dvars + grand.means$se
# grand.means$upper = grand.means$Dvars - grand.means$se
# 
# 
# 
# p <- ggplot(grand.means, aes(Age, Dvars, na.rm=FALSE))
# dodge <- position_dodge(width=0.8)
# p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge")
# p = p + geom_bar(position=dodge, stat="identity") +  theme_classic()  +
#   geom_errorbar(aes(ymin=lower, ymax=upper), position=dodge, width=0.25) +
#   theme(axis.text.x = element_text(size=18, angle=45, hjust = 1)) +
#   theme(axis.title.x = element_text(size=22, vjust=.45,family="Arial")) +
#   theme(axis.text.y = element_text(size=18, angle=0, hjust = 1)) +
#   theme(axis.title.y = element_text(size=22, vjust=.45,family="Arial")) +
#   theme(legend.text = element_text(size=14,family="Arial")) +
#   theme(legend.title = element_text(size=22, face="bold", vjust=1,family="Arial"), legend.position="right") +  
#   scale_y_continuous(limits = c(0,1.5), breaks=scales::pretty_breaks(n=4)) +
#   labs(x = "Age", y = "Mean Dvars", fill = "Dvars" )    # coord_cartesian(xlim=c(6,17))
# p
# 
# #   facet_grid(Network ~ .) +  theme(axis.text.x = element_text(angle=45, hjust = 1)) +
# #   labs(x = "Age", y = "Movie-Rest Difference", fill = "Network" ) +  # coord_cartesian(xlim=c(6,17)) +
# #   scale_y_continuous(limits = c(-0.5,0.6), breaks=scales::pretty_breaks(n=2)) +
# #   #scale_x_continuous(limits = c(6,17), breaks=scales::pretty_breaks(n=11)) +
# #   scale_fill_manual(values = c("#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"))
# # p
# 
# png("REST_Dvarsme_se_with_outliers.png", width = 10, height = 4, units = 'in', res = 800)
# p
# dev.off()
# 
# 
# # --- % Frame retained (Dvars-me on scrub)
# library(plyr)
# setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
# df1 <-read.csv(("rest1_movie1_June2019_selection_n157.csv"),header=TRUE)
# head(df1)
# str(df1)
# max(df1$fd1_rounded)
# 
# # Remove outliers if needed
# #df<-df1[!(df1$fd1_rounded>=0.5),]
# #max(df$fd1_rounded)
# df <- df1
# 
# df_new <- data.frame(df$ID, df$fd1_rounded,as.factor(df$Age_rounded), df$dvars1, df$rest1_mov)
# str(df_new)
# colnames(df_new) = c("ID", "fd1", "Age", "dvars", "mov")
# nrow(df_new)
# 
# # use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# mean.byDvarsme <- ddply(df_new, .(ID, Age), summarise,
#                         "MeanDvarsme" = mean(mov))
# 
# ## calculate grand means and SE of the mean
# std.error <- function(x) sd(x)/sqrt(length(x))
# grand.means <- ddply(mean.byDvarsme, .(Age), summarise,
#                      "Dvarsme" = mean(MeanDvarsme),
#                      "se" = std.error(MeanDvarsme))
# 
# # Calculate SD
# # grand.means <- ddply(mean.byfd1, .(Age), summarise,
# #                      "FD" = mean(MeanFD1),
# #                      "sd" = sd(MeanFD1))
# head(grand.means)
# grand.means
# str(grand.means)
# 
# 
# library(ggplot2)
# # get the limits for the SD bars
# #grand.means$lower = grand.means$FD + grand.means$sd
# #grand.means$upper = grand.means$FD - grand.means$sd
# 
# #get limits for the SE bars
# grand.means$lower = grand.means$Dvarsme + grand.means$se
# grand.means$upper = grand.means$Dvarsme - grand.means$se
# 
# p <- ggplot(grand.means, aes(Age, Dvarsme, na.rm=FALSE))
# dodge <- position_dodge(width=0.8)
# p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge")
# p = p + geom_bar(position=dodge, stat="identity") +  theme_classic()  +
#   geom_errorbar(aes(ymin=lower, ymax=upper), position=dodge, width=0.25) +
#   theme(axis.text.x = element_text(size=20, angle=45, hjust = 1)) +
#   theme(axis.title.x = element_text(size=24, vjust=.45,family="Arial")) +
#   theme(axis.text.y = element_text(size=20, angle=0, hjust = 1)) +
#   theme(axis.title.y = element_text(size=24, vjust=.45,family="Arial")) +
#   theme(legend.text = element_text(size=16,family="Arial")) +
#   theme(legend.title = element_text(size=24, face="bold", vjust=1,family="Arial"), legend.position="right") +   
#   labs(x = "Age", y = "% Frames", fill = "Frames" )    # coord_cartesian(xlim=c(6,17))
# p
# 
# png("REST_Dvarsme_se_with_outliers.png", width = 10, height = 4, units = 'in', res = 800)
# p
# dev.off()
# 
# # --- sample
# #png("OutputROC/ROC_SVM_term2_N125_80perc_all_CV--3e-07-LOOCV-157_train_fittedValues_1598pvalues.png", width = 6, height = 5, units = 'in', res = 300)
# #ROCViri
# #dev.off()
# 
# 
# # ----------------------- MOVIE Scan ----------------------
# library(plyr)
# setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
# df3 <-read.csv(("rest1_movie1_June2019_selection_n157.csv"),header=TRUE)
# head(df3)
# str(df3)
# max(df3$fd3_rounded)
# 
# # Remove outliers
# df = df3
# #df<-df3[!(df3$fd3_rounded>0.5),]
# #max(df$fd3_rounded)
# 
# # Save outliers
# #movie.outliers<-df3[(df3$fd3_rounded>0.5),]
# #nrow(movie.outliers)
# #write.csv(movie.outliers, file="Movie_outliers.csv")
# 
# df_movie <- data.frame(df$ID, df$fd3_rounded,as.factor(df$Age_rounded), df$dvarsme3)
# str(df_movie)
# colnames(df_movie) = c("ID", "fd3", "Age", "dvars")
# nrow(df_movie)
# 
# # use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# mean.byfd3 <- ddply(df_movie, .(ID, Age), summarise,
#                     "MeanFD3" = mean(fd3))
# 
# ## calculate grand means and SE of the mean
# std.error <- function(x) sd(x)/sqrt(length(x))
# grand.means <- ddply(mean.byfd3, .(Age), summarise,
#                      "FD" = mean(MeanFD3),
#                      "se" = std.error(MeanFD3))
# 
# ## Calculate grand means and SD 
# # grand.means <- ddply(mean.byfd3, .(Age), summarise,
# #                      "FD" = mean(MeanFD3),
# #                      "sd" = sd(MeanFD3))
# head(grand.means)
# grand.means
# str(grand.means)
# 
# 
# library(ggplot2)
# # get the limits for the SD bars
# # grand.means$lower = grand.means$FD + grand.means$sd
# # grand.means$upper = grand.means$FD - grand.means$sd
# 
# # get the limits for the error bars
# grand.means$lower = grand.means$FD + grand.means$se
# grand.means$upper = grand.means$FD - grand.means$se
# 
# 
# p <- ggplot(grand.means, aes(Age, FD, na.rm=FALSE))
# dodge <- position_dodge(width=0.8)
# p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge")
# p = p + geom_bar(position=dodge, stat="identity") +  theme_classic()  +
#   geom_errorbar(aes(ymin=lower, ymax=upper), position=dodge, width=0.25)  +
#   theme(axis.text.x = element_text(size=20, angle=45, hjust = 1)) +
#   theme(axis.title.x = element_text(size=24, vjust=.45,family="Arial")) +
#   theme(axis.text.y = element_text(size=20, angle=0, hjust = 1)) +
#   theme(axis.title.y = element_text(size=24, vjust=.45,family="Arial")) +
#   theme(legend.text = element_text(size=16,family="Arial")) +
#   theme(legend.title = element_text(size=24, face="bold", family="Arial"), legend.position="right") +   
#   labs(x = "Age", y = "Mean FD", fill = "FD" )  +  # coord_cartesian(xlim=c(6,17)) 
#   scale_y_continuous(limits = c(0,0.9), breaks=scales::pretty_breaks(n=4)) 
# p
# 
# 
# #   facet_grid(Network ~ .) +  theme(axis.text.x = element_text(angle=45, hjust = 1)) +
# #   labs(x = "Age", y = "Movie-Rest Difference", fill = "Network" ) +  # coord_cartesian(xlim=c(6,17)) +
# #   scale_y_continuous(limits = c(-0.5,0.6), breaks=scales::pretty_breaks(n=2)) +
# #   #scale_x_continuous(limits = c(6,17), breaks=scales::pretty_breaks(n=11)) +
# #   scale_fill_manual(values = c("#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"))
# # p
# 
# png("MOVIE_FD_se_with-outliers.png", width = 10, height = 4, units = 'in', res = 800)
# p
# dev.off()
# 
# 
# 
# 
# # ----- Dvarsme3
# nrow(df_movie)
# # use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# mean.byDvars <- ddply(df_movie, .(ID, Age), summarise,
#                       "MeanDvars" = mean(dvars))
# 
# ## calculate grand means and SE of the mean
# std.error <- function(x) sd(x)/sqrt(length(x))
# grand.means <- ddply(mean.byDvars, .(Age), summarise,
#                      "Dvars" = mean(MeanDvars),
#                      "se" = std.error(MeanDvars))
# 
# # grand.means <- ddply(mean.byDvars, .(Age), summarise,
# #                      "Dvars" = mean(MeanDvars),
# #                      "sd" = sd(MeanDvars))
# head(grand.means)
# grand.means
# str(grand.means)
# 
# 
# library(ggplot2)
# # get the limits for the SD bars
# #grand.means$lower = grand.means$Dvars + grand.means$sd
# #grand.means$upper = grand.means$Dvars - grand.means$sd
# 
# # get the limites of the error bars
# grand.means$lower = grand.means$Dvars + grand.means$se
# grand.means$upper = grand.means$Dvars - grand.means$se
# 
# 
# library(autoimage)
# p <- ggplot(grand.means, aes(Age, Dvars, na.rm=FALSE))
# dodge <- position_dodge(width=0.8)
# p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge")
# p = p + geom_bar(position=dodge, stat="identity") +  theme_classic()  +
#   geom_errorbar(aes(ymin=lower, ymax=upper), position=dodge, width=0.25)  +
#   theme(axis.text.x = element_text(size=18, angle=45, hjust = 1)) +
#   theme(axis.title.x = element_text(size=22, vjust=.45,family="Arial")) +
#   theme(axis.text.y = element_text(size=18, angle=0, hjust = 1)) +
#   theme(axis.title.y = element_text(size=22, vjust=.45,family="Arial")) +
#   theme(legend.text = element_text(size=14,family="Arial")) +
#   theme(legend.title = element_text(size=22, face="bold", vjust=1,family="Arial"), legend.position="right") + 
#   scale_y_continuous(limits = c(0,1.5), breaks=scales::pretty_breaks(n=4)) +
#   labs(x = "Age", y = "Mean Dvars", fill = "Dvars" )    # coord_cartesian(xlim=c(6,17))
# p
# 
# #   facet_grid(Network ~ .) +  theme(axis.text.x = element_text(angle=45, hjust = 1)) +
# #   labs(x = "Age", y = "Movie-Rest Difference", fill = "Network" ) +  # coord_cartesian(xlim=c(6,17)) +
# #   scale_y_continuous(limits = c(-0.5,0.6), breaks=scales::pretty_breaks(n=2)) +
# #   #scale_x_continuous(limits = c(6,17), breaks=scales::pretty_breaks(n=11)) +
# #   scale_fill_manual(values = c("#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"))
# # p
# 
# png("MOVIE_Dvarsme_se_with-outliers.png", width = 10, height = 4, units = 'in', res = 800)
# p
# dev.off()
# 
# 
# # --- Percent frames used (Dvarsme)
# library(plyr)
# setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
# df3 <-read.csv(("rest1_movie1_June2019_selection_n157.csv"),header=TRUE)
# head(df3)
# str(df3)
# max(df3$fd3_rounded)
# 
# df = df3
# # Remove outliers if needed
# #df<-df3[!(df3$fd3_rounded>0.5),]
# #max(df$fd3_rounded)
# 
# df_movie <- data.frame(df$ID, df$fd3_rounded,as.factor(df$Age_rounded), df$dvarsme3, df$movie1_mov)
# str(df_movie)
# colnames(df_movie) = c("ID", "fd3", "Age", "dvars", "dvarsme")
# nrow(df_movie)
# 
# # use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# mean.byDvarsme <- ddply(df_movie, .(ID, Age), summarise,
#                         "MeanDvarsme" = mean(dvarsme))
# 
# ## calculate grand means and SE of the mean
# std.error <- function(x) sd(x)/sqrt(length(x))
# grand.means <- ddply(mean.byDvarsme, .(Age), summarise,
#                      "Dvarsme" = mean(MeanDvarsme),
#                      "se" = std.error(MeanDvarsme))
# 
# ## Calculate grand means and SD 
# # grand.means <- ddply(mean.byfd3, .(Age), summarise,
# #                      "FD" = mean(MeanFD3),
# #                      "sd" = sd(MeanFD3))
# head(grand.means)
# grand.means
# str(grand.means)
# 
# 
# library(ggplot2)
# # get the limits for the SD bars
# # grand.means$lower = grand.means$FD + grand.means$sd
# # grand.means$upper = grand.means$FD - grand.means$sd
# 
# # get the limits for the error bars
# grand.means$lower = grand.means$Dvarsme + grand.means$se
# grand.means$upper = grand.means$Dvarsme - grand.means$se
# 
# 
# p <- ggplot(grand.means, aes(Age, Dvarsme, na.rm=FALSE))
# dodge <- position_dodge(width=0.8)
# p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge")
# p = p + geom_bar(position=dodge, stat="identity") +  theme_classic()  +
#   geom_errorbar(aes(ymin=lower, ymax=upper), position=dodge, width=0.25) +
#   theme(axis.text.x = element_text(size=20, angle=45, hjust = 1)) +
#   theme(axis.title.x = element_text(size=24, vjust=.45,family="Arial")) +
#   theme(axis.text.y = element_text(size=20, angle=0, hjust = 1)) +
#   theme(axis.title.y = element_text(size=24, vjust=.45,family="Arial")) +
#   theme(legend.text = element_text(size=16,family="Arial")) +
#   theme(legend.title = element_text(size=24, face="bold", vjust=1,family="Arial"), legend.position="right") + 
#   labs(x = "Age", y = "% Frames", fill = "FD")    # coord_cartesian(xlim=c(6,17))
# p
# 
# #   facet_grid(Network ~ .) +  theme(axis.text.x = element_text(angle=45, hjust = 1)) +
# #   labs(x = "Age", y = "Movie-Rest Difference", fill = "Network" ) +  # coord_cartesian(xlim=c(6,17)) +
# #   scale_y_continuous(limits = c(-0.5,0.6), breaks=scales::pretty_breaks(n=2)) +
# #   #scale_x_continuous(limits = c(6,17), breaks=scales::pretty_breaks(n=11)) +
# #   scale_fill_manual(values = c("#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"))
# # p
# 
# png("MOVIE_percFrames_se_with-outliers.png", width = 10, height = 4, units = 'in', res = 800)
# p
# dev.off()
# 
# 
# # -- Interaction plot
# library(plyr)
# setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
# df3 <-read.csv(("rest1_movie1_June2019_selection_n157.csv"),header=TRUE)
# head(df3)
# str(df3)
# max(df3$fd3_rounded)
# 
# df = df3
# # Remove outliers if needed
# #df<-df3[!(df3$fd3_rounded>0.5),]
# #max(df$fd3_rounded)
# 
# df_movie <- data.frame(df$ID, df$fd3_rounded,as.factor(df$Age_rounded), df$dvarsme3, df$movie1_mov)
# str(df_movie)
# colnames(df_movie) = c("ID", "fd3", "Age", "dvars", "dvarsme")
# nrow(df_movie)
# 
# # use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# mean.byDvarsme <- ddply(df_movie, .(ID, Age), summarise,
#                         "MeanDvarsme" = mean(dvarsme))
# 
# ## calculate grand means and SE of the mean
# std.error <- function(x) sd(x)/sqrt(length(x))
# grand.means <- ddply(mean.byDvarsme, .(Age), summarise,
#                      "Dvarsme" = mean(MeanDvarsme),
#                      "se" = std.error(MeanDvarsme))
# 
# ## Calculate grand means and SD 
# # grand.means <- ddply(mean.byfd3, .(Age), summarise,
# #                      "FD" = mean(MeanFD3),
# #                      "sd" = sd(MeanFD3))
# head(grand.means)
# grand.means
# str(grand.means)
# 
# 
# library(ggplot2)
# # get the limits for the SD bars
# # grand.means$lower = grand.means$FD + grand.means$sd
# # grand.means$upper = grand.means$FD - grand.means$sd
# 
# # get the limits for the error bars
# grand.means$lower = grand.means$Dvarsme + grand.means$se
# grand.means$upper = grand.means$Dvarsme - grand.means$se
# 
# with(df_movie, interaction.plot(x.factor=Age, trace.factor = fd3, response = dvars))


#---------------------------------------------------------------
#------------------ ANOVA FOR AGE/GROUP DIFFERENCES ------------
#---------------------------------------------------------------
# # ------- anova to asses the differences in diganosis across age groups
# setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/demographics")
# cat.dvs <- read.csv("rest1_movie1_June2019_selection_n157.csv", header=TRUE)
# str(cat.dvs)
# colnames(cat.dvs)
# 
# cat.dvs = data.frame(cat.dvs$Basic_Demos.Age, as.factor(cat.dvs$Diagnosis_ClinicianConsensus.NoDX))
# colnames(cat.dvs) <- c("Age", "Diagnosis")
# str(cat.dvs)
# 
# # cat.dvs = data.frame(as.factor(cat.dvs$Age_rounded), as.factor(cat.dvs$Diagnosis_ClinicianConsensus.NoDX))
# # colnames(cat.dvs) <- c("Age", "Diagnosis")
# # str(cat.dvs)
# 
# 
# # A one-way analysis of variance (ANOVA) is used when you have a categorical independent variable (with two or more categories) and a 
# # normally distributed interval dependent variable and you wish to test for differences in the means of the dependent variable broken 
# # down by the levels of the independent variable. 
# diag.aov <- aov(Age ~ Diagnosis, data = cat.dvs)
# summary(diag.aov)
# # Df Sum Sq Mean Sq F value Pr(>F)
# # Diagnosis     1    2.1   2.082   0.193  0.661
# # Residuals   155 1674.5  10.803  
# 
# diag.glm <- glm(Diagnosis ~ Age, data = cat.dvs, family = "binomial")
# summary(diag.glm)
# str(cat.dvs)
# # Call:
# #   glm(formula = Diagnosis ~ Age, family = "binomial", data = cat.dvs)
# # 
# # Deviance Residuals: 
# #   Min       1Q   Median       3Q      Max  
# # -1.4101  -1.3466   0.9835   1.0154   1.0934  
# # 
# # Coefficients:
# #   Estimate Std. Error z value Pr(>|z|)
# # (Intercept)  0.64607    0.58161   1.111    0.267
# # Age         -0.02193    0.04969  -0.441    0.659
# # 
# # (Dispersion parameter for binomial family taken to be 1)
# # 
# # Null deviance: 211.49  on 156  degrees of freedom
# # Residual deviance: 211.29  on 155  degrees of freedom
# # AIC: 215.29
# # 
# # Number of Fisher Scoring iterations: 4
# 
# library(multcomp)
# summary(glht(diag.glm, mcp(rank="Tukey")))




