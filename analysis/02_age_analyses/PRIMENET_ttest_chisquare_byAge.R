#---  Methods manuscript
#---------------------------------------------------------------
#--------- t-test with continuous variables --------------------
#---------------------------------------------------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/demographics")
#cont.long <- read.csv("rest1_movies1-2_selection_n138_MatchedDemographics_LONG.csv", header=TRUE)
#cont.long <- read.csv("rest1_movies1-2_selection_n138_MatchedDemographics_LONG_revised.csv", header=TRUE)
cont.dvs <- read.csv("rest1_movies1-2_selection_n138_MatchedDemographics.csv", header=TRUE)

head(cont.dvs)
sapply(cont.dvs, class)

# ----- Mean & standard deviation for movemement / tsnr
mean(cont.dvs$movie1_mov); sd(cont.dvs$movie1_mov)  #; min((cont.dvs$movie1_mov)); max(cont.dvs$movie1_mov)
#[1] 92.64058
#[1] 9.890205
mean(cont.dvs$movie2_mov); sd(cont.dvs$movie2_mov)
# [1] 92.75072
# [1] 8.997086
mean(cont.dvs$rest1_mov); sd(cont.dvs$rest1_mov)
# [1] 94.4686
# [1] 8.873542
mean(cont.dvs$movie1_tsnr); sd(cont.dvs$movie1_tsnr); min((cont.dvs$movie1_tsnr)); max(cont.dvs$movie1_tsnr)
# [1] 70.35364
# [1] 15.26408
mean(cont.dvs$movie2_tsnr); sd(cont.dvs$movie2_tsnr); min((cont.dvs$movie2_tsnr)); max(cont.dvs$movie2_tsnr)
# [1] 62.84489
# [1] 12.79486
mean(cont.dvs$rest1_tsnr); sd(cont.dvs$rest1_tsnr); min((cont.dvs$rest1_tsnr)); max(cont.dvs$rest1_tsnr)
# [1] 69.40355
# [1] 14.15318


# --- ttest for tSNR comparisons
tsnr.movies = t.test(cont.dvs$movie1_tsnr, cont.dvs$movie2_tsnr, paired=TRUE, na.rm=TRUE)
tsnr.movies 

# 
# data:  cont.dvs$movie1_tsnr and cont.dvs$movie2_tsnr
# t = 6.1961, df = 137, p-value = 6.352e-09
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   5.112393 9.905097
# sample estimates:
#   mean of the differences 
# 7.508745 

tsnr.movie1.rest1 = t.test(cont.dvs$movie1_tsnr, cont.dvs$rest1_tsnr, paired=TRUE, na.rm=TRUE)
tsnr.movie1.rest1 

# data:  cont.dvs$movie1_tsnr and cont.dvs$rest1_tsnr
# t = 0.74188, df = 137, p-value = 0.4594
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -1.582313  3.482493
# sample estimates:
#   mean of the differences 
# 0.9500899 

tsnr.movie2.rest1 = t.test(cont.dvs$movie2_tsnr, cont.dvs$rest1_tsnr, paired=TRUE, na.rm=TRUE)
tsnr.movie2.rest1 

# data:  cont.dvs$movie2_tsnr and cont.dvs$rest1_tsnr
# t = -6.113, df = 137, p-value = 9.575e-09
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -8.680234 -4.437076
# sample estimates:
#   mean of the differences 
# -6.558655 


# --- ttest for movement
mean.movies = t.test(cont.dvs$movie1_mov, cont.dvs$movie2_mov, paired=TRUE)
mean.movies

# 
# data:  cont.dvs$movie1_mov and cont.dvs$movie2_mov
# t = -0.12287, df = 137, p-value = 0.9024
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -1.882774  1.662486
# sample estimates:
#   mean of the differences 
# -0.1101442 

mean.movie1.rest1 = t.test(cont.dvs$movie1_mov, cont.dvs$rest1_mov, paired=TRUE)
mean.movie1.rest1

# 
# data:  cont.dvs$movie1_mov and cont.dvs$rest1_mov
# t = -2.0087, df = 137, p-value = 0.04654
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -3.62759771 -0.02843853
# sample estimates:
#   mean of the differences 
# -1.828018 


mean.movie2.rest1 = t.test(cont.dvs$rest1_mov, cont.dvs$movie2_mov, paired=TRUE)
mean.movie2.rest1

# 
# data:  cont.dvs$rest1_mov and cont.dvs$movie2_mov
# t = 2.3004, df = 137, p-value = 0.02294
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   0.2411899 3.1945579
# sample estimates:
#   mean of the differences 
# 1.717874 




# --- ANOVAs with movement data
# # Create List of Exclusion Phrases
# row.names.remove <- c('NDARJP444DZM', 'NDARRW680PHD')
# # Exclude
# cont.long <- cont.long[ !grepl(paste(row.names.remove, collapse="|"), cont.long$Subject),]
# nrow(cont.long)

library(ggplot2)
qplot(scan, movement, data=cont.long, geom="boxplot")

# movie1 = subset(cont.long, scan == "movie1")
# movie2 = subset(cont.long, scan == "movie2")
# rest = subset(cont.long, scan == "rest")
# 
# 
# boxplot(movie1$movement)
# outliers.movie1 <- boxplot(movie1$movement, plot=FALSE)$out
# outliers.movie2 <- boxplot(movie2$movement, plot=FALSE)$out
# outliers.rest <- boxplot(rest$movement, plot=FALSE)$out


fit.mov <- aov(movement~scan+Error(Subject/scan),data=cont.long)
summary(fit.mov)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 137  21480   156.8               
# 
# Error: Subject:scan
# Df Sum Sq Mean Sq F value Pr(>F)  
# scan        2    290  145.01    2.88 0.0579 .
# Residuals 274  13798   50.36                 
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

library(nlme)
fit <- lme(movement~scan, random=~1|Subject, data=cont.long, control=(msMaxIter=1000))
anova(fit)
# numDF denDF  F-value p-value
# (Intercept)     1   274 22978.70  <.0001
# scan            2   274     2.88  0.0579

library(multcomp)
posthoc <- glht(fit, linfct = mcp(scan = "Tukey"))
summary(posthoc)
# 
# Simultaneous Tests for General Linear Hypotheses
# 
# Multiple Comparisons of Means: Tukey Contrasts
# 
# 
# Fit: lme.formula(fixed = movement ~ scan, data = cont.long, random = ~1 | 
#                    Subject, control = (msMaxIter = 1000))
# 
# Linear Hypotheses:
# Estimate Std. Error z value Pr(>|z|)  
# movie2 - movie1 == 0   0.1101     0.8543   0.129    0.991  
# rest - movie1 == 0     1.8280     0.8543   2.140    0.082 .
# rest - movie2 == 0     1.7179     0.8543   2.011    0.110  
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# (Adjusted p values reported -- single-step method)


# --- ANOVA with tSNR data
library(ggplot2)
qplot(scan, tsnr, data=cont.long, geom="boxplot")

fit.tsnr <- aov(tsnr~scan+Error(Subject/scan),data=cont.long)
summary(fit.tsnr)

# Error: Subject
# Df Sum Sq Mean Sq F value Pr(>F)
# Residuals 137  54946   401.1               
# 
# Error: Subject:scan
# Df Sum Sq Mean Sq F value   Pr(>F)    
# scan        2   4614    2307   23.55 3.66e-10 ***
#   Residuals 274  26845      98                     
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 


library(nlme)
fit.tsnr <- lme(tsnr~scan, random=~1|Subject, data=cont.long, control=(msMaxIter=1000))
anova(fit.tsnr)
# numDF denDF  F-value p-value
# (Intercept)     1   274 4707.943  <.0001
# scan            2   274   23.546  <.0001

library(multcomp)
posthoc <- glht(fit.tsnr, linfct = mcp(scan = "Tukey"))
summary(posthoc)

# Estimate Std. Error z value Pr(>|z|)    
# movie2 - movie1 == 0  -7.5087     1.1916  -6.301   <1e-04 ***
# rest - movie1 == 0    -0.9501     1.1916  -0.797    0.705    
# rest - movie2 == 0     6.5587     1.1916   5.504   <1e-04 ***
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# (Adjusted p values reported -- single-step method)



#---------------------------------------------------------------
#--------- mean & SDs across age groups --------------------
#---------------------------------------------------------------
head(cont.dvs)
sapply(cont.dvs, class)

cont.dvs$MRI_Track.Scan_Location = as.factor(cont.dvs$MRI_Track.Scan_Location)
cont.dvs$ageGroup = as.factor(cont.dvs$ageGroup)

levels(cont.dvs$ageGroup)
head(cont.dvs)

# subset by age
six = subset(cont.dvs, ageGroup == 1)
seven = subset(cont.dvs, ageGroup == 2)
eight = subset(cont.dvs, ageGroup == 3)
nine = subset(cont.dvs, ageGroup == 4)
ten = subset(cont.dvs, ageGroup == 5)
eleven = subset(cont.dvs, ageGroup == 6)
twelve = subset(cont.dvs, ageGroup == 7)
thirteen = subset(cont.dvs, ageGroup == 8)
fourteen = subset(cont.dvs, ageGroup == 9)
fifteen = subset(cont.dvs, ageGroup == 10)
sixteen = subset(cont.dvs, ageGroup == 11)
seventeen = subset(cont.dvs, ageGroup == 12)


# --- sample size
nrow(six)
nrow(seven)
nrow(eight)
nrow(nine)
nrow(ten)
nrow(eleven)
nrow(twelve)
nrow(thirteen)
nrow(fourteen)
nrow(fifteen)
nrow(sixteen)
nrow(seventeen)


# --- Age
mean(six$Age, na.rm=TRUE)
mean(seven$Age, na.rm=TRUE)
mean(eight$Age, na.rm=TRUE)
mean(nine$Age, na.rm=TRUE)
mean(ten$Age, na.rm=TRUE)
mean(eleven$Age, na.rm=TRUE)
mean(twelve$Age, na.rm=TRUE)
mean(thirteen$Age, na.rm=TRUE)
mean(fourteen$Age, na.rm=TRUE)
mean(fifteen$Age, na.rm=TRUE)
mean(sixteen$Age, na.rm=TRUE)
mean(seventeen$Age, na.rm=TRUE)

sd(six$Age, na.rm=TRUE)
sd(seven$Age, na.rm=TRUE)
sd(eight$Age, na.rm=TRUE)
sd(nine$Age, na.rm=TRUE)
sd(ten$Age, na.rm=TRUE)
sd(eleven$Age, na.rm=TRUE)
sd(twelve$Age, na.rm=TRUE)
sd(thirteen$Age, na.rm=TRUE)
sd(fourteen$Age, na.rm=TRUE)
sd(fifteen$Age, na.rm=TRUE)
sd(sixteen$Age, na.rm=TRUE)
sd(seventeen$Age, na.rm=TRUE)

# --- Parental Education
mean(six$ParentEdu, na.rm=TRUE)
mean(seven$ParentEdu, na.rm=TRUE)
mean(eight$ParentEdu, na.rm=TRUE)
mean(nine$ParentEdu, na.rm=TRUE)
mean(ten$ParentEdu, na.rm=TRUE)
mean(eleven$ParentEdu, na.rm=TRUE)
mean(twelve$ParentEdu, na.rm=TRUE)
mean(thirteen$ParentEdu, na.rm=TRUE)
mean(fourteen$ParentEdu, na.rm=TRUE)
mean(fifteen$ParentEdu, na.rm=TRUE)
mean(sixteen$ParentEdu, na.rm=TRUE)
mean(seventeen$ParentEdu, na.rm=TRUE)

sd(six$ParentEdu, na.rm=TRUE)
sd(seven$ParentEdu, na.rm=TRUE)
sd(eight$ParentEdu, na.rm=TRUE)
sd(nine$ParentEdu, na.rm=TRUE)
sd(ten$ParentEdu, na.rm=TRUE)
sd(eleven$ParentEdu, na.rm=TRUE)
sd(twelve$ParentEdu, na.rm=TRUE)
sd(thirteen$ParentEdu, na.rm=TRUE)
sd(fourteen$ParentEdu, na.rm=TRUE)
sd(fifteen$ParentEdu, na.rm=TRUE)
sd(sixteen$ParentEdu, na.rm=TRUE)
sd(seventeen$ParentEdu, na.rm=TRUE)


# --- rest1_tsnr
mean(six$rest1_tsnr, na.rm=TRUE); sd(six$rest1_tsnr, na.rm=TRUE)
mean(seven$rest1_tsnr, na.rm=TRUE); sd(seven$rest1_tsnr, na.rm=TRUE)
mean(eight$rest1_tsnr, na.rm=TRUE); sd(eight$rest1_tsnr, na.rm=TRUE)
mean(nine$rest1_tsnr, na.rm=TRUE); sd(nine$rest1_tsnr, na.rm=TRUE)
mean(ten$rest1_tsnr, na.rm=TRUE); sd(ten$rest1_tsnr, na.rm=TRUE)
mean(eleven$rest1_tsnr, na.rm=TRUE); sd(eleven$rest1_tsnr, na.rm=TRUE)
mean(twelve$rest1_tsnr, na.rm=TRUE); sd(twelve$rest1_tsnr, na.rm=TRUE)
mean(thirteen$rest1_tsnr, na.rm=TRUE); sd(thirteen$rest1_tsnr, na.rm=TRUE)
mean(fourteen$rest1_tsnr, na.rm=TRUE); sd(fourteen$rest1_tsnr, na.rm=TRUE)
mean(fifteen$rest1_tsnr, na.rm=TRUE); sd(fifteen$rest1_tsnr, na.rm=TRUE)
mean(sixteen$rest1_tsnr, na.rm=TRUE); sd(sixteen$rest1_tsnr, na.rm=TRUE)
mean(seventeen$rest1_tsnr, na.rm=TRUE); sd(seventeen$rest1_tsnr, na.rm=TRUE)


# --- movie1_tsnr
mean(six$movie1_tsnr, na.rm=TRUE); sd(six$movie1_tsnr, na.rm=TRUE)
mean(seven$movie1_tsnr, na.rm=TRUE); sd(seven$movie1_tsnr, na.rm=TRUE)
mean(eight$movie1_tsnr, na.rm=TRUE); sd(eight$movie1_tsnr, na.rm=TRUE)
mean(nine$movie1_tsnr, na.rm=TRUE); sd(nine$movie1_tsnr, na.rm=TRUE)
mean(ten$movie1_tsnr, na.rm=TRUE); sd(ten$movie1_tsnr, na.rm=TRUE)
mean(eleven$movie1_tsnr, na.rm=TRUE); sd(eleven$movie1_tsnr, na.rm=TRUE)
mean(twelve$movie1_tsnr, na.rm=TRUE); sd(twelve$movie1_tsnr, na.rm=TRUE)
mean(thirteen$movie1_tsnr, na.rm=TRUE); sd(thirteen$movie1_tsnr, na.rm=TRUE)
mean(fourteen$movie1_tsnr, na.rm=TRUE); sd(fourteen$movie1_tsnr, na.rm=TRUE)
mean(fifteen$movie1_tsnr, na.rm=TRUE); sd(fifteen$movie1_tsnr, na.rm=TRUE)
mean(sixteen$movie1_tsnr, na.rm=TRUE); sd(sixteen$movie1_tsnr, na.rm=TRUE)
mean(seventeen$movie1_tsnr, na.rm=TRUE); sd(seventeen$movie1_tsnr, na.rm=TRUE)


# --- movie2_tsnr
mean(six$movie2_tsnr, na.rm=TRUE); sd(six$movie2_tsnr, na.rm=TRUE)
mean(seven$movie2_tsnr, na.rm=TRUE); sd(seven$movie2_tsnr, na.rm=TRUE)
mean(eight$movie2_tsnr, na.rm=TRUE); sd(eight$movie2_tsnr, na.rm=TRUE)
mean(nine$movie2_tsnr, na.rm=TRUE); sd(nine$movie2_tsnr, na.rm=TRUE)
mean(ten$movie2_tsnr, na.rm=TRUE); sd(ten$movie2_tsnr, na.rm=TRUE)
mean(eleven$movie2_tsnr, na.rm=TRUE); sd(eleven$movie2_tsnr, na.rm=TRUE)
mean(twelve$movie2_tsnr, na.rm=TRUE); sd(twelve$movie2_tsnr, na.rm=TRUE)
mean(thirteen$movie2_tsnr, na.rm=TRUE); sd(thirteen$movie2_tsnr, na.rm=TRUE)
mean(fourteen$movie2_tsnr, na.rm=TRUE); sd(fourteen$movie2_tsnr, na.rm=TRUE)
mean(fifteen$movie2_tsnr, na.rm=TRUE); sd(fifteen$movie2_tsnr, na.rm=TRUE)
mean(sixteen$movie2_tsnr, na.rm=TRUE); sd(sixteen$movie2_tsnr, na.rm=TRUE)
mean(seventeen$movie2_tsnr, na.rm=TRUE); sd(seventeen$movie2_tsnr, na.rm=TRUE)


# --- rest1_mov
mean(six$rest1_mov, na.rm=TRUE); sd(six$rest1_mov, na.rm=TRUE)
mean(seven$rest1_mov, na.rm=TRUE); sd(seven$rest1_mov, na.rm=TRUE)
mean(eight$rest1_mov, na.rm=TRUE); sd(eight$rest1_mov, na.rm=TRUE)
mean(nine$rest1_mov, na.rm=TRUE); sd(nine$rest1_mov, na.rm=TRUE)
mean(ten$rest1_mov, na.rm=TRUE); sd(ten$rest1_mov, na.rm=TRUE)
mean(eleven$rest1_mov, na.rm=TRUE); sd(eleven$rest1_mov, na.rm=TRUE)
mean(twelve$rest1_mov, na.rm=TRUE); sd(twelve$rest1_mov, na.rm=TRUE)
mean(thirteen$rest1_mov, na.rm=TRUE); sd(thirteen$rest1_mov, na.rm=TRUE)
mean(fourteen$rest1_mov, na.rm=TRUE); sd(fourteen$rest1_mov, na.rm=TRUE)
mean(fifteen$rest1_mov, na.rm=TRUE); sd(fifteen$rest1_mov, na.rm=TRUE)
mean(sixteen$rest1_mov, na.rm=TRUE); sd(sixteen$rest1_mov, na.rm=TRUE)
mean(seventeen$rest1_mov, na.rm=TRUE); sd(seventeen$rest1_mov, na.rm=TRUE)


# --- movie1_mov
mean(six$movie1_mov, na.rm=TRUE); sd(six$movie1_mov, na.rm=TRUE)
mean(seven$movie1_mov, na.rm=TRUE); sd(seven$movie1_mov, na.rm=TRUE)
mean(eight$movie1_mov, na.rm=TRUE); sd(eight$movie1_mov, na.rm=TRUE)
mean(nine$movie1_mov, na.rm=TRUE); sd(nine$movie1_mov, na.rm=TRUE)
mean(ten$movie1_mov, na.rm=TRUE); sd(ten$movie1_mov, na.rm=TRUE)
mean(eleven$movie1_mov, na.rm=TRUE); sd(eleven$movie1_mov, na.rm=TRUE)
mean(twelve$movie1_mov, na.rm=TRUE); sd(twelve$movie1_mov, na.rm=TRUE)
mean(thirteen$movie1_mov, na.rm=TRUE); sd(thirteen$movie1_mov, na.rm=TRUE)
mean(fourteen$movie1_mov, na.rm=TRUE); sd(fourteen$movie1_mov, na.rm=TRUE)
mean(fifteen$movie1_mov, na.rm=TRUE); sd(fifteen$movie1_mov, na.rm=TRUE)
mean(sixteen$movie1_mov, na.rm=TRUE); sd(sixteen$movie1_mov, na.rm=TRUE)
mean(seventeen$movie1_mov, na.rm=TRUE); sd(seventeen$movie1_mov, na.rm=TRUE)



# --- movie2_mov
mean(six$movie2_mov, na.rm=TRUE); sd(six$movie2_mov, na.rm=TRUE)
mean(seven$movie2_mov, na.rm=TRUE); sd(seven$movie2_mov, na.rm=TRUE)
mean(eight$movie2_mov, na.rm=TRUE); sd(eight$movie2_mov, na.rm=TRUE)
mean(nine$movie2_mov, na.rm=TRUE); sd(nine$movie2_mov, na.rm=TRUE)
mean(ten$movie2_mov, na.rm=TRUE); sd(ten$movie2_mov, na.rm=TRUE)
mean(eleven$movie2_mov, na.rm=TRUE); sd(eleven$movie2_mov, na.rm=TRUE)
mean(twelve$movie2_mov, na.rm=TRUE); sd(twelve$movie2_mov, na.rm=TRUE)
mean(thirteen$movie2_mov, na.rm=TRUE); sd(thirteen$movie2_mov, na.rm=TRUE)
mean(fourteen$movie2_mov, na.rm=TRUE); sd(fourteen$movie2_mov, na.rm=TRUE)
mean(fifteen$movie2_mov, na.rm=TRUE); sd(fifteen$movie2_mov, na.rm=TRUE)
mean(sixteen$movie2_mov, na.rm=TRUE); sd(sixteen$movie2_mov, na.rm=TRUE)
mean(seventeen$movie2_mov, na.rm=TRUE); sd(seventeen$movie2_mov, na.rm=TRUE)



# ------- t-tests across age groups were not run
# --------- age
head(cbic)
#            ID MRI_Track.Scan_Location Age ParentEdu rest1_tsnr movie1_tsnr rest1_mov movie1_mov

mean(rubic$Age); sd(rubic$Age)
mean(cbic$Age); sd(cbic$Age)
age.test = t.test(cbic$Age, rubic$Age)
age.test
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
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/demographics")
cat.dvs <- read.csv("movie1_2-rest-categorical_byAge.csv", header=TRUE)
head(cat.dvs)

# subset by age
six = subset(cat.dvs, ageGroup == 1)
seven = subset(cat.dvs, ageGroup == 2)
eight = subset(cat.dvs, ageGroup == 3)
nine = subset(cat.dvs, ageGroup == 4)
ten = subset(cat.dvs, ageGroup == 5)
eleven = subset(cat.dvs, ageGroup == 6)
twelve = subset(cat.dvs, ageGroup == 7)
thirteen = subset(cat.dvs, ageGroup == 8)
fourteen = subset(cat.dvs, ageGroup == 9)
fifteen = subset(cat.dvs, ageGroup == 10)
sixteen = subset(cat.dvs, ageGroup == 11)
seventeen = subset(cat.dvs, ageGroup == 12)


mean(six$Sex, na.rm=TRUE)
mean(seven$Sex, na.rm=TRUE)
mean(eight$Sex, na.rm=TRUE)
mean(nine$Sex, na.rm=TRUE)
mean(ten$Sex, na.rm=TRUE)
mean(eleven$Sex, na.rm=TRUE)
mean(twelve$Sex, na.rm=TRUE)
mean(thirteen$Sex, na.rm=TRUE)
mean(fourteen$Sex, na.rm=TRUE)
mean(fifteen$Sex, na.rm=TRUE)
mean(sixteen$Sex, na.rm=TRUE)
mean(seventeen$Sex, na.rm=TRUE)


mean(six$EHQ_bin, na.rm=TRUE)
mean(seven$EHQ_bin, na.rm=TRUE)
mean(eight$EHQ_bin, na.rm=TRUE)
mean(nine$EHQ_bin, na.rm=TRUE)
mean(ten$EHQ_bin, na.rm=TRUE)
mean(eleven$EHQ_bin, na.rm=TRUE)
mean(twelve$EHQ_bin, na.rm=TRUE)
mean(thirteen$EHQ_bin, na.rm=TRUE)
mean(fourteen$EHQ_bin, na.rm=TRUE)
mean(fifteen$EHQ_bin, na.rm=TRUE)
mean(sixteen$EHQ_bin, na.rm=TRUE)
mean(seventeen$EHQ_bin, na.rm=TRUE)


# ------- chi-square tests across age groups were not run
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


#                   Row    Column Chi.Square df p.value
# MRI_Track.Scan_Location       Sex      0.541  1   0.462
# MRI_Track.Scan_Location   EHQ_bin      0.563  1   0.453
# MRI_Track.Scan_Location Diagnosis      2.994  1   0.084
#                     Sex   EHQ_bin      0.298  1   0.585
#                     Sex Diagnosis      0.055  1   0.815
#                 EHQ_bin Diagnosis      0.037  1   0.847# 