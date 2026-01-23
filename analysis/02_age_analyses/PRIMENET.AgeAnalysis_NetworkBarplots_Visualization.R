#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
library(ggplot2)
library(extrafont)
require(plyr)
library(ggplot2)
library(ggsignif)

#---------------------------------------------------------------
#------ BARPLOT - Mean FC by Network by Age Group (10 networks)-
#---------------------------------------------------------------
# ---- Plot Movie-Rest Difference
library(ggplot2)
library(ggridges)
theme_set(theme_ridges())
library(viridis)
library(dplyr)

setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
# FCmean.byAge <- read.csv("fcmatrices_movie_rest_substraction_byAge_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean_withNetworks_Parcels.csv", header=TRUE)
# head(FCmean.byAge)
# sapply(FCmean.byAge, class)
# FCmean.byAge$Group = as.factor(FCmean.byAge$Group)
# str(FCmean.byAge)
# 
FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
head(FCmean.byAge)
FCmean.byAge$Age = as.factor(FCmean.byAge$Age)
FCmean.Difference = data.frame(Network = FCmean.byAge$Network, Subject = FCmean.byAge$Subject, FCDifference = FCmean.byAge$FCDifference, Age = FCmean.byAge$Age)

levels(FCmean.Difference$Network)
# [1] "Auditory"             "Cingulo-Opercular"    "Default"              "Dorsal-Attention"     "Frontoparietal"       "Language"            
# [7] "Posterior-Multimodal" "Somatomotor"          "Visual1"              "Visual2"             

# # Overall network differences
# pairwise.t.test(FCmean.byAge$FCMovie, FCmean.byAge$Network, paired=FALSE, p.adjust.method = "bonferroni")
# 
# # Language
# FCmean.byAge.Language <- FCmean.byAge[ which(FCmean.byAge$Network=='Language'), ]
# pairwise.t.test(FCmean.byAge.Language$FCSubstraction, FCmean.byAge.Language$Group, paired=FALSE, p.adjust.method = "bonferroni")
# 
# # Posterior-Multimoda
# FCmean.byAge.Multimodal<- FCmean.byAge[ which(FCmean.byAge$Network=='Posterior-Multimodal'), ]
# pairwise.t.test(FCmean.byAge.Multimodal$FCSubstraction, FCmean.byAge.Multimodal$Group, paired=FALSE, p.adjust.method = "bonferroni")
# 
# # Auditory
# FCmean.byAge.Auditory<- FCmean.byAge[ which(FCmean.byAge$Network=='Auditory'), ]
# pairwise.t.test(FCmean.byAge.Auditory$FCSubstraction, FCmean.byAge.Auditory$Group, paired=FALSE, p.adjust.method = "bonferroni")


library(plyr)
levels(FCmean.Difference$Network)
FCmean.Difference$Network = revalue(FCmean.Difference$Network, c("Auditory"="Auditory", "Cingulo-Opercular"="Cingulo \n Opercular", "Default"="Default", "Dorsal_Attention "="Dorsal \n Attention",
                                                   "Frontoparietal"="Fronto- \n parietal", "Language"="Language", "Posterior_Multimodal "="Posterior \n Multimodal", "Somatomotor"="Somato- \n motor",
                                                   "Visual1"="Visual1", "Visual2"="Visual2"))

# Calculate Standard Error Bars

#library(plotrix)
#std.error(x,na.rm)
# Calculate Standard Error Bars
# std.error <- function(x, na.rm = T) {
#   sqrt(var(x, na.rm = na.rm)/length(x[complete.cases(x)]))
# }

std.error <- function(x) sd(x)/sqrt(length(x))

head(FCmean.Difference)

# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.Difference, .(Subject, Network, Age), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

## calculate grand means and SE of the mean
grand.means <- ddply(mean.bySubj, .(Network, Age), summarise,
                     "FC" = mean(MeanFC),
                     "se" = std.error(MeanFC))
head(grand.means)
grand.means

# -- Changes 17yo to 17-20
head(grand.means)
sapply(grand.means, class)
levels(grand.means$Age)
grand.means$Age <- revalue(grand.means$Age, c("17"="17-20"))



# # Calculate means
# grand.means.FCSubstraction <- ddply(FCmean.byAge, .(Network, Group), summarise,
#                      "FCMean" = mean(FCSubstraction))
# grand.means.FCSubstraction
# #write.csv(grand.means.FCSubstraction, file = "grand.means.FCSubstraction_reordered.csv")
library(ggplot2)
# get the limits for the error bars
grand.means$lower = grand.means$FC + grand.means$se
grand.means$upper = grand.means$FC - grand.means$se


p <- ggplot(grand.means, aes(Age, FC, fill=Network)) 
dodge <- position_dodge(width=0.8)
p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge") 
p = p + geom_bar(aes(fill=Network), position=dodge, stat="identity", colour="black") +  theme_classic()  +
  geom_errorbar(aes(ymin=lower, ymax=upper), position=dodge, width=0.25) + 
  facet_grid(Network ~ .) +  theme(axis.text.x = element_text(angle=35, hjust = 1)) +
  labs(x = "Age", y = "Movie-Rest Difference", fill = "Network" ) +  # coord_cartesian(xlim=c(6,17)) +  
  scale_y_continuous(limits = c(-0.5,0.6), breaks=scales::pretty_breaks(n=2)) +
  #scale_x_continuous(limits = c(6,17), breaks=scales::pretty_breaks(n=11)) +
  scale_fill_manual(values = c("#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"))
p


png("fcmatrices_movie_rest_substraction_byAge_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean_withNetworks_Parcels.png", width = 5, height = 8, units = 'in', res = 800)
p
dev.off()



# ---------- Plot Movie FC Barplot ----------
FCmean.Movie = data.frame(Network = FCmean.byAge$Network, Subject = FCmean.byAge$Subject, FCMovie = FCmean.byAge$FCMovie, Age = FCmean.byAge$Age)
FCmean.Movie$Age = as.factor(FCmean.Movie$Age)

library(plyr)
FCmean.Movie$Network = revalue(FCmean.Movie$Network, c("Auditory"="Auditory", "Cingulo-Opercular"="Cingulo \nOpercular", "Default"="Default", "Dorsal_Attention "="Dorsal \nAttention",
                                                       "Frontoparietal"="Fronto- \nparietal", "Language"="Language", "Posterior_Multimodal "="Posterior \nMultimodal", "Somatomotor"="Somato- \nmotor",
                                                       "Visual1"="Visual1", "Visual2"="Visual2"))

levels(FCmean.Movie$Network)

library(plotrix)
#std.error(x,na.rm)

# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.Movie, .(Subject, Network, Age), summarise,
                     "MeanFC" = mean(FCMovie))
head(mean.bySubj, 44)

## calculate grand means and SE of the mean
grand.means <- ddply(mean.bySubj, .(Network, Age), summarise,
                     "FC" = mean(MeanFC),
                     "se" = std.error(MeanFC))
head(grand.means)
grand.means
grand.means$Age <- revalue(grand.means$Age, c("17"="17-20"))


library(ggplot2)
# get the limits for the error bars
grand.means$lower = grand.means$FC + grand.means$se
grand.means$upper = grand.means$FC - grand.means$se


p <- ggplot(grand.means, aes(Age, FC, fill=Network)) 
dodge <- position_dodge(width=0.8)
p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge") 
p = p + geom_bar(aes(fill=Network), position=dodge, stat="identity", colour="black") +  theme_classic()  +
  geom_errorbar(aes(ymin=lower, ymax=upper), position=dodge, width=0.25) + 
  facet_grid(Network ~ .) +  theme(axis.text.x = element_text(angle=35, hjust = 1)) +
  labs(x = "Age", y = "Movie Mean FC", fill = "Network" ) +  # coord_cartesian(xlim=c(6,17)) +  
  scale_y_continuous(limits = c(-0.5,0.6), breaks=scales::pretty_breaks(n=2)) +
  #scale_x_continuous(limits = c(6,17), breaks=scales::pretty_breaks(n=11)) +
  scale_fill_manual(values = c("#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"))
p


png("fcmatrices_movie_meanFC_byAge_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean_withNetworks_Parcels.png", width = 5, height = 8, units = 'in', res = 800)
p
dev.off()



# ---------- Plot Rest FC Barplot ----------
FCmean.Rest = data.frame(Network = FCmean.byAge$Network, Subject = FCmean.byAge$Subject, FCRest = FCmean.byAge$FCRest, Age = FCmean.byAge$Age)
FCmean.Rest$Age = as.factor(FCmean.Rest$Age)
head(FCmean.Rest)

library(plyr)
FCmean.Rest$Network = revalue(FCmean.Rest$Network, c("Auditory"="Auditory", "Cingulo-Opercular"="Cingulo \nOpercular", "Default"="Default", "Dorsal_Attention "="Dorsal \nAttention",
                                                       "Frontoparietal"="Fronto- \nparietal", "Language"="Language", "Posterior_Multimodal "="Posterior \nMultimodal", "Somatomotor"="Somato- \nmotor",
                                                       "Visual1"="Visual1", "Visual2"="Visual2"))

levels(FCmean.Rest$Network)

library(plotrix)
#std.error(x,na.rm)

# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and Rest
mean.bySubj <- ddply(FCmean.Rest, .(Subject, Network, Age), summarise,
                     "MeanFC" = mean(FCRest))
head(mean.bySubj, 44)

## calculate grand means and SE of the mean
grand.means <- ddply(mean.bySubj, .(Network, Age), summarise,
                     "FC" = mean(MeanFC),
                     "se" = std.error(MeanFC))
head(grand.means)
grand.means
grand.means$Age <- revalue(grand.means$Age, c("17"="17-20"))

library(ggplot2)
# get the limits for the error bars
grand.means$lower = grand.means$FC + grand.means$se
grand.means$upper = grand.means$FC - grand.means$se


p <- ggplot(grand.means, aes(Age, FC, fill=Network)) 
dodge <- position_dodge(width=0.8)
p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge") 
p = p + geom_bar(aes(fill=Network), position=dodge, stat="identity", colour="black") +  theme_classic()  +
  geom_errorbar(aes(ymin=lower, ymax=upper), position=dodge, width=0.25) + 
  facet_grid(Network ~ .) +  theme(axis.text.x = element_text(angle=35, hjust = 1)) +
  labs(x = "Age", y = "Rest Mean FC", fill = "Network" ) +  # coord_cartesian(xlim=c(6,17)) +  
  scale_y_continuous(limits = c(-0.5,0.6), breaks=scales::pretty_breaks(n=2)) +
  #scale_x_continuous(limits = c(6,17), breaks=scales::pretty_breaks(n=11)) +
  scale_fill_manual(values = c("#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"))
p

png("fcmatrices_rest_meanFC_byAge_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean_withNetworks_Parcels.png", width = 5, height = 8, units = 'in', res = 800)
p
dev.off()

#---------------------------------------------------------------
#---- BARPLOT with Mean FC for Language Network by Age Group ---
#---------------------------------------------------------------
# ---- Plot Movie-Rest Difference
library(ggplot2)
library(ggridges)
theme_set(theme_ridges())
library(viridis)
library(dplyr)

setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
head(FCmean.byAge)

FCmean.byAge$Age = as.factor(FCmean.byAge$Age)
FCmean.Difference = data.frame(Network = FCmean.byAge$Network, Subject = FCmean.byAge$Subject, FCDifference = FCmean.byAge$FCDifference, Age = FCmean.byAge$Age)
FCmean.Language = FCmean.Difference[ which(FCmean.Difference$Network=="Language"),]
head(FCmean.Language)

library(plotrix) #std.error(x,na.rm)

# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.Language, .(Network, Subject, Age), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

## calculate grand means and SE of the mean
grand.means <- ddply(mean.bySubj, .(Network, Age), summarise,
                     "FC" = mean(MeanFC),
                     "se" = std.error(MeanFC, na.rm))
head(grand.means)
grand.means
grand.means$Age <- revalue(grand.means$Age, c("17"="17-20"))


# # Calculate means
# grand.means.FCSubstraction <- ddply(FCmean.byAge, .(Network, Group), summarise,
#                      "FCMean" = mean(FCSubstraction))
# grand.means.FCSubstraction
# #write.csv(grand.means.FCSubstraction, file = "grand.means.FCSubstraction_reordered.csv")
library(ggplot2)
# get the limits for the error bars
grand.means$lower = grand.means$FC + grand.means$se
grand.means$upper = grand.means$FC - grand.means$se

p <- ggplot(grand.means, aes(Age, FC, fill=Network)) 
dodge <- position_dodge(width=0.8)
p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge") 
p = p + geom_bar(aes(fill=Network), position=dodge, stat="identity", colour="black") +  theme_classic()  +
  geom_errorbar(aes(ymin=lower, ymax=upper), position=dodge, width=0.25) + theme(legend.position="none") + 
  #facet_grid(Network ~ .) + 
  labs(x = "Age", y = "Mean FC \n (Movie-Rest)", fill = "Network" ) +  # coord_cartesian(xlim=c(6,17)) +  
  theme(axis.title.x = element_text(size=10, face="bold", vjust=-0.45,family="Arial")) +
  theme(axis.text.x = element_text(angle=45, hjust = 1, size=10,vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=10, vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=10,vjust=1,family="Arial")) +
  scale_y_continuous(limits = c(0,0.5), breaks=scales::pretty_breaks(n=2)) +
  scale_fill_manual(values = c("#00A3A2"))
p


png("fcmatrices_movie_rest_substraction_byAge_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean_LanguageNetwork.png", width = 5, height = 3, units = 'in', res = 800)
p
dev.off()


#---------------------------------------------------------------
#---- BARPLOT with Mean FC for Language Network by Parcel/Age---
#---------------------------------------------------------------
# ---- Plot Movie-Rest Difference
library(ggplot2)
library(ggridges)
theme_set(theme_ridges())
library(viridis)
library(dplyr)

setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
# FCmean.byAge <- read.csv("fcmatrices_movie_rest_substraction_byAge_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean_withNetworks_Parcels.csv", header=TRUE)
# head(FCmean.byAge)
# sapply(FCmean.byAge, class)
# FCmean.byAge$Group = as.factor(FCmean.byAge$Group)
# str(FCmean.byAge)
# 
FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
head(FCmean.byAge)
FCmean.byAge$Age = as.factor(FCmean.byAge$Age)
FCmean.Difference = data.frame(Network = FCmean.byAge$Network, Parcel = FCmean.byAge$Parcel,  Subject = FCmean.byAge$Subject, FCDifference = FCmean.byAge$FCDifference, Age = FCmean.byAge$Age)
FCmean.Language = FCmean.Difference[ which(FCmean.Difference$Network=="Language"),]
head(FCmean.Language)

#library(plotrix) #std.error(x,na.rm)
# Calculate Standard Error Bars
std.error <- function(x, na.rm = T) {
  sqrt(var(x, na.rm = na.rm)/length(x[complete.cases(x)]))
}

# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.Language, .(Network, Parcel, Subject, Age), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

## calculate grand means and SE of the mean
grand.means <- ddply(mean.bySubj, .(Network, Parcel, Age), summarise,
                     "FC" = mean(MeanFC),
                     "se" = std.error(MeanFC))
head(grand.means)
grand.means


# # Calculate means
# grand.means.FCSubstraction <- ddply(FCmean.byAge, .(Network, Group), summarise,
#                      "FCMean" = mean(FCSubstraction))
# grand.means.FCSubstraction
# #write.csv(grand.means.FCSubstraction, file = "grand.means.FCSubstraction_reordered.csv")
library(ggplot2)
# get the limits for the error bars
grand.means$lower = grand.means$FC + grand.means$se
grand.means$upper = grand.means$FC - grand.means$se


p <- ggplot(grand.means, aes(Age, FC, fill=Parcel)) 
dodge <- position_dodge(width=0.8)
p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge") 
p = p + geom_bar(aes(fill=Parcel), position=dodge, stat="identity", colour="black") +  theme_classic()  +
  geom_errorbar(aes(ymin=lower, ymax=upper), position=dodge, width=0.25) + # theme(legend.position="none") + 
  facet_grid(Network ~ .) +  theme(axis.text.x = element_text(angle=45, hjust = 1)) +
  labs(x = "Age", y = "Mean FC \n (Movie-Rest)", fill = "Network" ) +  # coord_cartesian(xlim=c(6,17)) +  
  scale_y_continuous(limits = c(-0.3,1), breaks=scales::pretty_breaks(n=2)) +
  facet_grid(Parcel ~ .) 
p


png("fcmatrices_movie_rest_substraction_byAge_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean_LanguageNetwork_byParcel.png", width = 5, height = 7, units = 'in', res = 800)
p
dev.off()


#---------------------------------------------------------------
#---- BARPLOT with Mean FC for PMM Network by Age Group --------
#---------------------------------------------------------------
# ---- Plot Movie-Rest Difference
library(ggplot2)
library(ggridges)
theme_set(theme_ridges())
library(viridis)
library(dplyr)

setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
FCmean.byAge$Age = as.factor(FCmean.byAge$Age)

FCmean.Difference = data.frame(Network = FCmean.byAge$Network, Subject = FCmean.byAge$Subject, FCDifference = FCmean.byAge$FCDifference, Age = FCmean.byAge$Age)
levels(FCmean.Difference$Network)
FCmean.PMM = FCmean.Difference[ which(FCmean.Difference$Network=="Posterior_Multimodal "),]
head(FCmean.PMM)

FCmean.PMM$Network = revalue(FCmean.PMM$Network, c("Posterior_Multimodal "="Posterior \nMultimodal"))

library(plotrix) #std.error(x,na.rm)
mean.bySubj <- ddply(FCmean.PMM, .(Network, Subject, Age), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

## calculate grand means and SE of the mean
grand.means <- ddply(mean.bySubj, .(Network, Age), summarise,
                     "FC" = mean(MeanFC),
                     "se" = std.error(MeanFC, na.rm))
head(grand.means)
grand.means
grand.means$Age <- revalue(grand.means$Age, c("17"="17-20"))

library(ggplot2)
# get the limits for the error bars
grand.means$lower = grand.means$FC + grand.means$se
grand.means$upper = grand.means$FC - grand.means$se


p <- ggplot(grand.means, aes(Age, FC, fill=Network)) 
dodge <- position_dodge(width=0.8)
p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge") 
p = p + geom_bar(aes(fill=Network), position=dodge, stat="identity", colour="black") +  theme_classic()  +
  geom_errorbar(aes(ymin=lower, ymax=upper), position=dodge, width=0.25) + theme(legend.position="none") + 
  labs(x = "Age", y = "Mean FC \n (Movie-Rest)", fill = "Network" ) +  # coord_cartesian(xlim=c(6,17)) +  
  theme(axis.title.x = element_text(size=10, face="bold", vjust=-0.45,family="Arial")) +
  theme(axis.text.x = element_text(angle=45, hjust = 1, size=10,vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=10, vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=10,vjust=1,family="Arial")) +  labs(x = "Age", y = "Mean FC \n (Movie-Rest)", fill = "Network" ) +  # coord_cartesian(xlim=c(6,17)) +  
  scale_y_continuous(limits = c(0,0.5), breaks=scales::pretty_breaks(n=2)) +
  scale_fill_manual(values = c("#CB673A"))
p

png("fcmatrices_movie_rest_substraction_byAge_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean_PMMNetwork.png", width = 5, height = 3, units = 'in', res = 800)
p
dev.off()



#---------------------------------------------------------------
#---- BARPLOT with Mean FC for PMM Network by Parcel/Age -------
#---------------------------------------------------------------
# ---- Plot Movie-Rest Difference
library(ggplot2)
library(ggridges)
theme_set(theme_ridges())
library(viridis)
library(dplyr)

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
# FCmean.byAge <- read.csv("fcmatrices_movie_rest_substraction_byAge_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean_withNetworks_Parcels.csv", header=TRUE)
# head(FCmean.byAge)
# sapply(FCmean.byAge, class)
# FCmean.byAge$Group = as.factor(FCmean.byAge$Group)
# str(FCmean.byAge)
# 
FCmean.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
head(FCmean.byAge)
FCmean.byAge$Age = as.factor(FCmean.byAge$Age)
FCmean.Difference = data.frame(Network = FCmean.byAge$Network, Parcel = FCmean.byAge$Parcel,  Subject = FCmean.byAge$Subject, FCDifference = FCmean.byAge$FCDifference, Age = FCmean.byAge$Age)
FCmean.PMM = FCmean.Difference[ which(FCmean.Difference$Network=="Posterior_Multimodal "),]
head(FCmean.PMM)

#library(plotrix) #std.error(x,na.rm)
# Calculate Standard Error Bars
std.error <- function(x, na.rm = T) {
  sqrt(var(x, na.rm = na.rm)/length(x[complete.cases(x)]))
}

# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(FCmean.PMM, .(Network, Parcel, Subject, Age), summarise,
                     "MeanFC" = mean(FCDifference))
head(mean.bySubj, 44)

## calculate grand means and SE of the mean
grand.means <- ddply(mean.bySubj, .(Network, Parcel, Age), summarise,
                     "FC" = mean(MeanFC),
                     "se" = std.error(MeanFC))
head(grand.means)
grand.means


# # Calculate means
# grand.means.FCSubstraction <- ddply(FCmean.byAge, .(Network, Group), summarise,
#                      "FCMean" = mean(FCSubstraction))
# grand.means.FCSubstraction
# #write.csv(grand.means.FCSubstraction, file = "grand.means.FCSubstraction_reordered.csv")
library(ggplot2)
# get the limits for the error bars
grand.means$lower = grand.means$FC + grand.means$se
grand.means$upper = grand.means$FC - grand.means$se


p <- ggplot(grand.means, aes(Age, FC, fill=Parcel)) 
dodge <- position_dodge(width=0.8)
p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge") 
p = p + geom_bar(aes(fill=Parcel), position=dodge, stat="identity", colour="black") +  theme_classic()  +
  geom_errorbar(aes(ymin=lower, ymax=upper), position=dodge, width=0.25) + # theme(legend.position="none") + 
  facet_grid(Network ~ .) +  theme(axis.text.x = element_text(angle=45, hjust = 1)) +
  labs(x = "Age", y = "Mean FC \n (Movie-Rest)", fill = "Network" ) +  # coord_cartesian(xlim=c(6,17)) +  
  scale_y_continuous(limits = c(-0.3,1), breaks=scales::pretty_breaks(n=2)) +
  facet_grid(Parcel ~ .) 
p


png("fcmatrices_movie_rest_substraction_byAge_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean_PMMNetwork_byParcel.png", width = 6, height = 7, units = 'in', res = 800)
p
dev.off()

#---------------------------------------------------------------
#------------ LINEPLOT with Mean FC by Network -----------------
#---------------------------------------------------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
df <- read.csv("fc_byAgeGroup_n157_withNetworks.csv", header=TRUE)
df$Subject = as.numeric(df$Subject)
group1.df = df[df$Subject %in% c(1, 9, 41, 63, 66, 115, 122, 135, 149), ]
group1.df$Age <-6

group2.df = df[df$Subject %in% c(15, 21, 25, 29, 32, 43, 44, 47, 53, 58, 62, 106, 123, 124, 126, 140, 142), ]
group2.df$Age <-7

group3.df = df[df$Subject %in% c(4, 6, 7, 8, 27, 46, 50, 56, 59, 76, 80, 81, 84, 85, 102, 107, 112, 117, 128, 132, 136, 137, 144, 148, 153), ]
group3.df$Age <-8

group4.df = df[df$Subject %in% c(13, 18, 22, 33, 38, 42, 51, 57, 65, 77, 92, 93, 104, 110, 130, 156), ]
group4.df$Age <-9

group5.df = df[df$Subject %in% c(2, 12, 23, 24, 35, 54, 67, 75, 90, 91, 98, 105, 131, 139, 155, 157), ]
group5.df$Age <-10

group6.df = df[df$Subject %in% c(3, 11, 19, 28, 36, 40, 49, 61, 72, 74, 82, 86, 96, 99, 101, 109, 116, 145, 146, 151), ]
group6.df$Age <-11

group7.df = df[df$Subject %in% c(5, 10, 14, 26, 34, 94, 103, 120, 141), ]
group7.df$Age <-12

group8.df = df[df$Subject %in% c(16, 20, 45, 55, 60, 70, 87, 95, 100, 119, 129, 138, 152), ]
group8.df$Age <-13

group9.df = df[df$Subject %in% c(39, 48, 68, 79, 88, 89, 111, 150), ]
group9.df$Age <-14

group10.df = df[df$Subject %in% c(17, 30, 52, 69, 73, 121, 147, 154), ]
group10.df$Age <-15

group11.df = df[df$Subject %in% c(31, 71, 108, 113, 133, 134), ]
group11.df$Age <-16

group12.df = df[df$Subject %in% c(37, 64, 78, 83, 97, 114, 118, 125, 127, 143), ]
group12.df$Age <-17

df.final = rbind(group1.df, group2.df, group3.df, group4.df, group5.df, group6.df, group7.df, group8.df, group9.df, group10.df, group11.df, group12.df)
head(df.final)
#write.table(df.final, paste0("fc_byAgeGroup_n157_withNetworks_FINAL.csv"),  row.names=FALSE, sep=",")


FC.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
head(FC.byAge)
library(reshape2)
long = melt(FC.byAge, measure.vars = c("FCRest", "FCMovie", "FCDifference") )
colnames(long)[colnames(long)=="variable"] <- "Task"
colnames(long)[colnames(long)=="value"] <- "meanFC"
head(long)


# Network Plot
network.df = data.frame(Network = as.factor(long$Network), Subject = as.factor(long$Subject), Age = as.numeric(long$Age), Task= as.factor(long$Task),
                    meanFC = as.numeric(long$meanFC))

levels(network.df$Network)
#[1] "Auditory"              "Cingulo-Opercular"     "Default"               "Dorsal_Attention "     "Frontoparietal"       
#[6] "Language"              "Posterior_Multimodal " "Somatomotor"           "Visual1"               "Visual2"     
network.df = network.df[network.df$Network %in% c("Auditory", "Language", "Posterior_Multimodal ", "Default", "Dorsal_Attention", "Visual1", "Visual2"), ]
head(network.df)
tail(network.df)
require(plyr)

# Calculate Standard Error Bars
std.error <- function(x, na.rm = T) {
  sqrt(var(x, na.rm = na.rm)/length(x[complete.cases(x)]))
}

library(plotrix)
#std.error(x,na.rm)

# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(network.df, .(Subject, Network, Task, Age), summarise,
                     "MeanFC" = mean(meanFC))
head(mean.bySubj, 44)

## calculate grand means and SE of the mean
grand.means <- ddply(mean.bySubj, .(Network, Task, Age), summarise,
                     "FC" = mean(MeanFC),
                     "se" = std.error(MeanFC))
head(grand.means)
grand.means
levels(grand.means$Age)

library(ggplot2)
# get the limits for the error bars
grand.means$lower = grand.means$FC + grand.means$se
grand.means$upper = grand.means$FC - grand.means$se


pd <- position_dodge(width = 0) # move them .2 to the left and right

gbase  = ggplot(grand.means, aes(y=FC, colour=Network)) + geom_line(size=0.8) + 
  geom_errorbar(aes(ymin=lower, ymax=upper), position=pd, width=.2, size=0.8) + 
  coord_cartesian(ylim=c(-0.5,0.6)) + scale_x_continuous(limits = c(5,18),breaks=scales::pretty_breaks(n=8)) +
  geom_point(position=pd, size=2) + facet_grid(Task~ .) 
gline = gbase + geom_line(position=pd) + aes(x=Age)
gline

png("fc_byAgeGroup_n157_withNetworks_FINAL.png", width = 10, height = 12, units = 'in', res = 300)
gline
dev.off()






#---------------------------------------------------------------
#------------ LINEPLOT with Mean FC for Language Net -----------
#---------------------------------------------------------------
FC.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
head(FC.byAge)
library(reshape2)
long = melt(FC.byAge, measure.vars = c("FCRest", "FCMovie", "FCDifference") )
colnames(long)[colnames(long)=="variable"] <- "Task"
colnames(long)[colnames(long)=="value"] <- "meanFC"
head(long)

# Select Language Network
df.Language = long[ which(long$Network=="Language"),]
tail(df.Language)

# Parcel Plot
lang.parcels = data.frame(Area = as.factor(df.Language$Parcel), Subject = as.factor(df.Language$Subject), Age = as.numeric(df.Language$Age), Task= as.factor(df.Language$Task),
                        meanFC = as.numeric(df.Language$meanFC))

lang.parcels$Area = droplevels(lang.parcels$Area)
levels(lang.parcels$Area)
# "Language_1 "  "Language_10 " "Language_11 " "Language_12 " "Language_18 " "Language_20 " "Language_21 " "Language_5 "  "Language_6 "  "Language_7 "  "Language-8 " 


#lang.parcels = lang.parcels[lang.parcels$Area %in% c("Language_1 ", "Language_5 ", "Language_6 ", "Language_7 ", "Language_8 "), ]
#lang.parcels = lang.parcels[lang.parcels$Area %in% c("Language_11 ", "Language_12 ", "Language_18 ", "Language_20 ", "Language_21 "), ]

library(plotrix)
head(lang.parcels)
#std.error(x,na.rm)

# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(lang.parcels, .(Subject, Area, Task, Age), summarise,
                     "MeanFC" = mean(meanFC))
head(mean.bySubj, 44)

## calculate grand means and SE of the mean
grand.means <- ddply(mean.bySubj, .(Area, Task, Age), summarise,
                     "FC" = mean(MeanFC),
                     "se" = std.error(MeanFC))
head(grand.means)
grand.means

library(ggplot2)
# get the limits for the error bars
grand.means$lower = grand.means$FC + grand.means$se
grand.means$upper = grand.means$FC - grand.means$se


pd <- position_dodge(width = 0) # move them .2 to the left and right

gbase  = ggplot(grand.means, aes(y=FC, colour=Area)) + geom_line(size=0.8) + 
  geom_errorbar(aes(ymin=lower, ymax=upper), position=pd, width=.2, size=0.8) + 
  coord_cartesian(ylim=c(-0.1,0.5)) + scale_x_continuous(limits = c(5,18),breaks=scales::pretty_breaks(n=8)) +
  geom_point(position=pd, size=2) + facet_grid(Task~ .) 
gline = gbase + geom_line(position=pd) + aes(x=Age)
gline

png("fc_byAgeGroup_n157_LangNet_set2_FINAL.png", width = 10, height = 10, units = 'in', res = 300)
gline
dev.off()






#---------------------------------------------------------------
#------------ LINEPLOT with Mean FC for Language Net -----------
#---------------------------------------------------------------

# ----------- INDIVIDUAL PLOTS PER PARCEL -------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
FC.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
head(FC.byAge)
library(reshape2)
long = melt(FC.byAge, measure.vars = c("FCRest", "FCMovie", "FCDifference") )
colnames(long)[colnames(long)=="variable"] <- "Task"
colnames(long)[colnames(long)=="value"] <- "meanFC"
head(long)

# Select Language Network and only FCDifference
df.Language = long[ which(long$Network=="Language" & long$Task=="FCDifference"),]
tail(df.Language)

# Parcel Plot
lang.parcels = data.frame(Area = as.factor(df.Language$Parcel), Subject = as.factor(df.Language$Subject), Age = as.numeric(df.Language$Age), Task= as.factor(df.Language$Task),
                          meanFC = as.numeric(df.Language$meanFC))

lang.parcels$Area = droplevels(lang.parcels$Area)
levels(lang.parcels$Area)
# "Language_1 "  "Language_10 " "Language_11 " "Language_12 " "Language_18 " "Language_20 " "Language_21 " "Language_5 "  "Language_6 "  "Language_7 "  "Language-8 " 


#lang.parcels = lang.parcels[lang.parcels$Area %in% c("Language_1 ", "Language_5 ", "Language_6 ", "Language_7 ", "Language_8 "), ]
#lang.parcels = lang.parcels[lang.parcels$Area %in% c("Language_11 ", "Language_12 ", "Language_18 ", "Language_20 ", "Language_21 "), ]

library(plotrix)
head(lang.parcels)
#std.error(x,na.rm)

library(plyr)
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(lang.parcels, .(Subject, Area, Task, Age), summarise,
                     "MeanFC" = mean(meanFC))
head(mean.bySubj, 44)

## calculate grand means and SE of the mean
grand.means <- ddply(mean.bySubj, .(Area, Task, Age), summarise,
                     "FC" = mean(MeanFC),
                     "se" = std.error(MeanFC))
head(grand.means)
grand.means

library(ggplot2)
# get the limits for the error bars
grand.means$lower = grand.means$FC + grand.means$se
grand.means$upper = grand.means$FC - grand.means$se


pd <- position_dodge(width = 0) # move them .2 to the left and right

gbase  = ggplot(grand.means, aes(y=FC, colour=Area)) + geom_line(size=0.8) + 
  geom_errorbar(aes(ymin=lower, ymax=upper), position=pd, width=.2, size=0.8) + theme_classic() +
  scale_y_continuous(limits = c(0,0.8),breaks=scales::pretty_breaks(n=4)) +
  scale_x_continuous(limits = c(5,17),breaks=scales::pretty_breaks(n=9)) +
  geom_point(position=pd, size=2) + facet_grid(Area~ .) 
gline = gbase + geom_line(position=pd) + aes(x=Age)
gline

png("fc_byAgeGroup_n157_LangNet_byArea.png", width = 5, height = 7, units = 'in', res = 300)
gline
dev.off()



#---------------------------------------------------------------
#------------ LINEPLOT with Mean FC for PMM Net -----------
#---------------------------------------------------------------

# ----------- INDIVIDUAL PLOTS PER PARCEL -------------
FC.byAge <- read.csv("fc_byAgeGroup_n157_withNetworks_FINAL.csv", header=TRUE)
head(FC.byAge)
library(reshape2)
long = melt(FC.byAge, measure.vars = c("FCRest", "FCMovie", "FCDifference") )
colnames(long)[colnames(long)=="variable"] <- "Task"
colnames(long)[colnames(long)=="value"] <- "meanFC"
head(long)

# Select Language Network and only FCDifference
df.PMM = long[ which(long$Network=="Posterior_Multimodal " & long$Task=="FCDifference"),]
tail(df.PMM)

# Parcel Plot
pmm.parcels = data.frame(Area = as.factor(df.PMM$Parcel), Subject = as.factor(df.PMM$Subject), Age = as.numeric(df.PMM$Age), Task= as.factor(df.PMM$Task),
                          meanFC = as.numeric(df.PMM$meanFC))

pmm.parcels$Area = droplevels(pmm.parcels$Area)
levels(pmm.parcels$Area)
#[1] "Posterior"               "Posterior_Multimodal "   "Posterior_Multimodal_1 " "Posterior_Multimodal_2 " "Posterior_Multimodal_3 " "Posterior_Multimodal_4 "
#[7] "Posterior_Multimodal_6 "

#lang.parcels = lang.parcels[lang.parcels$Area %in% c("Language_1 ", "Language_5 ", "Language_6 ", "Language_7 ", "Language_8 "), ]
#lang.parcels = lang.parcels[lang.parcels$Area %in% c("Language_11 ", "Language_12 ", "Language_18 ", "Language_20 ", "Language_21 "), ]

library(plotrix)
head(pmm.parcels)
#std.error(x,na.rm)

# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.bySubj <- ddply(pmm.parcels, .(Subject, Area, Task, Age), summarise,
                     "MeanFC" = mean(meanFC))
head(mean.bySubj, 44)

## calculate grand means and SE of the mean
grand.means <- ddply(mean.bySubj, .(Area, Task, Age), summarise,
                     "FC" = mean(MeanFC),
                     "se" = std.error(MeanFC))
head(grand.means)
grand.means

library(ggplot2)
# get the limits for the error bars
grand.means$lower = grand.means$FC + grand.means$se
grand.means$upper = grand.means$FC - grand.means$se


pd <- position_dodge(width = 0) # move them .2 to the left and right

gbase  = ggplot(grand.means, aes(y=FC, colour=Area)) + geom_line(size=0.8) + 
  geom_errorbar(aes(ymin=lower, ymax=upper), position=pd, width=.2, size=0.8) + theme_classic() +
  scale_y_continuous(limits = c(-0.3,1),breaks=scales::pretty_breaks(n=4)) +
  scale_x_continuous(limits = c(5,17),breaks=scales::pretty_breaks(n=9)) +
  geom_point(position=pd, size=2) + facet_grid(Area~ .) 
gline = gbase + geom_line(position=pd) + aes(x=Age)
gline

png("fc_byAgeGroup_n157_pmmNet_byArea.png", width = 5, height = 5, units = 'in', res = 300)
gline
dev.off()







#--------------------- OLD CODE ---------------------
# -----Heatmap

### Using Edge on X axis
library(tidyr)
library(gplots)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
means.long <- read.csv("fc_edges_movie1_rest1__n157_groupMeans_substraction_long.csv", header=TRUE)
head(means.long)
sapply(means.long, class)
means.long$Group = as.factor(age.means$Group)
str(means.long)

means.wide = means.long %>% spread(Edge, FCSubstraction, convert = FALSE)
write.csv(means.wide, file ="means.wide_edge.csv")
str(means.wide)

heatmap.2(as.matrix(means.wide[, -1]), scale="column", col = cm.colors(256), Rowv=FALSE, Colv=FALSE)

heatmap(as.matrix(means.wide[, -1]), scale="column", col = cm.colors(256))
heatmap(as.matrix(means.wide[, -1]), scale="column", col = terrain.colors(256))

library(RColorBrewer)
coul = colorRampPalette(brewer.pal(8, "PiYG"))(25)
heatmap(as.matrix(means.wide[, -1]), col = coul)


### Using age on x axis
library(gplots)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
means.long <- read.csv("fc_edges_movie1_rest1__n157_groupMeans_substraction_long.csv", header=TRUE)
head(means.long)
sapply(means.long, class)
means.long$Group = as.factor(age.means$Group)
str(means.long)

means.wide = means.long %>% spread(Group, FCSubstraction, convert = FALSE)
write.csv(means.wide, file ="means.wide_age.csv")
str(means.wide)

heatmap.2(as.matrix(means.wide[, -1]), scale="column", col = cm.colors(256), Rowv=FALSE, Colv=FALSE)
heatmap(as.matrix(means.wide[, -1]), scale="column", col = terrain.colors(256))

library(RColorBrewer)
coul = colorRampPalette(brewer.pal(8, "PiYG"))(25)
heatmap(as.matrix(means.wide[, -1]), col = coul)


str(means.wide)
means.wide$Group = factor(x,levels(x)[c(4,5,1:3)])


# ----------------
# Transpose matrix
# ----------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_rest1_pconn")
fc.edges <- read.csv("fc_edges_rest1__n157_nontransposed.csv", header=FALSE)
fc.edges.transposed = t(fc.edges)
write.csv(fc.edges.transposed, file="fc_edges_rest1__n157_transposed.csv")

#---------------------------------------------------------------
#- Brain Maps: Means for movie-rest substractions (Group level)-
#---------------------------------------------------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
nodes.movie <- read.csv("fc_edges_movie1__n157_transposed.csv", header=TRUE)
nodes.rest <- read.csv("fc_edges_rest1__n157_transposed.csv", header=TRUE)

nodes.movie %<>% mutate_if(is.factor,as.numeric)
nodes.rest %<>% mutate_if(is.factor,as.numeric)

nodes.movie = subset(nodes.movie, select = -c(1:3))
nodes.rest = subset(nodes.rest, select = -c(1:3))
nodes.substraction = nodes.movie - nodes.rest

write.csv(nodes.substraction, file = "fc_edges_movie1_rest1__n157_transposed_substraction.csv")

#---------------------------------------------------------------
#------ Age Group Means and do Movie-Rest Substractions --------
#---------------------------------------------------------------
library(dplyr)
library(tidyr)
# Movie 1
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_movie1_pconn")
fc.edges <- read.csv("fc_edges_movie1__n157_transposed.csv", header=TRUE)
fc.edges = fc.edges[ , apply(fc.edges, 2, function(x) !any(is.na(x)))]

fc.edges$Group = as.factor(fc.edges$Group)
sapply(fc.edges, class)
#means.V1 = aggregate(V1 ~ Group, fc.edges, mean)

means.all = aggregate(. ~ Group, fc.edges, mean)
write.csv(means.all, file = "fc_edges_movie1__n157_transposed_groupMeans.csv")


# Rest 1
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_rest1_pconn")
fc.edges <- read.csv("fc_edges_rest1__n157_transposed.csv", header=TRUE)
fc.edges = fc.edges[ , apply(fc.edges, 2, function(x) !any(is.na(x)))]; fc.edges$Group = as.factor(fc.edges$Group)

means.all = aggregate(. ~ Group, fc.edges, mean)
write.csv(means.all, file = "fc_edges_rest1__n157_transposed_groupMeans.csv")


# Movie-Rest Substractions: 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_rest1_pconn")
group.means.rest <- read.csv("fc_edges_rest1__n157_transposed_groupMeans.csv", header=TRUE)
meansLong.rest <- gather(group.means.rest, Edge, FC, V1:V687, factor_key=TRUE)

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_movie1_pconn")
group.means.movie <- read.csv("fc_edges_movie1__n157_transposed_groupMeans.csv", header=TRUE)
meansLong.movie <- gather(group.means.movie, Edge, FC, V1:V687, factor_key=TRUE)

FCmean.all = cbind(meansLong.rest, meansLong.movie)

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
write.csv(FCmean.all, file = "FCmean.all.csv")



#--------------------- OTHER SETTINGS -----------------
# 2: Rcolorbrewer palette
coul = colorRampPalette(brewer.pal(8, "PiYG"))(25)
heatmap(data, scale="column", col = coul)


my_group=as.numeric(as.factor(substr(rownames(data), 1 , 1)))
my_col=brewer.pal(9, "Set1")[my_group]
heatmap(data, Colv = NA, Rowv = NA, scale="column" , RowSideColors=my_col   )


