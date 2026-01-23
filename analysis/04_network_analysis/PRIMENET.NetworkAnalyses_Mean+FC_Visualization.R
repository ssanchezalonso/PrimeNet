#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
library(ggplot2)
library(extrafont)
require(plyr)
library(ggplot2)
library(ggsignif)


#---------------------------------------------------------------
#-------------- BARPLOTS with Mean FC by Network ---------------
#---------------------------------------------------------------
# Age group not included yet

#--- Bar Plots with Mean FC per Network -------
# Note that with this code you cannot produce SE bars because you have averaged across edges and then averaged by network 
# You could create SE bard per edge, but that is not what you want
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
meanFC.networks <- read.csv("rest_movie_n157_meanFC_byNetwork.csv", header=T)
head(meanFC.networks)
str(meanFC.networks)
sapply(meanFC.networks, class)

meanFC.networks$Task = factor(meanFC.networks$Task, levels=c("rest", "movie", "movie-rest"))
levels(meanFC.networks$Task)

# - Calculate Grand Means
grand.means <- ddply(meanFC.networks, .(Network, Task), summarise,
                     "FCMean" = mean(FC))
grand.means

levels(grand.means$Network)
# "Auditory"  #FF3BF3   "Cingulo-Opercular"  #B700AC  "Default"  #FF0011      "Dorsal-Attention" #00FF00    "Frontoparietal"   #FEFF00   
# "Language"   #00A3A2   "Posterior-Multimodal" #CB673A "Somatomotor"  #00E4E2   "Visual1" #2D10FF     "Visual2" #7A00FD             


# get the limits for the error bars
#limits <- aes(ymax = grand.means$FCMean + grand.means$se, ymin = grand.means$FCMean - grand.means$se)
#head(limits)


# create the graph 
#library(viridis)
p <- ggplot(grand.means, aes(Task, FCMean, fill=Network)) 

p
dodge <- position_dodge(width=0.9)
#p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge") 
p = p + geom_bar(aes(fill=Network), width=0.7, position=dodge, stat="identity", colour="black") + theme_classic() + 
  labs(x = "Condition", y = "Mean FC", fill = "Network" ) + #coord_cartesian(ylim=c(1,5)) 
  theme(axis.title.x = element_text(size=28, face="bold", vjust=-0.45,family="Arial")) +
  theme(axis.text.x = element_text(size=25,vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=25, vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=21,vjust=1,family="Arial")) +
  theme(legend.text = element_text(size=21,vjust=1,family="Arial")) +
  theme(legend.title = element_text(size=25, face="bold", vjust=1,family="Arial"), legend.position="top") + 
  scale_fill_manual(values = c("#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"))

#scale_fill_viridis_d(option="inferno", direction = 1)
#scale_fill_brewer(palette="Blues")

p

png("MainFC_by_Network.png", width = 18, height = 6, units = 'in', res = 300)
p
dev.off()



#---------------------------------------------------------------
#---------- Calculate Mean FC by Network -----------------------
#---------------------------------------------------------------
# -------------- Movie 1  -------------- 
#--- Mask movie/rest scans and Calculate per subject Mean ----
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
#subject.names = c("NDARAE012DGA", "NDARAG340ERT", "NDARAV610EY3", "NDARBE123PWH", "NDARBG188RA5", "NDARBK082PDD", "NDARBK638HLZ", "NDARBU928LV0", "NDARCA153NKE", "NDARCA690EBC", "NDARCF052AE0", "NDARCG159AAP", "NDARCG808HDJ", "NDARCL590LPD", "NDARCM135DVC", "NDARCM302VJ1", "NDARCR582GKJ", "NDARCU118LMX", "NDARCW933FD5", "NDARCW963FP9", "NDARDC704GKW", "NDARDH086ZKK", "NDARDL511UND", "NDARDR067YMC", "NDARDV245WJG", "NDARDY150ZP9", "NDAREC964CRA", "NDAREE675XRY", "NDAREK801BPB", "NDARFG851ZNZ", "NDARFM619GTV", "NDARFM749LF3", "NDARFV780ABD", "NDARFW972KFQ", "NDARFY009MNL", "NDARGB000CW8", "NDARGB441VVD", "NDARGE536BGD", "NDARGJ395FKP", "NDARGK041TPB", "NDARGL800LDW", "NDARGM196JMM", "NDARGX443CEU", "NDARGZ038DRL", "NDARHB764VZ2", "NDARHC825ZFZ", "NDARHD931FNA", "NDARHR372GJ7", "NDARHU896TWV", "NDARHW270BD0", "NDARHX963YU1", "NDARJC010YYF", "NDARJE686DJL", "NDARJF517HC8", "NDARJL303FKR", "NDARJP444DZM", "NDARJV268PNW", "NDARJV377HG4", "NDARJX258XF0", "NDARJZ679KXJ", "NDARKF909WM5", "NDARKN509RP9", "NDARKP815KPZ", "NDARKY667THK", "NDARLF446MT5", "NDARLL720BGU", "NDARLM196YRG", "NDARLR030EW6", "NDARLY483UNZ", "NDARLZ701LJ3", "NDARMA449JDZ", "NDARMA449YB6", "NDARMH249AWF", "NDARMK825WAX", "NDARMM137PT6", "NDARMT784NED", "NDARMU053YEU", "NDARMV319CAT", "NDARMV605LGH", "NDARMW178UDD", "NDARND348HB3", "NDARNE758RD6", "NDARNF873FCV", "NDARNH147WGN", "NDARNL134VF0", "NDARNR734JZH", "NDARNT541VT2", "NDARPC817XZ5", "NDARPE056ACA", "NDARPF937BDQ", "NDARPL215MTH", "NDARPW577WJ7", "NDARPW786GC4", "NDARRC295CHW", "NDARRD326KB9", "NDARRG199RU4", "NDARRJ989YPA", "NDARRK213WCF", "NDARRK882CLT", "NDARRP818DWL", "NDARRU979UBW", "NDARRV480PU1", "NDARRW680PHD", "NDARRW940BL6", "NDARRY006EMB", "NDARRY280KNW", "NDARTE785ZMJ", "NDARTG679NKQ", "NDARTH473LF8", "NDARTK933KL9", "NDARTU777GVV", "NDARTW889JN9", "NDARTX659HAF", "NDARUC851WHU", "NDARUG323DM3", "NDARUJ779NM0", "NDARUL456EER", "NDARUM791WPF", "NDARUP249AMD", "NDARUR987CDM", "NDARUT470BM4", "NDARUV041YCY", "NDARUW816MP3", "NDARVB151GXF", "NDARVC195NLH", "NDARVC711ZK0", "NDARVT488RXJ", "NDARWA622HHZ", "NDARWG798MJG", "NDARWH725TXP", "NDARWN523GVF", "NDARWP595TE6", "NDARWR247CE1", "NDARWR678HLF", "NDARXB692PXC", "NDARXD502MC1", "NDARXE193CZ1", "NDARXF203DCD", "NDARXH597ML1", "NDARXR346UT5", "NDARXR637JER", "NDARXU018RGY", "NDARXV294YRJ", "NDARXY532ZTT", "NDARXZ902NFM", "NDARYA503XVQ", "NDARYA955CY1", "NDARYH697TPA", "NDARYL124VM6", "NDARYL758JGG", "NDARYM277DEA", "NDARYR829KD8", "NDARYU120NDA", "NDARZE963MEU", "NDARZJ016GL0", "NDARZM903TNL", "NDARZW930MF2")
subject.names = c("NDARAG340ERT", "NDARAV610EY3", "NDARBE123PWH", "NDARBK082PDD", "NDARCA690EBC", "NDARCF052AE0", "NDARCG159AAP", "NDARCG808HDJ", "NDARCL590LPD", "NDARCM302VJ1", "NDARCR582GKJ", "NDARCW933FD5", "NDARCW963FP9", "NDARDH086ZKK", "NDARDL511UND", "NDARDY150ZP9", "NDAREC964CRA", "NDAREE675XRY", "NDARFG851ZNZ", "NDARFM619GTV", "NDARFM749LF3", "NDARFV780ABD", "NDARFW972KFQ", "NDARFY009MNL", "NDARGB441VVD", "NDARGE536BGD", "NDARGJ395FKP", "NDARGK041TPB", "NDARGL800LDW", "NDARGM196JMM", "NDARHD931FNA", "NDARHR372GJ7", "NDARHU896TWV", "NDARHW270BD0", "NDARHX963YU1", "NDARJC010YYF", "NDARJE686DJL", "NDARJF517HC8", "NDARJL303FKR", "NDARJV268PNW", "NDARJV377HG4", "NDARJZ679KXJ", "NDARKF909WM5", "NDARKP815KPZ", "NDARKY667THK", "NDARLF446MT5", "NDARLL720BGU", "NDARLM196YRG", "NDARLR030EW6", "NDARLY483UNZ", "NDARLZ701LJ3", "NDARMA449JDZ", "NDARMA449YB6", "NDARMH249AWF", "NDARMK825WAX", "NDARMM137PT6", "NDARMT784NED", "NDARMV319CAT", "NDARMV605LGH", "NDARMW178UDD", "NDARND348HB3", "NDARNE758RD6", "NDARNF873FCV", "NDARNH147WGN", "NDARNL134VF0", "NDARNR734JZH", "NDARNT541VT2", "NDARPC817XZ5", "NDARPE056ACA", "NDARPF937BDQ", "NDARPL215MTH", "NDARPW577WJ7", "NDARPW786GC4", "NDARRC295CHW", "NDARRG199RU4", "NDARRJ989YPA", "NDARRK213WCF", "NDARRK882CLT", "NDARRP818DWL", "NDARRU979UBW", "NDARRV480PU1", "NDARRW680PHD", "NDARRW940BL6", "NDARRY280KNW", "NDARTE785ZMJ", "NDARTG679NKQ", "NDARTH473LF8", "NDARTU777GVV", "NDARTX659HAF", "NDARUC851WHU", "NDARUJ779NM0", "NDARUL456EER", "NDARUM791WPF", "NDARUP249AMD", "NDARUR987CDM", "NDARUT470BM4", "NDARUV041YCY", "NDARUW816MP3", "NDARVC195NLH", "NDARVC711ZK0", "NDARWA622HHZ", "NDARWG798MJG", "NDARWN523GVF", "NDARWP595TE6", "NDARWR247CE1", "NDARWR678HLF", "NDARXB692PXC", "NDARXE193CZ1", "NDARXF203DCD", "NDARXH597ML1", "NDARXR346UT5", "NDARXR637JER", "NDARXU018RGY", "NDARXV294YRJ", "NDARXY532ZTT", "NDARXZ902NFM", "NDARYA503XVQ", "NDARYA955CY1", "NDARYH697TPA", "NDARYL758JGG", "NDARYM277DEA", "NDARYU120NDA", "NDARZE963MEU", "NDARZJ016GL0", "NDARZM903TNL", "NDARZW930MF2")
no.sub <- length(subject.names); subject = 1

# setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_movie1_pconn")
setwd("/Users/ss2569/Desktop/bolds1-6_FD020")
fc.edges <-matrix(0, nrow=718, ncol=no.sub)
pb <- txtProgressBar(0, length(subject.names), style = 3) 
lower_mat <- matrix(0,nrow=257403)

for (name in subject.names){
  setTxtProgressBar(pb, subject)
  pconn_mat = paste(name, "_scrub020_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
  pconn <- read.csv(pconn_mat, header=FALSE, sep="\t"); pconn = as.matrix(pconn)
  pconn_sig<-matrix(0,nrow=718,ncol=718)
  pconn_sig<-ifelse(mask==1,pconn,0)
  write.table(pconn_sig, paste0("pconn_sig___",name, "_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  for (i in 1:ncol(pconn_sig)){
    sum.edges = sum(pconn_sig[i,]); num.edges <- sum(pconn_sig[i,]!=0)
    mean.fc <- sum.edges/num.edges
    fc.edges[i,subject] <- mean.fc
  }
  subject = subject + 1
  write.table(fc.edges, paste0("fc_byParcel_movie1__n", no.sub, ".csv"), row.names=FALSE, col.names=FALSE, sep=",")
}
close(pb)


# -------------- Rest -------------- 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
#subject.names = c("NDARAE012DGA", "NDARAG340ERT", "NDARAV610EY3", "NDARBE123PWH", "NDARBG188RA5", "NDARBK082PDD", "NDARBK638HLZ", "NDARBU928LV0", "NDARCA153NKE", "NDARCA690EBC", "NDARCF052AE0", "NDARCG159AAP", "NDARCG808HDJ", "NDARCL590LPD", "NDARCM135DVC", "NDARCM302VJ1", "NDARCR582GKJ", "NDARCU118LMX", "NDARCW933FD5", "NDARCW963FP9", "NDARDC704GKW", "NDARDH086ZKK", "NDARDL511UND", "NDARDR067YMC", "NDARDV245WJG", "NDARDY150ZP9", "NDAREC964CRA", "NDAREE675XRY", "NDAREK801BPB", "NDARFG851ZNZ", "NDARFM619GTV", "NDARFM749LF3", "NDARFV780ABD", "NDARFW972KFQ", "NDARFY009MNL", "NDARGB000CW8", "NDARGB441VVD", "NDARGE536BGD", "NDARGJ395FKP", "NDARGK041TPB", "NDARGL800LDW", "NDARGM196JMM", "NDARGX443CEU", "NDARGZ038DRL", "NDARHB764VZ2", "NDARHC825ZFZ", "NDARHD931FNA", "NDARHR372GJ7", "NDARHU896TWV", "NDARHW270BD0", "NDARHX963YU1", "NDARJC010YYF", "NDARJE686DJL", "NDARJF517HC8", "NDARJL303FKR", "NDARJP444DZM", "NDARJV268PNW", "NDARJV377HG4", "NDARJX258XF0", "NDARJZ679KXJ", "NDARKF909WM5", "NDARKN509RP9", "NDARKP815KPZ", "NDARKY667THK", "NDARLF446MT5", "NDARLL720BGU", "NDARLM196YRG", "NDARLR030EW6", "NDARLY483UNZ", "NDARLZ701LJ3", "NDARMA449JDZ", "NDARMA449YB6", "NDARMH249AWF", "NDARMK825WAX", "NDARMM137PT6", "NDARMT784NED", "NDARMU053YEU", "NDARMV319CAT", "NDARMV605LGH", "NDARMW178UDD", "NDARND348HB3", "NDARNE758RD6", "NDARNF873FCV", "NDARNH147WGN", "NDARNL134VF0", "NDARNR734JZH", "NDARNT541VT2", "NDARPC817XZ5", "NDARPE056ACA", "NDARPF937BDQ", "NDARPL215MTH", "NDARPW577WJ7", "NDARPW786GC4", "NDARRC295CHW", "NDARRD326KB9", "NDARRG199RU4", "NDARRJ989YPA", "NDARRK213WCF", "NDARRK882CLT", "NDARRP818DWL", "NDARRU979UBW", "NDARRV480PU1", "NDARRW680PHD", "NDARRW940BL6", "NDARRY006EMB", "NDARRY280KNW", "NDARTE785ZMJ", "NDARTG679NKQ", "NDARTH473LF8", "NDARTK933KL9", "NDARTU777GVV", "NDARTW889JN9", "NDARTX659HAF", "NDARUC851WHU", "NDARUG323DM3", "NDARUJ779NM0", "NDARUL456EER", "NDARUM791WPF", "NDARUP249AMD", "NDARUR987CDM", "NDARUT470BM4", "NDARUV041YCY", "NDARUW816MP3", "NDARVB151GXF", "NDARVC195NLH", "NDARVC711ZK0", "NDARVT488RXJ", "NDARWA622HHZ", "NDARWG798MJG", "NDARWH725TXP", "NDARWN523GVF", "NDARWP595TE6", "NDARWR247CE1", "NDARWR678HLF", "NDARXB692PXC", "NDARXD502MC1", "NDARXE193CZ1", "NDARXF203DCD", "NDARXH597ML1", "NDARXR346UT5", "NDARXR637JER", "NDARXU018RGY", "NDARXV294YRJ", "NDARXY532ZTT", "NDARXZ902NFM", "NDARYA503XVQ", "NDARYA955CY1", "NDARYH697TPA", "NDARYL124VM6", "NDARYL758JGG", "NDARYM277DEA", "NDARYR829KD8", "NDARYU120NDA", "NDARZE963MEU", "NDARZJ016GL0", "NDARZM903TNL", "NDARZW930MF2")
subject.names = c("NDARAG340ERT", "NDARAV610EY3", "NDARBE123PWH", "NDARBK082PDD", "NDARCA690EBC", "NDARCF052AE0", "NDARCG159AAP", "NDARCG808HDJ", "NDARCL590LPD", "NDARCM302VJ1", "NDARCR582GKJ", "NDARCW933FD5", "NDARCW963FP9", "NDARDH086ZKK", "NDARDL511UND", "NDARDY150ZP9", "NDAREC964CRA", "NDAREE675XRY", "NDARFG851ZNZ", "NDARFM619GTV", "NDARFM749LF3", "NDARFV780ABD", "NDARFW972KFQ", "NDARFY009MNL", "NDARGB441VVD", "NDARGE536BGD", "NDARGJ395FKP", "NDARGK041TPB", "NDARGL800LDW", "NDARGM196JMM", "NDARHD931FNA", "NDARHR372GJ7", "NDARHU896TWV", "NDARHW270BD0", "NDARHX963YU1", "NDARJC010YYF", "NDARJE686DJL", "NDARJF517HC8", "NDARJL303FKR", "NDARJV268PNW", "NDARJV377HG4", "NDARJZ679KXJ", "NDARKF909WM5", "NDARKP815KPZ", "NDARKY667THK", "NDARLF446MT5", "NDARLL720BGU", "NDARLM196YRG", "NDARLR030EW6", "NDARLY483UNZ", "NDARLZ701LJ3", "NDARMA449JDZ", "NDARMA449YB6", "NDARMH249AWF", "NDARMK825WAX", "NDARMM137PT6", "NDARMT784NED", "NDARMV319CAT", "NDARMV605LGH", "NDARMW178UDD", "NDARND348HB3", "NDARNE758RD6", "NDARNF873FCV", "NDARNH147WGN", "NDARNL134VF0", "NDARNR734JZH", "NDARNT541VT2", "NDARPC817XZ5", "NDARPE056ACA", "NDARPF937BDQ", "NDARPL215MTH", "NDARPW577WJ7", "NDARPW786GC4", "NDARRC295CHW", "NDARRG199RU4", "NDARRJ989YPA", "NDARRK213WCF", "NDARRK882CLT", "NDARRP818DWL", "NDARRU979UBW", "NDARRV480PU1", "NDARRW680PHD", "NDARRW940BL6", "NDARRY280KNW", "NDARTE785ZMJ", "NDARTG679NKQ", "NDARTH473LF8", "NDARTU777GVV", "NDARTX659HAF", "NDARUC851WHU", "NDARUJ779NM0", "NDARUL456EER", "NDARUM791WPF", "NDARUP249AMD", "NDARUR987CDM", "NDARUT470BM4", "NDARUV041YCY", "NDARUW816MP3", "NDARVC195NLH", "NDARVC711ZK0", "NDARWA622HHZ", "NDARWG798MJG", "NDARWN523GVF", "NDARWP595TE6", "NDARWR247CE1", "NDARWR678HLF", "NDARXB692PXC", "NDARXE193CZ1", "NDARXF203DCD", "NDARXH597ML1", "NDARXR346UT5", "NDARXR637JER", "NDARXU018RGY", "NDARXV294YRJ", "NDARXY532ZTT", "NDARXZ902NFM", "NDARYA503XVQ", "NDARYA955CY1", "NDARYH697TPA", "NDARYL758JGG", "NDARYM277DEA", "NDARYU120NDA", "NDARZE963MEU", "NDARZJ016GL0", "NDARZM903TNL", "NDARZW930MF2")
no.sub <- length(subject.names); subject = 1

#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_rest1_pconn")
setwd("/Users/ss2569/Desktop/bolds1-6_FD020")
fc.edges <-matrix(0, nrow=718, ncol=no.sub)
pb <- txtProgressBar(0, length(subject.names), style = 3) 


for (name in subject.names){
  setTxtProgressBar(pb, subject)
  pconn_mat = paste(name, "_scrub020_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
  pconn <- read.csv(pconn_mat, header=FALSE, sep="\t"); pconn = as.matrix(pconn)
  pconn_sig<-matrix(0,nrow=718,ncol=718)
  pconn_sig<-ifelse(mask==1,pconn,0)
  write.table(pconn_sig, paste0("pconn_sig___",name, "_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  for (i in 1:ncol(pconn_sig)){
    sum.edges = sum(pconn_sig[i,]); num.edges <- sum(pconn_sig[i,]!=0)
    mean.fc <- sum.edges/num.edges
    fc.edges[i,subject] <- mean.fc
  }
  subject = subject + 1
  write.table(fc.edges, paste0("fc_byParcel_rest1__n", no.sub, ".csv"), row.names=FALSE, col.names=FALSE, sep=",")
}
close(pb)


# -------------- Difference  -------------- 
# -- Mask FD=0.50
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0

# -- Mask FD=0.20
# setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis_review/model_PRIMENET_NI_Review_FD020/pmats_term2")
# mask <- read.csv("pmask_FD0.20_term2_sum_1001iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0

subject.names = c("NDARAE012DGA", "NDARAG340ERT", "NDARAV610EY3", "NDARBE123PWH", "NDARBG188RA5", "NDARBK082PDD", "NDARBK638HLZ", "NDARBU928LV0", "NDARCA153NKE", "NDARCA690EBC", "NDARCF052AE0", "NDARCG159AAP", "NDARCG808HDJ", "NDARCL590LPD", "NDARCM135DVC", "NDARCM302VJ1", "NDARCR582GKJ", "NDARCU118LMX", "NDARCW933FD5", "NDARCW963FP9", "NDARDC704GKW", "NDARDH086ZKK", "NDARDL511UND", "NDARDR067YMC", "NDARDV245WJG", "NDARDY150ZP9", "NDAREC964CRA", "NDAREE675XRY", "NDAREK801BPB", "NDARFG851ZNZ", "NDARFM619GTV", "NDARFM749LF3", "NDARFV780ABD", "NDARFW972KFQ", "NDARFY009MNL", "NDARGB000CW8", "NDARGB441VVD", "NDARGE536BGD", "NDARGJ395FKP", "NDARGK041TPB", "NDARGL800LDW", "NDARGM196JMM", "NDARGX443CEU", "NDARGZ038DRL", "NDARHB764VZ2", "NDARHC825ZFZ", "NDARHD931FNA", "NDARHR372GJ7", "NDARHU896TWV", "NDARHW270BD0", "NDARHX963YU1", "NDARJC010YYF", "NDARJE686DJL", "NDARJF517HC8", "NDARJL303FKR", "NDARJP444DZM", "NDARJV268PNW", "NDARJV377HG4", "NDARJX258XF0", "NDARJZ679KXJ", "NDARKF909WM5", "NDARKN509RP9", "NDARKP815KPZ", "NDARKY667THK", "NDARLF446MT5", "NDARLL720BGU", "NDARLM196YRG", "NDARLR030EW6", "NDARLY483UNZ", "NDARLZ701LJ3", "NDARMA449JDZ", "NDARMA449YB6", "NDARMH249AWF", "NDARMK825WAX", "NDARMM137PT6", "NDARMT784NED", "NDARMU053YEU", "NDARMV319CAT", "NDARMV605LGH", "NDARMW178UDD", "NDARND348HB3", "NDARNE758RD6", "NDARNF873FCV", "NDARNH147WGN", "NDARNL134VF0", "NDARNR734JZH", "NDARNT541VT2", "NDARPC817XZ5", "NDARPE056ACA", "NDARPF937BDQ", "NDARPL215MTH", "NDARPW577WJ7", "NDARPW786GC4", "NDARRC295CHW", "NDARRD326KB9", "NDARRG199RU4", "NDARRJ989YPA", "NDARRK213WCF", "NDARRK882CLT", "NDARRP818DWL", "NDARRU979UBW", "NDARRV480PU1", "NDARRW680PHD", "NDARRW940BL6", "NDARRY006EMB", "NDARRY280KNW", "NDARTE785ZMJ", "NDARTG679NKQ", "NDARTH473LF8", "NDARTK933KL9", "NDARTU777GVV", "NDARTW889JN9", "NDARTX659HAF", "NDARUC851WHU", "NDARUG323DM3", "NDARUJ779NM0", "NDARUL456EER", "NDARUM791WPF", "NDARUP249AMD", "NDARUR987CDM", "NDARUT470BM4", "NDARUV041YCY", "NDARUW816MP3", "NDARVB151GXF", "NDARVC195NLH", "NDARVC711ZK0", "NDARVT488RXJ", "NDARWA622HHZ", "NDARWG798MJG", "NDARWH725TXP", "NDARWN523GVF", "NDARWP595TE6", "NDARWR247CE1", "NDARWR678HLF", "NDARXB692PXC", "NDARXD502MC1", "NDARXE193CZ1", "NDARXF203DCD", "NDARXH597ML1", "NDARXR346UT5", "NDARXR637JER", "NDARXU018RGY", "NDARXV294YRJ", "NDARXY532ZTT", "NDARXZ902NFM", "NDARYA503XVQ", "NDARYA955CY1", "NDARYH697TPA", "NDARYL124VM6", "NDARYL758JGG", "NDARYM277DEA", "NDARYR829KD8", "NDARYU120NDA", "NDARZE963MEU", "NDARZJ016GL0", "NDARZM903TNL", "NDARZW930MF2")
#subject.names = c("NDARAG340ERT", "NDARAV610EY3", "NDARBE123PWH", "NDARBK082PDD", "NDARCA690EBC", "NDARCF052AE0", "NDARCG159AAP", "NDARCG808HDJ", "NDARCL590LPD", "NDARCM302VJ1", "NDARCR582GKJ", "NDARCW933FD5", "NDARCW963FP9", "NDARDH086ZKK", "NDARDL511UND", "NDARDY150ZP9", "NDAREC964CRA", "NDAREE675XRY", "NDARFG851ZNZ", "NDARFM619GTV", "NDARFM749LF3", "NDARFV780ABD", "NDARFW972KFQ", "NDARFY009MNL", "NDARGB441VVD", "NDARGE536BGD", "NDARGJ395FKP", "NDARGK041TPB", "NDARGL800LDW", "NDARGM196JMM", "NDARHD931FNA", "NDARHR372GJ7", "NDARHU896TWV", "NDARHW270BD0", "NDARHX963YU1", "NDARJC010YYF", "NDARJE686DJL", "NDARJF517HC8", "NDARJL303FKR", "NDARJV268PNW", "NDARJV377HG4", "NDARJZ679KXJ", "NDARKF909WM5", "NDARKP815KPZ", "NDARKY667THK", "NDARLF446MT5", "NDARLL720BGU", "NDARLM196YRG", "NDARLR030EW6", "NDARLY483UNZ", "NDARLZ701LJ3", "NDARMA449JDZ", "NDARMA449YB6", "NDARMH249AWF", "NDARMK825WAX", "NDARMM137PT6", "NDARMT784NED", "NDARMV319CAT", "NDARMV605LGH", "NDARMW178UDD", "NDARND348HB3", "NDARNE758RD6", "NDARNF873FCV", "NDARNH147WGN", "NDARNL134VF0", "NDARNR734JZH", "NDARNT541VT2", "NDARPC817XZ5", "NDARPE056ACA", "NDARPF937BDQ", "NDARPL215MTH", "NDARPW577WJ7", "NDARPW786GC4", "NDARRC295CHW", "NDARRG199RU4", "NDARRJ989YPA", "NDARRK213WCF", "NDARRK882CLT", "NDARRP818DWL", "NDARRU979UBW", "NDARRV480PU1", "NDARRW680PHD", "NDARRW940BL6", "NDARRY280KNW", "NDARTE785ZMJ", "NDARTG679NKQ", "NDARTH473LF8", "NDARTU777GVV", "NDARTX659HAF", "NDARUC851WHU", "NDARUJ779NM0", "NDARUL456EER", "NDARUM791WPF", "NDARUP249AMD", "NDARUR987CDM", "NDARUT470BM4", "NDARUV041YCY", "NDARUW816MP3", "NDARVC195NLH", "NDARVC711ZK0", "NDARWA622HHZ", "NDARWG798MJG", "NDARWN523GVF", "NDARWP595TE6", "NDARWR247CE1", "NDARWR678HLF", "NDARXB692PXC", "NDARXE193CZ1", "NDARXF203DCD", "NDARXH597ML1", "NDARXR346UT5", "NDARXR637JER", "NDARXU018RGY", "NDARXV294YRJ", "NDARXY532ZTT", "NDARXZ902NFM", "NDARYA503XVQ", "NDARYA955CY1", "NDARYH697TPA", "NDARYL758JGG", "NDARYM277DEA", "NDARYU120NDA", "NDARZE963MEU", "NDARZJ016GL0", "NDARZM903TNL", "NDARZW930MF2")
no.sub <- length(subject.names); subject = 1
no.sub

# setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_movie1_pconn")
setwd("/Users/ss2569/Desktop/bolds1-6_FD05")
fc.edges <-matrix(0, nrow=718, ncol=no.sub)
pb <- txtProgressBar(0, length(subject.names), style = 3) 
lower_mat <- matrix(0,nrow=257403)

for (name in subject.names){
  setTxtProgressBar(pb, subject)
  pconn_mat = paste("unthresmat_difference___",name,"_FD0.5_bold6-1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.csv", sep = "")
  pconn <- read.csv(pconn_mat, header=FALSE, sep=","); pconn = as.matrix(pconn)
  pconn_sig<-matrix(0,nrow=718,ncol=718)
  pconn_sig<-ifelse(mask==1,pconn,0)
  write.table(pconn_sig, paste0("pconn_sig_FD050_Mask050_unthresmat_difference___",name, "_FD0.20_bold6-1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  for (i in 1:ncol(pconn_sig)){
    sum.edges = sum(pconn_sig[i,]); num.edges <- sum(pconn_sig[i,]!=0)
    mean.fc <- sum.edges/num.edges
    fc.edges[i,subject] <- mean.fc
  }
  subject = subject + 1
  write.table(fc.edges, paste0("fc_byParcel_FD050_Mask050_unthresmat_difference__n", no.sub, ".csv"), row.names=FALSE, col.names=FALSE, sep=",")
}
close(pb)

# --- Now you have to add a row with subject numbers, and two columns with Network and Parcels (remember that the matrix is unordered)
# Save files with format: fc_byParcel_FD020_Mask050_unthresmat_difference__n126_withNetworks.csv (doing difference is enough since it is the only measure you are using)
# To add networks to excel file use the files called "network_order_718x718". Copy paste into the fc_byParcel file and then remove NA values. The remaining nodes
# are the final set of predictive nodes

#--- Convert to Long format (or transpose) ----
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
setwd("/Users/ss2569/Desktop/bolds1-6_FD05")
#meanFC.networksMovie <- read.csv("fc_byParcel_FD0.20_movie1__n126_withNetworks.csv", header=TRUE)
#meanFC.networksRest <- read.csv("fc_byParcel_FD0.20_rest1__n126_withNetworks.csv", header=TRUE)
meanFC.networksDifference <- read.csv("fc_byParcel_FD050_Mask050_unthresmat_difference__n157_withNetworks.csv", header=TRUE)

#head(meanFC.networksRest)
#head(meanFC.networksMovie)
head(meanFC.networksDifference)


library(tidyr)
#long.movie <- meanFC.networksMovie %>% gather(Subject, FCMovie, Subject1:Subject126)
#long.rest <- meanFC.networksRest %>% gather(Subject, FCRest, Subject1:Subject126)
long.diff <- meanFC.networksDifference %>% gather(Subject, FCDifference, Subject1:Subject157)

#write.table(long.movie, paste0("fc_byParcel_FD0.20_movie1__n126_withNetworks_LONG.csv"), row.names=FALSE, col.names=FALSE, sep=",")
#write.table(long.rest, paste0("fc_byParcel_FD0.20_rest1__n126_withNetworks_LONG.csv"), row.names=FALSE, col.names=FALSE, sep=",")
write.table(long.diff, paste0("fc_byParcel_FD0.50_050Mask_difference__n157_withNetworks_LONG.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# --- The code below is to create a barplot. It works, but age is considered factor
# setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
# meanFC.networks <- read.csv("fcMean_byParcel_bySubject_n157.csv", header=TRUE)
# head(meanFC.networks)
# sapply(meanFC.networks, class)
# 
# levels(meanFC.networks$Task)
# 
# meanFC.networks$Task = factor(meanFC.networks$Task, levels=c("Rest", "Movie", "Difference"))
# levels(meanFC.networks$Task)
# 
# # Calculate Standard Error Bars
# std.error <- function(x, na.rm = T) {
#   sqrt(var(x, na.rm = na.rm)/length(x[complete.cases(x)]))
# }
# 
# require(plyr)
# # use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
# mean.bySubj <- ddply(meanFC.networks, .(Subject, Network, Task), summarise,
#                      "MeanFC" = mean(MeanFC))
# head(mean.bySubj, 44)
# 
# ## calculate grand means and SE of the mean
# grand.means <- ddply(mean.bySubj, .(Network, Task), summarise,
#                      "FC" = mean(MeanFC),
#                      "se" = std.error(MeanFC))
# head(grand.means)
# grand.means
# 
# 
# # get the limits for the error bars
# limits <- aes(ymax = grand.means$FC + grand.means$se, ymin = grand.means$FC - grand.means$se)
# head(limits)
# 
# 
# # create the graph 
# #library(viridis)
# p <- ggplot(grand.means, aes(Task, FC, fill=Network)) 
# 
# p
# dodge <- position_dodge(width=0.9)
# #p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge") 
# p = p + geom_bar(aes(fill=Network), width=0.7, position=dodge, stat="identity", colour="black") + theme_classic() +
#   geom_errorbar(limits, position=dodge, width=0.25) +
#   labs(x = "Condition", y = "Mean FC", fill = "Network" ) + coord_cartesian(ylim=c(-0.45,0.45)) +
#   theme(axis.title.x = element_text(size=28, face="bold", vjust=-0.45,family="Arial")) +
#   theme(axis.text.x = element_text(size=25,vjust=1,colour="black", family="Arial")) +
#   theme(axis.title.y = element_text(size=25, vjust=.45,family="Arial")) +
#   theme(axis.text.y = element_text(size=21,vjust=1,family="Arial")) +
#   theme(legend.text = element_text(size=21,vjust=1,family="Arial")) +
#   theme(legend.title = element_text(size=25, face="bold", vjust=1,family="Arial"), legend.position="top") + 
#   scale_fill_manual(values = c("#FF3BF3", "#B700AC", "#FF0011", "#00FF00", "#FEFF00", "#00A3A2", "#CB673A", "#00E4E2", "#2D10FF", "#7A00FD"))
# 
# #scale_fill_viridis_d(option="inferno", direction = 1)
# #scale_fill_brewer(palette="Blues")
# 
# p
# 
# png("MainFC_by_Network_withSE.png", width = 18, height = 6, units = 'in', res = 300)
# p
# dev.off()






# Use Scalar/Pconn files from script PRIMENET.ScalarPconn_Visualization
#---------------------------------------------------------------
#------------------- FC Matrix across Networks - Movie1 -------
#---------------------------------------------------------------
#----- Create Network Mask --------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0

auditory = c(204, 304, 353, 354, 355); cinguloOpercular = c(258, 285, 289, 205, 45, 86, 105, 108, 109, 223, 169, 225, 239); default = c(210, 211, 248, 249, 250, 268, 212, 306, 310, 312, 213, 330, 335, 341, 345, 30, 32, 214, 33, 34, 35, 61, 215, 241, 130, 150, 151, 155, 161, 165, 245, 246, 647); 
dorsalAttention = c(226, 230, 326, 50, 127, 143, 146, 307, 323); frontoparietal = c(195, 209, 325, 342, 15, 29, 92, 144, 149); language = c(206, 25, 26, 28, 125, 129, 139, 305, 309, 319, 551);
pmm = c(681, 687, 207, 208, 320, 321, 27, 141); somatomotor = c(189, 233, 280, 282, 284, 9, 42, 53); visual1 = c(181, 301, 322, 1, 121, 142); 
visual2 = c(182, 183, 199, 200, 201, 202, 228, 229, 318, 332, 333, 184, 334, 336, 338, 339, 340, 343, 2, 3, 4, 185, 5, 6, 7, 13, 16, 17, 18, 19, 20, 21, 186, 22, 23, 48, 138, 152, 153, 154, 156, 187, 158, 159, 160, 163, 193, 196, 197, 198, 451, 452)
networklist = c(auditory, cinguloOpercular, default, dorsalAttention, frontoparietal, language, pmm, somatomotor, visual1, visual2)
network = c("Auditory", "Auditory", "Auditory", "Auditory", "Auditory", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2")

networkscols = data.frame(mask[,networklist])
predictiveEdges= data.frame(networkscols[networklist,])
dim(predictiveEdges)
#write.table(predictiveEdges, paste0("network_mask.csv"), row.names=FALSE, col.names=FALSE, sep=",")

predictiveEdges$Network = network
aggdata = aggregate(.~Network, data = predictiveEdges, sum, na.rm=TRUE, na.action = na.pass)

colnames(aggdata)
aggdata$Group.1 = NULL
aggdata$Network = NULL
dim(aggdata)

predictive_t  = data.frame(t(aggdata))
class(predictive_t)
predictive_t$Network = network
final_df = aggregate(.~Network, data = predictive_t, sum, na.rm=TRUE, na.action = na.pass)


final_df$Group.1 = NULL
final_df$Network = NULL
final_mat = data.frame(t(final_df))
diag(final_mat) <- 1
write.table(final_mat, paste0("network_mask_sum.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# -------------- Movie 1- Create a 10*10 matrix with FC across networks -------------- 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask_net <- read.csv("network_mask.csv", header=FALSE) ; mask_net <- as.matrix(mask_net); diag(mask_net) <- 0
netMask_sum <- read.csv("network_mask_sum.csv", header=FALSE, sep=","); netMask_sum = as.matrix(netMask_sum); diag(netMask_sum) <- 1
subject.names = c("NDARAE012DGA", "NDARAG340ERT", "NDARAV610EY3", "NDARBE123PWH", "NDARBG188RA5", "NDARBK082PDD", "NDARBK638HLZ", "NDARBU928LV0", "NDARCA153NKE", "NDARCA690EBC", "NDARCF052AE0", "NDARCG159AAP", "NDARCG808HDJ", "NDARCL590LPD", "NDARCM135DVC", "NDARCM302VJ1", "NDARCR582GKJ", "NDARCU118LMX", "NDARCW933FD5", "NDARCW963FP9", "NDARDC704GKW", "NDARDH086ZKK", "NDARDL511UND", "NDARDR067YMC", "NDARDV245WJG", "NDARDY150ZP9", "NDAREC964CRA", "NDAREE675XRY", "NDAREK801BPB", "NDARFG851ZNZ", "NDARFM619GTV", "NDARFM749LF3", "NDARFV780ABD", "NDARFW972KFQ", "NDARFY009MNL", "NDARGB000CW8", "NDARGB441VVD", "NDARGE536BGD", "NDARGJ395FKP", "NDARGK041TPB", "NDARGL800LDW", "NDARGM196JMM", "NDARGX443CEU", "NDARGZ038DRL", "NDARHB764VZ2", "NDARHC825ZFZ", "NDARHD931FNA", "NDARHR372GJ7", "NDARHU896TWV", "NDARHW270BD0", "NDARHX963YU1", "NDARJC010YYF", "NDARJE686DJL", "NDARJF517HC8", "NDARJL303FKR", "NDARJP444DZM", "NDARJV268PNW", "NDARJV377HG4", "NDARJX258XF0", "NDARJZ679KXJ", "NDARKF909WM5", "NDARKN509RP9", "NDARKP815KPZ", "NDARKY667THK", "NDARLF446MT5", "NDARLL720BGU", "NDARLM196YRG", "NDARLR030EW6", "NDARLY483UNZ", "NDARLZ701LJ3", "NDARMA449JDZ", "NDARMA449YB6", "NDARMH249AWF", "NDARMK825WAX", "NDARMM137PT6", "NDARMT784NED", "NDARMU053YEU", "NDARMV319CAT", "NDARMV605LGH", "NDARMW178UDD", "NDARND348HB3", "NDARNE758RD6", "NDARNF873FCV", "NDARNH147WGN", "NDARNL134VF0", "NDARNR734JZH", "NDARNT541VT2", "NDARPC817XZ5", "NDARPE056ACA", "NDARPF937BDQ", "NDARPL215MTH", "NDARPW577WJ7", "NDARPW786GC4", "NDARRC295CHW", "NDARRD326KB9", "NDARRG199RU4", "NDARRJ989YPA", "NDARRK213WCF", "NDARRK882CLT", "NDARRP818DWL", "NDARRU979UBW", "NDARRV480PU1", "NDARRW680PHD", "NDARRW940BL6", "NDARRY006EMB", "NDARRY280KNW", "NDARTE785ZMJ", "NDARTG679NKQ", "NDARTH473LF8", "NDARTK933KL9", "NDARTU777GVV", "NDARTW889JN9", "NDARTX659HAF", "NDARUC851WHU", "NDARUG323DM3", "NDARUJ779NM0", "NDARUL456EER", "NDARUM791WPF", "NDARUP249AMD", "NDARUR987CDM", "NDARUT470BM4", "NDARUV041YCY", "NDARUW816MP3", "NDARVB151GXF", "NDARVC195NLH", "NDARVC711ZK0", "NDARVT488RXJ", "NDARWA622HHZ", "NDARWG798MJG", "NDARWH725TXP", "NDARWN523GVF", "NDARWP595TE6", "NDARWR247CE1", "NDARWR678HLF", "NDARXB692PXC", "NDARXD502MC1", "NDARXE193CZ1", "NDARXF203DCD", "NDARXH597ML1", "NDARXR346UT5", "NDARXR637JER", "NDARXU018RGY", "NDARXV294YRJ", "NDARXY532ZTT", "NDARXZ902NFM", "NDARYA503XVQ", "NDARYA955CY1", "NDARYH697TPA", "NDARYL124VM6", "NDARYL758JGG", "NDARYM277DEA", "NDARYR829KD8", "NDARYU120NDA", "NDARZE963MEU", "NDARZJ016GL0", "NDARZM903TNL", "NDARZW930MF2")
no.sub <- length(subject.names); subject = 1

auditory = c(204, 304, 353, 354, 355); cinguloOpercular = c(258, 285, 289, 205, 45, 86, 105, 108, 109, 223, 169, 225, 239); default = c(210, 211, 248, 249, 250, 268, 212, 306, 310, 312, 213, 330, 335, 341, 345, 30, 32, 214, 33, 34, 35, 61, 215, 241, 130, 150, 151, 155, 161, 165, 245, 246, 647); 
dorsalAttention = c(226, 230, 326, 50, 127, 143, 146, 307, 323); frontoparietal = c(195, 209, 325, 342, 15, 29, 92, 144, 149); language = c(206, 25, 26, 28, 125, 129, 139, 305, 309, 319, 551);
pmm = c(681, 687, 207, 208, 320, 321, 27, 141); somatomotor = c(189, 233, 280, 282, 284, 9, 42, 53); visual1 = c(181, 301, 322, 1, 121, 142); 
visual2 = c(182, 183, 199, 200, 201, 202, 228, 229, 318, 332, 333, 184, 334, 336, 338, 339, 340, 343, 2, 3, 4, 185, 5, 6, 7, 13, 16, 17, 18, 19, 20, 21, 186, 22, 23, 48, 138, 152, 153, 154, 156, 187, 158, 159, 160, 163, 193, 196, 197, 198, 451, 452)
networklist = c(auditory, cinguloOpercular, default, dorsalAttention, frontoparietal, language, pmm, somatomotor, visual1, visual2)
network = c("Auditory", "Auditory", "Auditory", "Auditory", "Auditory", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_movie1_pconn")
pb <- txtProgressBar(0, length(subject.names), style = 3) 


networkrows = list(auditory, cinguloOpercular, default, dorsalAttention, frontoparietal, language, pmm, somatomotor, visual1, visual2)
networklist = c(auditory, cinguloOpercular, default, dorsalAttention, frontoparietal, language, pmm, somatomotor, visual1, visual2)
network = c("Auditory", "Auditory", "Auditory", "Auditory", "Auditory", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2")

for (name in subject.names){
  setTxtProgressBar(pb, subject)
  pconn_mat = paste(name, "_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
  pconn <- read.csv(pconn_mat, header=FALSE, sep="\t"); pconn = as.matrix(pconn)
    #reduce to 154*154 matrix (predictive edges)
  networkscols = data.frame(pconn[,networklist])
  pconn_net= data.frame(networkscols[networklist,]); pconn_net = as.matrix(pconn_net)
  predictiveEdges<-matrix(0,nrow=154,ncol=154); predictiveEdges<-ifelse(mask_net==1,pconn_net,0)
  diag(predictiveEdges) <- 0; predictiveEdges[predictiveEdges == 0] <- NA;predictiveEdges = as.data.frame(predictiveEdges)
  predictiveEdges$Network = network
   # sum by rows
  sumrows = aggregate(.~Network, data = predictiveEdges, sum, na.rm=TRUE, na.action = na.pass); sumrows$Group.1 = NULL; sumrows$Network = NULL
   # sum by columns
  sumrows_t  = data.frame(t(sumrows)); sumrows_t$Network = network
  pconn_sum = aggregate(.~Network, data = sumrows_t, sum, na.rm=TRUE, na.action = na.pass); pconn_sum$Group.1 = NULL; pconn_sum$Network = NULL
  pconn_sum_t = data.frame(t(pconn_sum)); diag(pconn_sum_t) <- 1
  pconn_sum_t[is.na(pconn_sum_t)] <- 0; pconn_sum_t = as.matrix(pconn_sum_t)
   # divide sum by number of predictive edges
  pconn_final = pconn_sum_t/netMask_sum; pconn_final[is.na(pconn_final)] <- 0
  write.table(pconn_final, paste0(name, "_fc_byNetwork__n", no.sub, "bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  subject = subject + 1
  }
close(pb)

# ------------------- Calculate average of all Movie 1 - FC Network matrices -----------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_movie1_pconn")
subject.names = c("NDARAE012DGA|NDARAG340ERT|NDARAV610EY3|NDARBE123PWH|NDARBG188RA5|NDARBK082PDD|NDARBK638HLZ|NDARBU928LV0|NDARCA153NKE|NDARCA690EBC|NDARCF052AE0|NDARCG159AAP|NDARCG808HDJ|NDARCL590LPD|NDARCM135DVC|NDARCM302VJ1|NDARCR582GKJ|NDARCU118LMX|NDARCW933FD5|NDARCW963FP9|NDARDC704GKW|NDARDH086ZKK|NDARDL511UND|NDARDR067YMC|NDARDV245WJG|NDARDY150ZP9|NDAREC964CRA|NDAREE675XRY|NDAREK801BPB|NDARFG851ZNZ|NDARFM619GTV|NDARFM749LF3|NDARFV780ABD|NDARFW972KFQ|NDARFY009MNL|NDARGB000CW8|NDARGB441VVD|NDARGE536BGD|NDARGJ395FKP|NDARGK041TPB|NDARGL800LDW|NDARGM196JMM|NDARGX443CEU|NDARGZ038DRL|NDARHB764VZ2|NDARHC825ZFZ|NDARHD931FNA|NDARHR372GJ7|NDARHU896TWV|NDARHW270BD0|NDARHX963YU1|NDARJC010YYF|NDARJE686DJL|NDARJF517HC8|NDARJL303FKR|NDARJP444DZM|NDARJV268PNW|NDARJV377HG4|NDARJX258XF0|NDARJZ679KXJ|NDARKF909WM5|NDARKN509RP9|NDARKP815KPZ|NDARKY667THK|NDARLF446MT5|NDARLL720BGU|NDARLM196YRG|NDARLR030EW6|NDARLY483UNZ|NDARLZ701LJ3|NDARMA449JDZ|NDARMA449YB6|NDARMH249AWF|NDARMK825WAX|NDARMM137PT6|NDARMT784NED|NDARMU053YEU|NDARMV319CAT|NDARMV605LGH|NDARMW178UDD|NDARND348HB3|NDARNE758RD6|NDARNF873FCV|NDARNH147WGN|NDARNL134VF0|NDARNR734JZH|NDARNT541VT2|NDARPC817XZ5|NDARPE056ACA|NDARPF937BDQ|NDARPL215MTH|NDARPW577WJ7|NDARPW786GC4|NDARRC295CHW|NDARRD326KB9|NDARRG199RU4|NDARRJ989YPA|NDARRK213WCF|NDARRK882CLT|NDARRP818DWL|NDARRU979UBW|NDARRV480PU1|NDARRW680PHD|NDARRW940BL6|NDARRY006EMB|NDARRY280KNW|NDARTE785ZMJ|NDARTG679NKQ|NDARTH473LF8|NDARTK933KL9|NDARTU777GVV|NDARTW889JN9|NDARTX659HAF|NDARUC851WHU|NDARUG323DM3|NDARUJ779NM0|NDARUL456EER|NDARUM791WPF|NDARUP249AMD|NDARUR987CDM|NDARUT470BM4|NDARUV041YCY|NDARUW816MP3|NDARVB151GXF|NDARVC195NLH|NDARVC711ZK0|NDARVT488RXJ|NDARWA622HHZ|NDARWG798MJG|NDARWH725TXP|NDARWN523GVF|NDARWP595TE6|NDARWR247CE1|NDARWR678HLF|NDARXB692PXC|NDARXD502MC1|NDARXE193CZ1|NDARXF203DCD|NDARXH597ML1|NDARXR346UT5|NDARXR637JER|NDARXU018RGY|NDARXV294YRJ|NDARXY532ZTT|NDARXZ902NFM|NDARYA503XVQ|NDARYA955CY1|NDARYH697TPA|NDARYL124VM6|NDARYL758JGG|NDARYM277DEA|NDARYR829KD8|NDARYU120NDA|NDARZE963MEU|NDARZJ016GL0|NDARZM903TNL|NDARZW930MF2")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "fc_byNetwork__n"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE)
})

no.sub = length(filesList)
no.sub

library(abind)
array.list <- abind(filesList)
fcNetwork_movie1 <-array(array.list,dim= c(10,10,no.sub))
dim(fcNetwork_movie1)

mean_fcNetwork_movie1 = rowSums(fcNetwork_movie1, dims = 2)
mean_fcNetwork_movie1 = mean_fcNetwork_movie1/no.sub
diag(mean_fcNetwork_movie1) <- max(mean_fcNetwork_movie1)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_fcNetwork_movie1, paste0("mean_fc_byNetwork__n157_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# ---------------- Creatre Correlation Matrix ---------
library(lattice)
library(ggplot2)
library(reshape2)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
matNet <- read.csv("mean_fc_byNetwork__n157_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE, sep=",")
Network = c("Auditory", "C_Opercular", "Default", "D_Attention", "Frontoparietal", "Language", "PMM", "Somatomotor", "Visual1", "Visual2")
rownames(matNet) <- Network
colnames(matNet) <- Network


# --------Get lower triangle of the correlation matrix
get_upper_tri<-function(matNet){
  matNet[lower.tri(matNet)] <- NA
  return(matNet)
}

# # Get lower triangle of the correlation matrix
# get_lower_tri<-function(matNet){
#   cormat[upper.tri(matNet)] <- NA
#   return(matNet)
# }


matNet = as.matrix(matNet)
upper_tri <- get_upper_tri(matNet)
upper_tri
diag(upper_tri) <- NA

# -------- Heatmap
library("RColorBrewer")
display.brewer.pal(n = 8, name = 'RdBu')
melted_cormat <- melt(upper_tri, na.rm = TRUE)
max(melted_cormat$value) # 0.5099031
min(melted_cormat$value) # -0.2456351

p = ggplot(data = melted_cormat, aes(Var1, forcats::fct_rev(Var2), fill = value))+
  geom_tile(color = "white")+
  #scale_fill_gradient2(low = "#A81627", high = "#1E5CA3", mid = "#D8DEE2", 
  #                     midpoint = 0, limit = c(-0.,0.4), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  # scale_fill_viridis(limit = c(-0.4,0.4), name="Mean FC (Fz)") +
 # scale_fill_gradientn(limit = c(-0.5,0.51), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "#FDD5C0", "#F29B77",  "#A81627")) +
  scale_fill_gradientn(limit = c(-0.5,0.51), colours = c("#00E7FF", "#0051FF", "#0004AF", "#000143", "#2B0000",  "#BA0001", "#FF3F01",  "#F3E803")) +
  theme_classic()+ 
  theme(axis.text.x = element_text(angle = 35, vjust = 1, 
                                   size = 10, hjust = 1)) +
  theme(axis.text.y = element_text(vjust = 1, 
                                   size = 10, hjust = 1)) + 
  theme(axis.text.x = element_text(size=10, vjust=1,colour="black", family="Arial")) +
  theme(axis.text.y = element_text(size=10, vjust=1,colour="black", family="Arial")) +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        panel.grid.major = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank(),
        axis.ticks = element_blank(),
        legend.justification = c(1, 0),
        legend.position = c(2, 0.7), # change to  legend.position = c(1, 0.7) for the legend to appear
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("cormat_mean_fc_byNetwork__n157_Movie1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()

png("cormat_legend.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()



# ------------------------------------------------------------------------------------
# ----------- FC Matrix by Network -- Rest 1 -----------------------------------------
# ------------------------------------------------------------------------------------
# -------------- Rest 1- Create a 10*10 matrix with FC across networks -------------- 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask_net <- read.csv("network_mask.csv", header=FALSE) ; mask_net <- as.matrix(mask_net); diag(mask_net) <- 0
netMask_sum <- read.csv("network_mask_sum.csv", header=FALSE, sep=","); netMask_sum = as.matrix(netMask_sum); diag(netMask_sum) <- 1
subject.names = c("NDARAE012DGA", "NDARAG340ERT", "NDARAV610EY3", "NDARBE123PWH", "NDARBG188RA5", "NDARBK082PDD", "NDARBK638HLZ", "NDARBU928LV0", "NDARCA153NKE", "NDARCA690EBC", "NDARCF052AE0", "NDARCG159AAP", "NDARCG808HDJ", "NDARCL590LPD", "NDARCM135DVC", "NDARCM302VJ1", "NDARCR582GKJ", "NDARCU118LMX", "NDARCW933FD5", "NDARCW963FP9", "NDARDC704GKW", "NDARDH086ZKK", "NDARDL511UND", "NDARDR067YMC", "NDARDV245WJG", "NDARDY150ZP9", "NDAREC964CRA", "NDAREE675XRY", "NDAREK801BPB", "NDARFG851ZNZ", "NDARFM619GTV", "NDARFM749LF3", "NDARFV780ABD", "NDARFW972KFQ", "NDARFY009MNL", "NDARGB000CW8", "NDARGB441VVD", "NDARGE536BGD", "NDARGJ395FKP", "NDARGK041TPB", "NDARGL800LDW", "NDARGM196JMM", "NDARGX443CEU", "NDARGZ038DRL", "NDARHB764VZ2", "NDARHC825ZFZ", "NDARHD931FNA", "NDARHR372GJ7", "NDARHU896TWV", "NDARHW270BD0", "NDARHX963YU1", "NDARJC010YYF", "NDARJE686DJL", "NDARJF517HC8", "NDARJL303FKR", "NDARJP444DZM", "NDARJV268PNW", "NDARJV377HG4", "NDARJX258XF0", "NDARJZ679KXJ", "NDARKF909WM5", "NDARKN509RP9", "NDARKP815KPZ", "NDARKY667THK", "NDARLF446MT5", "NDARLL720BGU", "NDARLM196YRG", "NDARLR030EW6", "NDARLY483UNZ", "NDARLZ701LJ3", "NDARMA449JDZ", "NDARMA449YB6", "NDARMH249AWF", "NDARMK825WAX", "NDARMM137PT6", "NDARMT784NED", "NDARMU053YEU", "NDARMV319CAT", "NDARMV605LGH", "NDARMW178UDD", "NDARND348HB3", "NDARNE758RD6", "NDARNF873FCV", "NDARNH147WGN", "NDARNL134VF0", "NDARNR734JZH", "NDARNT541VT2", "NDARPC817XZ5", "NDARPE056ACA", "NDARPF937BDQ", "NDARPL215MTH", "NDARPW577WJ7", "NDARPW786GC4", "NDARRC295CHW", "NDARRD326KB9", "NDARRG199RU4", "NDARRJ989YPA", "NDARRK213WCF", "NDARRK882CLT", "NDARRP818DWL", "NDARRU979UBW", "NDARRV480PU1", "NDARRW680PHD", "NDARRW940BL6", "NDARRY006EMB", "NDARRY280KNW", "NDARTE785ZMJ", "NDARTG679NKQ", "NDARTH473LF8", "NDARTK933KL9", "NDARTU777GVV", "NDARTW889JN9", "NDARTX659HAF", "NDARUC851WHU", "NDARUG323DM3", "NDARUJ779NM0", "NDARUL456EER", "NDARUM791WPF", "NDARUP249AMD", "NDARUR987CDM", "NDARUT470BM4", "NDARUV041YCY", "NDARUW816MP3", "NDARVB151GXF", "NDARVC195NLH", "NDARVC711ZK0", "NDARVT488RXJ", "NDARWA622HHZ", "NDARWG798MJG", "NDARWH725TXP", "NDARWN523GVF", "NDARWP595TE6", "NDARWR247CE1", "NDARWR678HLF", "NDARXB692PXC", "NDARXD502MC1", "NDARXE193CZ1", "NDARXF203DCD", "NDARXH597ML1", "NDARXR346UT5", "NDARXR637JER", "NDARXU018RGY", "NDARXV294YRJ", "NDARXY532ZTT", "NDARXZ902NFM", "NDARYA503XVQ", "NDARYA955CY1", "NDARYH697TPA", "NDARYL124VM6", "NDARYL758JGG", "NDARYM277DEA", "NDARYR829KD8", "NDARYU120NDA", "NDARZE963MEU", "NDARZJ016GL0", "NDARZM903TNL", "NDARZW930MF2")
no.sub <- length(subject.names); subject = 1

auditory = c(204, 304, 353, 354, 355); cinguloOpercular = c(258, 285, 289, 205, 45, 86, 105, 108, 109, 223, 169, 225, 239); default = c(210, 211, 248, 249, 250, 268, 212, 306, 310, 312, 213, 330, 335, 341, 345, 30, 32, 214, 33, 34, 35, 61, 215, 241, 130, 150, 151, 155, 161, 165, 245, 246, 647); 
dorsalAttention = c(226, 230, 326, 50, 127, 143, 146, 307, 323); frontoparietal = c(195, 209, 325, 342, 15, 29, 92, 144, 149); language = c(206, 25, 26, 28, 125, 129, 139, 305, 309, 319, 551);
pmm = c(681, 687, 207, 208, 320, 321, 27, 141); somatomotor = c(189, 233, 280, 282, 284, 9, 42, 53); visual1 = c(181, 301, 322, 1, 121, 142); 
visual2 = c(182, 183, 199, 200, 201, 202, 228, 229, 318, 332, 333, 184, 334, 336, 338, 339, 340, 343, 2, 3, 4, 185, 5, 6, 7, 13, 16, 17, 18, 19, 20, 21, 186, 22, 23, 48, 138, 152, 153, 154, 156, 187, 158, 159, 160, 163, 193, 196, 197, 198, 451, 452)
networklist = c(auditory, cinguloOpercular, default, dorsalAttention, frontoparietal, language, pmm, somatomotor, visual1, visual2)
network = c("Auditory", "Auditory", "Auditory", "Auditory", "Auditory", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_rest1_pconn")
pb <- txtProgressBar(0, length(subject.names), style = 3) 


networkrows = list(auditory, cinguloOpercular, default, dorsalAttention, frontoparietal, language, pmm, somatomotor, visual1, visual2)
networklist = c(auditory, cinguloOpercular, default, dorsalAttention, frontoparietal, language, pmm, somatomotor, visual1, visual2)
network = c("Auditory", "Auditory", "Auditory", "Auditory", "Auditory", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2")

library(dplyr)
for (name in subject.names){
  setTxtProgressBar(pb, subject)
  pconn_mat = paste(name, "_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
  pconn <- read.csv(pconn_mat, header=FALSE, sep="\t"); pconn = as.matrix(pconn)
  #reduce to 154*154 matrix (predictive edges)
  networkscols = data.frame(pconn[,networklist])
  pconn_net= data.frame(networkscols[networklist,]); pconn_net = as.matrix(pconn_net)
  predictiveEdges<-matrix(0,nrow=154,ncol=154); predictiveEdges<-ifelse(mask_net==1,pconn_net,0)
  diag(predictiveEdges) <- 0; predictiveEdges[predictiveEdges == 0] <- NA;predictiveEdges = as.data.frame(predictiveEdges)
  predictiveEdges$Network = network
  # sum by rows
  sumrows = aggregate(.~Network, data = predictiveEdges, sum, na.rm=TRUE, na.action = na.pass); sumrows$Group.1 = NULL; sumrows$Network = NULL
  # sum by columns
  sumrows_t  = data.frame(t(sumrows)); sumrows_t$Network = network
  pconn_sum = aggregate(.~Network, data = sumrows_t, sum, na.rm=TRUE, na.action = na.pass); pconn_sum$Group.1 = NULL; pconn_sum$Network = NULL
  pconn_sum_t = data.frame(t(pconn_sum)); diag(pconn_sum_t) <- 1
  pconn_sum_t[is.na(pconn_sum_t)] <- 0; pconn_sum_t = as.matrix(pconn_sum_t)
  # divide sum by number of predictive edges
  pconn_final = pconn_sum_t/netMask_sum; pconn_final[is.na(pconn_final)] <- 0
  write.table(pconn_final, paste0(name, "_fc_byNetwork__n", no.sub, "bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  subject = subject + 1
}
close(pb)

# ------------------- Calculate average of all Rest 1 - FC Network matrices -----------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_rest1_pconn")
subject.names = c("NDARAE012DGA|NDARAG340ERT|NDARAV610EY3|NDARBE123PWH|NDARBG188RA5|NDARBK082PDD|NDARBK638HLZ|NDARBU928LV0|NDARCA153NKE|NDARCA690EBC|NDARCF052AE0|NDARCG159AAP|NDARCG808HDJ|NDARCL590LPD|NDARCM135DVC|NDARCM302VJ1|NDARCR582GKJ|NDARCU118LMX|NDARCW933FD5|NDARCW963FP9|NDARDC704GKW|NDARDH086ZKK|NDARDL511UND|NDARDR067YMC|NDARDV245WJG|NDARDY150ZP9|NDAREC964CRA|NDAREE675XRY|NDAREK801BPB|NDARFG851ZNZ|NDARFM619GTV|NDARFM749LF3|NDARFV780ABD|NDARFW972KFQ|NDARFY009MNL|NDARGB000CW8|NDARGB441VVD|NDARGE536BGD|NDARGJ395FKP|NDARGK041TPB|NDARGL800LDW|NDARGM196JMM|NDARGX443CEU|NDARGZ038DRL|NDARHB764VZ2|NDARHC825ZFZ|NDARHD931FNA|NDARHR372GJ7|NDARHU896TWV|NDARHW270BD0|NDARHX963YU1|NDARJC010YYF|NDARJE686DJL|NDARJF517HC8|NDARJL303FKR|NDARJP444DZM|NDARJV268PNW|NDARJV377HG4|NDARJX258XF0|NDARJZ679KXJ|NDARKF909WM5|NDARKN509RP9|NDARKP815KPZ|NDARKY667THK|NDARLF446MT5|NDARLL720BGU|NDARLM196YRG|NDARLR030EW6|NDARLY483UNZ|NDARLZ701LJ3|NDARMA449JDZ|NDARMA449YB6|NDARMH249AWF|NDARMK825WAX|NDARMM137PT6|NDARMT784NED|NDARMU053YEU|NDARMV319CAT|NDARMV605LGH|NDARMW178UDD|NDARND348HB3|NDARNE758RD6|NDARNF873FCV|NDARNH147WGN|NDARNL134VF0|NDARNR734JZH|NDARNT541VT2|NDARPC817XZ5|NDARPE056ACA|NDARPF937BDQ|NDARPL215MTH|NDARPW577WJ7|NDARPW786GC4|NDARRC295CHW|NDARRD326KB9|NDARRG199RU4|NDARRJ989YPA|NDARRK213WCF|NDARRK882CLT|NDARRP818DWL|NDARRU979UBW|NDARRV480PU1|NDARRW680PHD|NDARRW940BL6|NDARRY006EMB|NDARRY280KNW|NDARTE785ZMJ|NDARTG679NKQ|NDARTH473LF8|NDARTK933KL9|NDARTU777GVV|NDARTW889JN9|NDARTX659HAF|NDARUC851WHU|NDARUG323DM3|NDARUJ779NM0|NDARUL456EER|NDARUM791WPF|NDARUP249AMD|NDARUR987CDM|NDARUT470BM4|NDARUV041YCY|NDARUW816MP3|NDARVB151GXF|NDARVC195NLH|NDARVC711ZK0|NDARVT488RXJ|NDARWA622HHZ|NDARWG798MJG|NDARWH725TXP|NDARWN523GVF|NDARWP595TE6|NDARWR247CE1|NDARWR678HLF|NDARXB692PXC|NDARXD502MC1|NDARXE193CZ1|NDARXF203DCD|NDARXH597ML1|NDARXR346UT5|NDARXR637JER|NDARXU018RGY|NDARXV294YRJ|NDARXY532ZTT|NDARXZ902NFM|NDARYA503XVQ|NDARYA955CY1|NDARYH697TPA|NDARYL124VM6|NDARYL758JGG|NDARYM277DEA|NDARYR829KD8|NDARYU120NDA|NDARZE963MEU|NDARZJ016GL0|NDARZM903TNL|NDARZW930MF2")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "fc_byNetwork__n"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE)
})

no.sub = length(filesList)
no.sub

library(abind)
array.list <- abind(filesList)
fcNetwork_rest1 <-array(array.list,dim= c(10,10,no.sub))
dim(fcNetwork_rest1)

mean_fcNetwork_rest1 = rowSums(fcNetwork_rest1, dims = 2)
mean_fcNetwork_rest1 = mean_fcNetwork_rest1/no.sub
diag(mean_fcNetwork_rest1) <- max(mean_fcNetwork_rest1)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_fcNetwork_rest1, paste0("mean_fc_byNetwork__n157_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------- Creatre Correlation Matrix ---------
library(lattice)
library(ggplot2)
library(reshape2)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
matNet <- read.csv("mean_fc_byNetwork__n157_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE, sep=",")
Network = c("Auditory", "C_Opercular", "Default", "D_Attention", "Frontoparietal", "Language", "PMM", "Somatomotor", "Visual1", "Visual2")
rownames(matNet) <- Network
colnames(matNet) <- Network


# --------Get lower triangle of the correlation matrix
get_upper_tri<-function(matNet){
  matNet[lower.tri(matNet)] <- NA
  return(matNet)
}

# # Get lower triangle of the correlation matrix
# get_lower_tri<-function(matNet){
#   cormat[upper.tri(matNet)] <- NA
#   return(matNet)
# }


matNet = as.matrix(matNet)
upper_tri <- get_upper_tri(matNet)
upper_tri
diag(upper_tri) <- NA

# -------- Heatmap
library("RColorBrewer")
display.brewer.pal(n = 8, name = 'RdBu')
melted_cormat <- melt(upper_tri, na.rm = TRUE)
max(melted_cormat$value) # 0.4682679
min(melted_cormat$value) # -0.337372

p = ggplot(data = melted_cormat, aes(Var1, forcats::fct_rev(Var2), fill = value))+
  geom_tile(color = "white")+
  #scale_fill_gradient2(low = "#A81627", high = "#1E5CA3", mid = "#D8DEE2", 
  #                     midpoint = 0, limit = c(-0.,0.4), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  # scale_fill_viridis(limit = c(-0.4,0.4), name="Mean FC (Fz)") +
  scale_fill_gradientn(limit = c(-0.5,0.5), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "#FDD5C0", "#F29B77",  "#A81627")) +
  #scale_fill_gradientn(colours = c("#1E5CA3", "#3A89BB", "#87BDD9", "#CBE1EE", "#FDD5C0", "#F29B77", "#D05544", "#A81627"),
  # values = scales::rescale(c(-0.5, -0.05, 0, 0.05, 0.5))) + 
  theme_classic()+ 
  theme(axis.text.x = element_text(angle = 35, vjust = 1, 
                                   size = 10, hjust = 1)) +
  theme(axis.text.y = element_text(vjust = 1, 
                                   size = 10, hjust = 1)) + 
  theme(axis.text.x = element_text(size=10, vjust=1,colour="black", family="Arial")) +
  theme(axis.text.y = element_text(size=10, vjust=1,colour="black", family="Arial")) +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        panel.grid.major = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank(),
        axis.ticks = element_blank(),
        legend.justification = c(1, 0),
        legend.position = c(2, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("cormat_mean_fc_byNetwork__n157_Rest1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()



# ------------------------------------------------------------------------------------
# ----------- FC Matrix by Network -- Movie1 - Rest1 ---------------------------------
# ------------------------------------------------------------------------------------
# -------------- Rest 1- Create a 10*10 matrix with FC across networks -------------- 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask_net <- read.csv("network_mask.csv", header=FALSE) ; mask_net <- as.matrix(mask_net); diag(mask_net) <- 0
netMask_sum <- read.csv("network_mask_sum.csv", header=FALSE, sep=","); netMask_sum = as.matrix(netMask_sum); diag(netMask_sum) <- 1
subject.names = c("NDARAE012DGA", "NDARAG340ERT", "NDARAV610EY3", "NDARBE123PWH", "NDARBG188RA5", "NDARBK082PDD", "NDARBK638HLZ", "NDARBU928LV0", "NDARCA153NKE", "NDARCA690EBC", "NDARCF052AE0", "NDARCG159AAP", "NDARCG808HDJ", "NDARCL590LPD", "NDARCM135DVC", "NDARCM302VJ1", "NDARCR582GKJ", "NDARCU118LMX", "NDARCW933FD5", "NDARCW963FP9", "NDARDC704GKW", "NDARDH086ZKK", "NDARDL511UND", "NDARDR067YMC", "NDARDV245WJG", "NDARDY150ZP9", "NDAREC964CRA", "NDAREE675XRY", "NDAREK801BPB", "NDARFG851ZNZ", "NDARFM619GTV", "NDARFM749LF3", "NDARFV780ABD", "NDARFW972KFQ", "NDARFY009MNL", "NDARGB000CW8", "NDARGB441VVD", "NDARGE536BGD", "NDARGJ395FKP", "NDARGK041TPB", "NDARGL800LDW", "NDARGM196JMM", "NDARGX443CEU", "NDARGZ038DRL", "NDARHB764VZ2", "NDARHC825ZFZ", "NDARHD931FNA", "NDARHR372GJ7", "NDARHU896TWV", "NDARHW270BD0", "NDARHX963YU1", "NDARJC010YYF", "NDARJE686DJL", "NDARJF517HC8", "NDARJL303FKR", "NDARJP444DZM", "NDARJV268PNW", "NDARJV377HG4", "NDARJX258XF0", "NDARJZ679KXJ", "NDARKF909WM5", "NDARKN509RP9", "NDARKP815KPZ", "NDARKY667THK", "NDARLF446MT5", "NDARLL720BGU", "NDARLM196YRG", "NDARLR030EW6", "NDARLY483UNZ", "NDARLZ701LJ3", "NDARMA449JDZ", "NDARMA449YB6", "NDARMH249AWF", "NDARMK825WAX", "NDARMM137PT6", "NDARMT784NED", "NDARMU053YEU", "NDARMV319CAT", "NDARMV605LGH", "NDARMW178UDD", "NDARND348HB3", "NDARNE758RD6", "NDARNF873FCV", "NDARNH147WGN", "NDARNL134VF0", "NDARNR734JZH", "NDARNT541VT2", "NDARPC817XZ5", "NDARPE056ACA", "NDARPF937BDQ", "NDARPL215MTH", "NDARPW577WJ7", "NDARPW786GC4", "NDARRC295CHW", "NDARRD326KB9", "NDARRG199RU4", "NDARRJ989YPA", "NDARRK213WCF", "NDARRK882CLT", "NDARRP818DWL", "NDARRU979UBW", "NDARRV480PU1", "NDARRW680PHD", "NDARRW940BL6", "NDARRY006EMB", "NDARRY280KNW", "NDARTE785ZMJ", "NDARTG679NKQ", "NDARTH473LF8", "NDARTK933KL9", "NDARTU777GVV", "NDARTW889JN9", "NDARTX659HAF", "NDARUC851WHU", "NDARUG323DM3", "NDARUJ779NM0", "NDARUL456EER", "NDARUM791WPF", "NDARUP249AMD", "NDARUR987CDM", "NDARUT470BM4", "NDARUV041YCY", "NDARUW816MP3", "NDARVB151GXF", "NDARVC195NLH", "NDARVC711ZK0", "NDARVT488RXJ", "NDARWA622HHZ", "NDARWG798MJG", "NDARWH725TXP", "NDARWN523GVF", "NDARWP595TE6", "NDARWR247CE1", "NDARWR678HLF", "NDARXB692PXC", "NDARXD502MC1", "NDARXE193CZ1", "NDARXF203DCD", "NDARXH597ML1", "NDARXR346UT5", "NDARXR637JER", "NDARXU018RGY", "NDARXV294YRJ", "NDARXY532ZTT", "NDARXZ902NFM", "NDARYA503XVQ", "NDARYA955CY1", "NDARYH697TPA", "NDARYL124VM6", "NDARYL758JGG", "NDARYM277DEA", "NDARYR829KD8", "NDARYU120NDA", "NDARZE963MEU", "NDARZJ016GL0", "NDARZM903TNL", "NDARZW930MF2")
no.sub <- length(subject.names); subject = 1

auditory = c(204, 304, 353, 354, 355); cinguloOpercular = c(258, 285, 289, 205, 45, 86, 105, 108, 109, 223, 169, 225, 239); default = c(210, 211, 248, 249, 250, 268, 212, 306, 310, 312, 213, 330, 335, 341, 345, 30, 32, 214, 33, 34, 35, 61, 215, 241, 130, 150, 151, 155, 161, 165, 245, 246, 647); 
dorsalAttention = c(226, 230, 326, 50, 127, 143, 146, 307, 323); frontoparietal = c(195, 209, 325, 342, 15, 29, 92, 144, 149); language = c(206, 25, 26, 28, 125, 129, 139, 305, 309, 319, 551);
pmm = c(681, 687, 207, 208, 320, 321, 27, 141); somatomotor = c(189, 233, 280, 282, 284, 9, 42, 53); visual1 = c(181, 301, 322, 1, 121, 142); 
visual2 = c(182, 183, 199, 200, 201, 202, 228, 229, 318, 332, 333, 184, 334, 336, 338, 339, 340, 343, 2, 3, 4, 185, 5, 6, 7, 13, 16, 17, 18, 19, 20, 21, 186, 22, 23, 48, 138, 152, 153, 154, 156, 187, 158, 159, 160, 163, 193, 196, 197, 198, 451, 452)
networklist = c(auditory, cinguloOpercular, default, dorsalAttention, frontoparietal, language, pmm, somatomotor, visual1, visual2)
network = c("Auditory", "Auditory", "Auditory", "Auditory", "Auditory", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn")
pb <- txtProgressBar(0, length(subject.names), style = 3) 


networkrows = list(auditory, cinguloOpercular, default, dorsalAttention, frontoparietal, language, pmm, somatomotor, visual1, visual2)
networklist = c(auditory, cinguloOpercular, default, dorsalAttention, frontoparietal, language, pmm, somatomotor, visual1, visual2)
network = c("Auditory", "Auditory", "Auditory", "Auditory", "Auditory", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Cingulo-Opercular", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Dorsal-Attention", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Posterior-Multimodal", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2")

for (name in subject.names){
  setTxtProgressBar(pb, subject)
  pconn_mat = paste("difference___", name, "_bold6-1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.csv", sep = "")
  pconn <- read.csv(pconn_mat, header=FALSE, sep=","); pconn = as.matrix(pconn)
  #reduce to 154*154 matrix (predictive edges)
  networkscols = data.frame(pconn[,networklist])
  pconn_net= data.frame(networkscols[networklist,]); pconn_net = as.matrix(pconn_net)
  predictiveEdges<-matrix(0,nrow=154,ncol=154); predictiveEdges<-ifelse(mask_net==1,pconn_net,0)
  diag(predictiveEdges) <- 0; predictiveEdges[predictiveEdges == 0] <- NA;predictiveEdges = as.data.frame(predictiveEdges)
  predictiveEdges$Network = network
  # sum by rows
  sumrows = aggregate(.~Network, data = predictiveEdges, sum, na.rm=TRUE, na.action = na.pass); sumrows$Group.1 = NULL; sumrows$Network = NULL
  # sum by columns
  sumrows_t  = data.frame(t(sumrows)); sumrows_t$Network = network
  pconn_sum = aggregate(.~Network, data = sumrows_t, sum, na.rm=TRUE, na.action = na.pass); pconn_sum$Group.1 = NULL; pconn_sum$Network = NULL
  pconn_sum_t = data.frame(t(pconn_sum)); diag(pconn_sum_t) <- 1
  pconn_sum_t[is.na(pconn_sum_t)] <- 0; pconn_sum_t = as.matrix(pconn_sum_t)
  # divide sum by number of predictive edges
  pconn_final = pconn_sum_t/netMask_sum; pconn_final[is.na(pconn_final)] <- 0
  write.table(pconn_final, paste0(name, "_fc_byNetwork__n", no.sub, "difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")
  subject = subject + 1
}
close(pb)

# ------------------- Calculate average of all Movie 1 - Rest FC Network matrices -----------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn")
subject.names = c("NDARAE012DGA|NDARAG340ERT|NDARAV610EY3|NDARBE123PWH|NDARBG188RA5|NDARBK082PDD|NDARBK638HLZ|NDARBU928LV0|NDARCA153NKE|NDARCA690EBC|NDARCF052AE0|NDARCG159AAP|NDARCG808HDJ|NDARCL590LPD|NDARCM135DVC|NDARCM302VJ1|NDARCR582GKJ|NDARCU118LMX|NDARCW933FD5|NDARCW963FP9|NDARDC704GKW|NDARDH086ZKK|NDARDL511UND|NDARDR067YMC|NDARDV245WJG|NDARDY150ZP9|NDAREC964CRA|NDAREE675XRY|NDAREK801BPB|NDARFG851ZNZ|NDARFM619GTV|NDARFM749LF3|NDARFV780ABD|NDARFW972KFQ|NDARFY009MNL|NDARGB000CW8|NDARGB441VVD|NDARGE536BGD|NDARGJ395FKP|NDARGK041TPB|NDARGL800LDW|NDARGM196JMM|NDARGX443CEU|NDARGZ038DRL|NDARHB764VZ2|NDARHC825ZFZ|NDARHD931FNA|NDARHR372GJ7|NDARHU896TWV|NDARHW270BD0|NDARHX963YU1|NDARJC010YYF|NDARJE686DJL|NDARJF517HC8|NDARJL303FKR|NDARJP444DZM|NDARJV268PNW|NDARJV377HG4|NDARJX258XF0|NDARJZ679KXJ|NDARKF909WM5|NDARKN509RP9|NDARKP815KPZ|NDARKY667THK|NDARLF446MT5|NDARLL720BGU|NDARLM196YRG|NDARLR030EW6|NDARLY483UNZ|NDARLZ701LJ3|NDARMA449JDZ|NDARMA449YB6|NDARMH249AWF|NDARMK825WAX|NDARMM137PT6|NDARMT784NED|NDARMU053YEU|NDARMV319CAT|NDARMV605LGH|NDARMW178UDD|NDARND348HB3|NDARNE758RD6|NDARNF873FCV|NDARNH147WGN|NDARNL134VF0|NDARNR734JZH|NDARNT541VT2|NDARPC817XZ5|NDARPE056ACA|NDARPF937BDQ|NDARPL215MTH|NDARPW577WJ7|NDARPW786GC4|NDARRC295CHW|NDARRD326KB9|NDARRG199RU4|NDARRJ989YPA|NDARRK213WCF|NDARRK882CLT|NDARRP818DWL|NDARRU979UBW|NDARRV480PU1|NDARRW680PHD|NDARRW940BL6|NDARRY006EMB|NDARRY280KNW|NDARTE785ZMJ|NDARTG679NKQ|NDARTH473LF8|NDARTK933KL9|NDARTU777GVV|NDARTW889JN9|NDARTX659HAF|NDARUC851WHU|NDARUG323DM3|NDARUJ779NM0|NDARUL456EER|NDARUM791WPF|NDARUP249AMD|NDARUR987CDM|NDARUT470BM4|NDARUV041YCY|NDARUW816MP3|NDARVB151GXF|NDARVC195NLH|NDARVC711ZK0|NDARVT488RXJ|NDARWA622HHZ|NDARWG798MJG|NDARWH725TXP|NDARWN523GVF|NDARWP595TE6|NDARWR247CE1|NDARWR678HLF|NDARXB692PXC|NDARXD502MC1|NDARXE193CZ1|NDARXF203DCD|NDARXH597ML1|NDARXR346UT5|NDARXR637JER|NDARXU018RGY|NDARXV294YRJ|NDARXY532ZTT|NDARXZ902NFM|NDARYA503XVQ|NDARYA955CY1|NDARYH697TPA|NDARYL124VM6|NDARYL758JGG|NDARYM277DEA|NDARYR829KD8|NDARYU120NDA|NDARZE963MEU|NDARZJ016GL0|NDARZM903TNL|NDARZW930MF2")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "fc_byNetwork__n"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE)
})

no.sub = length(filesList)
no.sub

library(abind)
array.list <- abind(filesList)
fcNetwork_difference <-array(array.list,dim= c(10,10,no.sub))
dim(fcNetwork_difference)

mean_fcNetwork_difference = rowSums(fcNetwork_difference, dims = 2)
mean_fcNetwork_difference = mean_fcNetwork_difference/no.sub
diag(mean_fcNetwork_difference) <- max(mean_fcNetwork_difference)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_fcNetwork_difference, paste0("mean_fc_byNetwork__n157_difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# ---------------- Creatre Correlation Matrix ---------
library(lattice)
library(pheatmap)
library(RColorBrewer)
library(viridis)
library(ggplot2)
library(reshape2)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
matNet <- read.csv("mean_fc_byNetwork__n157_difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE, sep=",")
Network = c("Auditory", "C_Opercular", "Default", "D_Attention", "Frontoparietal", "Language", "PMM", "Somatomotor", "Visual1", "Visual2")
rownames(matNet) <- Network
colnames(matNet) <- Network


# --------Get lower triangle of the correlation matrix
get_upper_tri<-function(matNet){
  matNet[lower.tri(matNet)] <- NA
  return(matNet)
}

# # Get lower triangle of the correlation matrix
# get_lower_tri<-function(matNet){
#   cormat[upper.tri(matNet)] <- NA
#   return(matNet)
# }


matNet = as.matrix(matNet)
upper_tri <- get_upper_tri(matNet)
upper_tri
diag(upper_tri) <- NA

# -------- Heatmap
library("RColorBrewer")
display.brewer.pal(n = 8, name = 'RdBu')
melted_cormat <- melt(upper_tri, na.rm = TRUE)
max(melted_cormat$value) # 0.3572422
min(melted_cormat$value) # -0.3530064

# Basic plot
ggplot(data = melted_cormat, aes(x=Var1, y=Var2, fill=value)) + 
  geom_tile()

# Change aesthetics
#j_brew_colors <- brewer.pal(n = 8, name = "RdBu")

p = ggplot(data = melted_cormat, aes(Var1, forcats::fct_rev(Var2), fill = value))+
  geom_tile(color = "white")+
 #scale_fill_gradient2(low = "#A81627", high = "#1E5CA3", mid = "#D8DEE2", 
 #                     midpoint = 0, limit = c(-0.,0.4), space = "Lab", 
 #                     name="Mean FC (Fz)") +
 # scale_fill_viridis(limit = c(-0.4,0.4), name="Mean FC (Fz)") +
  scale_fill_gradientn(limit = c(-0.5,0.5), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "#FDD5C0", "#F29B77",  "#A81627")) +
                       #scale_fill_gradientn(colours = c("#1E5CA3", "#3A89BB", "#87BDD9", "#CBE1EE", "#FDD5C0", "#F29B77", "#D05544", "#A81627"),
                      # values = scales::rescale(c(-0.5, -0.05, 0, 0.05, 0.5))) + 
  theme_classic()+ 
  theme(axis.text.x = element_text(angle = 35, vjust = 1, 
                                   size = 10, hjust = 1)) +
  theme(axis.text.y = element_text(vjust = 1, 
                           size = 10, hjust = 1)) + 
  theme(axis.text.x = element_text(size=10, vjust=1,colour="black", family="Arial")) +
  theme(axis.text.y = element_text(size=10, vjust=1,colour="black", family="Arial")) +
  theme(axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    panel.grid.major = element_blank(),
    panel.border = element_blank(),
    panel.background = element_blank(),
    axis.ticks = element_blank(),
    legend.justification = c(1, 0),
    legend.position = c(2, 0.7),
    legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("cormat_mean_fc_byNetwork__n157_difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()


# -------- Reorder the correlation matrix
 reorder_matNet <- function(matNet){
   # Use correlation between variables as distance
   dd <- as.dist((1-matNet)/2)
   hc <- hclust(dd)
   matNet <-matNet[hc$order, hc$order]
 }
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
matNet <- read.csv("mean_fc_byNetwork__n157_difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE, sep=",")
rownames(matNet) <- Network
colnames(matNet) <- Network
diag(matNet) <- NA

matNet <- reorder_matNet(matNet)
matNet = as.matrix(matNet)
upper_tri <- get_upper_tri(matNet)
# Melt the correlation matrix
melted_matNet <- melt(upper_tri, na.rm = TRUE)


p = ggplot(data = melted_matNet, aes(Var1, forcats::fct_rev(Var2), fill = value))+
  geom_tile(color = "white")+
  #scale_fill_gradient2(low = "#A81627", high = "#1E5CA3", mid = "#D8DEE2", 
  #                     midpoint = 0, limit = c(-0.,0.4), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  # scale_fill_viridis(limit = c(-0.4,0.4), name="Mean FC (Fz)") +
  scale_fill_gradientn(limit = c(-0.4,0.4), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "#FDD5C0", "#F29B77",  "#A81627")) +
  #scale_fill_gradientn(colours = c("#1E5CA3", "#3A89BB", "#87BDD9", "#CBE1EE", "#FDD5C0", "#F29B77", "#D05544", "#A81627"),
  # values = scales::rescale(c(-0.5, -0.05, 0, 0.05, 0.5))) + 
  theme_classic()+ 
  theme(axis.text.x = element_text(angle = 35, vjust = 1, 
                                   size = 10, hjust = 1)) +
  theme(axis.text.y = element_text(vjust = 1, 
                                   size = 10, hjust = 1)) + 
  theme(axis.text.x = element_text(size=10, vjust=1,colour="black", family="Arial")) +
  theme(axis.text.y = element_text(size=10, vjust=1,colour="black", family="Arial")) +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        panel.grid.major = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank(),
        axis.ticks = element_blank(),
        legend.justification = c(1, 0),
        legend.position = c(1, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("cormat_mean_fc_byNetwork__n157_difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()







# ---------------------------------------------------
# ------------- OLD CODE ----------------------------
# ---------------------------------------------------


# pheatmap(mat, color = colorRampPalette(rev(brewer.pal(n = 7, name = "RdYlBu")))(100), kmeans_k = NA, breaks = NA, border_color = "grey60", 
#          cellwidth = NA, cellheight = NA, scale = "none", cluster_rows = TRUE, cluster_cols = TRUE, clustering_distance_rows = "euclidean", 
#          clustering_distance_cols = "euclidean", clustering_method = "complete", treeheight_row = ifelse(cluster_rows, 50, 0), 
#          treeheight_col = ifelse(cluster_cols, 50, 0), legend = TRUE, legend_breaks = NA, legend_labels = NA, annotation = NA, annotation_colors = NA,
#          annotation_legend = TRUE, drop_levels = TRUE, show_rownames = TRUE, show_colnames = TRUE, main = NA, fontsize = 10, fontsize_row = fontsize,
#          fontsize_col = fontsize, display_numbers = FALSE, number_format = "%.2f", fontsize_number = 0.8 * fontsize, filename = NA, width = NA,
#          height = NA, row_annotation = NA, row_annotation_legend = TRUE, row_annotation_colors = NA, cytokine_annotation = NA, headerplot = NA, 
#          polar = FALSE, order_by_max_functionality = TRUE, ...)


# #---------- FC Matrix with 1 subject ---------------
# setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
# mask_net <- read.csv("network_mask.csv", header=FALSE) ; mask_net <- as.matrix(mask_net); diag(mask_net) <- 0
# name = "NDARAV610EY3"
# 
# auditory = c(204, 304, 353, 354, 355); cinguloOpercular = c(258, 285, 289, 205, 45, 86, 105, 108, 109, 223, 169, 225, 239); default = c(210, 211, 248, 249, 250, 268, 212, 306, 310, 312, 213, 330, 335, 341, 345, 30, 32, 214, 33, 34, 35, 61, 215, 241, 130, 150, 151, 155, 161, 165, 245, 246, 647); 
# dorsalAttention = c(226, 230, 326, 50, 127, 143, 146, 307, 323); frontoparietal = c(195, 209, 325, 342, 15, 29, 92, 144, 149); language = c(206, 25, 26, 28, 125, 129, 139, 305, 309, 319, 551);
# pmm = c(681, 687, 207, 208, 320, 321, 27, 141); somatomotor = c(189, 233, 280, 282, 284, 9, 42, 53); visual1 = c(181, 301, 322, 1, 121, 142); 
# visual2 = c(182, 183, 199, 200, 201, 202, 228, 229, 318, 332, 333, 184, 334, 336, 338, 339, 340, 343, 2, 3, 4, 185, 5, 6, 7, 13, 16, 17, 18, 19, 20, 21, 186, 22, 23, 48, 138, 152, 153, 154, 156, 187, 158, 159, 160, 163, 193, 196, 197, 198, 451, 452)
# networklist = c(auditory, cinguloOpercular, default, dorsalAttention, frontoparietal, language, pmm, somatomotor, visual1, visual2)
# network = c("Auditory", "Auditory", "Auditory", "Auditory", "Auditory", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Cingulo-Opercular ", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Default", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Dorsal_Attention", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Frontoparietal", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "Language", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "PMM", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Somatomotor", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual1", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2", "Visual2")
# 
# setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_movie1_pconn")
# pconn_mat = paste(name, "_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
# pconn <- read.csv(pconn_mat, header=FALSE, sep="\t"); pconn = as.matrix(pconn)
# #pconn_sig<-matrix(0,nrow=718,ncol=718)
# #pconn_sig<-ifelse(mask==1,pconn,0)
# networkscols = data.frame(pconn[,networklist])
# pconn_net= data.frame(networkscols[networklist,]); pconn_net = as.matrix(pconn_net)
# dim(pconn_net)
# predictiveEdges<-matrix(0,nrow=154,ncol=154)
# predictiveEdges<-ifelse(mask_net==1,pconn_net,0)
# diag(predictiveEdges) <- 0; predictiveEdges[predictiveEdges == 0] <- NA; 
# predictiveEdges = as.data.frame(predictiveEdges)
# predictiveEdges$Network = network
# write.table(predictiveEdges, paste0("predictiveEdges.csv"), row.names=FALSE, col.names=FALSE, sep=",")
# 
# aggdata = aggregate(.~Network, data = predictiveEdges, sum, na.rm=TRUE, na.action = na.pass)
# # aggdata <-suppressWarnings(aggregate(predictiveEdges, by=list(predictiveEdges$Network), 
# #                                      FUN=mean, na.rm=TRUE,  na.action = na.pass))
# 
# aggdata$Group.1 = NULL
# aggdata$Network = NULL
# dim(aggdata)
# 
# 
# predictive_t  = data.frame(t(aggdata))
# class(predictive_t)
# predictive_t$Network = network
# #write.table(predictive_t, paste0("predictive_t.csv"), row.names=FALSE, col.names=FALSE, sep=",")
# 
# 
# #final_df <-suppressWarnings(aggregate(predictive_t, by=list(predictiveEdges$Network), mean, na.rm=TRUE, na.action = na.pass))
# final_df = aggregate(.~Network, data = predictive_t, sum, na.rm=TRUE, na.action = na.pass)
# 
# final_df$Group.1 = NULL
# final_df$Network = NULL
# final_mat = data.frame(t(final_df))
# diag(final_mat) <- 1
# final_mat
# final_mat[is.na(final_mat)] <- 0
# 
# setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
# netMask_sum <- read.csv("network_mask_sum.csv", header=FALSE, sep=","); netMask_sum = as.matrix(netMask_sum)
# head(netMask_sum)
# diag(netMask_sum) <- 1
# final_mat = as.matrix(final_mat)
# 
# final_matrix = final_mat/netMask_sum
# final_matrix
# 


# ---- Trial with small matrix -----
# setwd("/Users/ss2569/Desktop")
# trial = read.csv("trial.csv", header = FALSE)
# network = c("Language", "Language", "PMM", "PMM", "Visual", "Visual")
# diag(trial) <- 0; trial[trial == 0] <- NA
# trial = as.data.frame(trial)
# trial$net = network
# # aggdata <-suppressWarnings(aggregate(trial, by=list(trial$net), 
# #                     FUN=sum, na.rm=TRUE, na.action = na.pass))
# aggdata = aggregate(.~net, data = trial, sum, na.rm=TRUE, na.action = na.pass)
# 
# 
# aggdata$Group.1 = NULL
# aggdata$net = NULL
# dim(aggdata)
# 
# predictive_t  = data.frame(t(aggdata))
# class(predictive_t)
# predictive_t$net = network
# final_df = aggregate(.~net, data = predictive_t, sum, na.rm=TRUE, na.action = na.pass)
# 
# final_df$Group.1 = NULL
# final_df$net = NULL
# diag(final_df) <- 1
# final_df  



