#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
library(gdata)
library(R.matlab)


#---------------------------------------------------------------
#----------------------------  Movie 1 -------------------------
#---------------------------------------------------------------

#--- Output is Pconn File -------

# --- Mask pconns with mask that has predictive edges
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
neuralarray_movie <-readMat(("fcmatrices_movie_n157.mat"))
neuralarray_movie<-neuralarray_movie[[1]] # dim(neuralarray_movie)
movie_sum = rowSums(neuralarray_movie, dims = 2)
class(movie_sum)

movie_sum = movie_sum/157
write.csv(movie_sum, file = "fcmatrices_movie_n157_mean.csv")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,movie_sum,0)
max(sig) 
diag(sig) <- max(sig)
write.table(sig, paste0("fcmatrices_movie_n157_mean_pmask_term2_sum_1050iter_p1.9e-07_pconn_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")
# old name: fcmatrices_movie_n157_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked


#--- Output is Scalar File ------

## Now create mean fc per edge to build scalar file
#--- Create masked scalar file
# Operations to be performed at subject level: 1) mask matrix, 2) sum rows and divide by number of predictive edges
# Then calculate average at group level
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_movie1_pconn")
fc.edges <-matrix(0, nrow=718, ncol=no.sub)
pb <- txtProgressBar(0, length(subject.names), style = 3) 
lower_mat <- matrix(0,nrow=257403)

for (name in subject.names){
  setTxtProgressBar(pb, subject)
  pconn_mat = paste(name, "_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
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

# Then calculate the mean for that file per row and name the final scalar csv: 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
#fcmatrices_movie_n157_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar.csv


#---------------------------------------------------------------
#----------------------------  Rest 1 --------------------------
#---------------------------------------------------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
neuralarray_rest <-readMat(("fcmatrices_rest_n157.mat"))
neuralarray_rest<-neuralarray_rest[[1]] # dim(neuralarray_movie)

rest_sum = rowSums(neuralarray_rest, dims = 2)
class(rest_sum)

rest_sum = rest_sum/157
write.csv(rest_sum, file = "fcmatrices_rest_n157_mean.csv")

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,movie_sum,0)
max(sig) # 1.083653
diag(sig) <- 1.083653
write.table(sig, paste0("fcmatrices_movie_n157_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


#--- Output is Pconn File -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
neuralarray_rest <-readMat(("fcmatrices_rest_n157.mat"))
neuralarray_rest<-neuralarray_rest[[1]] # dim(neuralarray_rest)
rest_sum = rowSums(neuralarray_rest, dims = 2)
class(rest_sum)

rest_sum = rest_sum/157
write.csv(rest_sum, file = "fcmatrices_rest_n157_mean.csv")


setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
sig<-ifelse(mask==1,rest_sum,0)
max(sig) # 1.083653
diag(sig) <- 1.487507
write.table(sig, paste0("fcmatrices_rest_n157_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------

# setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
# mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
# setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
# rest.sum <- read.csv("fcmatrices_rest_n157_mean.csv", header=FALSE) ; rest.sum <- as.matrix(rest.sum); diag(rest.sum) <- 0
# 
# sigf<-matrix(0,nrow=718,ncol=718)
# edges<-which(mask==1)
# sigf[edges] <- rest.sum[edges]
# 
# write.csv(sigf, file="sigf.csv")
# 
# no.node=718
# fc.edges <-matrix(0, nrow=no.node, ncol=1)
# 
# for (i in 1:ncol(sigf)){
#   sum.edges = sum(sigf[,i]); num.edges <- sum(sigf[i,]!=0)
#   mean.fc <- sum.edges/num.edges
#   fc.edges[i] <- mean.fc
# }
# 
# write.table(fc.edges, paste0("fcmatrices_rest_n157_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.csv"), row.names=FALSE, col.names=FALSE, sep=",")


#---------------------------------------------------------------
#-----------  Difference: Movie - Rest -------------------------
#---------------------------------------------------------------
# -------------- Create movie-rest difference pconns with TRAINING, i.e., 80% of data  (WITHOUT applying a threshold) ----------

#--- Create individual unthresholded pconns -------
# - FD=0.5
subject.names = c("NDARAE012DGA", "NDARAG340ERT", "NDARAV610EY3", "NDARBE123PWH", "NDARBG188RA5", "NDARBK082PDD", "NDARBK638HLZ", "NDARBU928LV0", "NDARCA153NKE", "NDARCA690EBC", "NDARCF052AE0", "NDARCG159AAP", "NDARCG808HDJ", "NDARCL590LPD", "NDARCM135DVC", "NDARCM302VJ1", "NDARCR582GKJ", "NDARCU118LMX", "NDARCW933FD5", "NDARCW963FP9", "NDARDC704GKW", "NDARDH086ZKK", "NDARDL511UND", "NDARDR067YMC", "NDARDV245WJG", "NDARDY150ZP9", "NDAREC964CRA", "NDAREE675XRY", "NDAREK801BPB", "NDARFG851ZNZ", "NDARFM619GTV", "NDARFM749LF3", "NDARFV780ABD", "NDARFW972KFQ", "NDARFY009MNL", "NDARGB000CW8", "NDARGB441VVD", "NDARGE536BGD", "NDARGJ395FKP", "NDARGK041TPB", "NDARGL800LDW", "NDARGM196JMM", "NDARGX443CEU", "NDARGZ038DRL", "NDARHB764VZ2", "NDARHC825ZFZ", "NDARHD931FNA", "NDARHR372GJ7", "NDARHU896TWV", "NDARHW270BD0", "NDARHX963YU1", "NDARJC010YYF", "NDARJE686DJL", "NDARJF517HC8", "NDARJL303FKR", "NDARJP444DZM", "NDARJV268PNW", "NDARJV377HG4", "NDARJX258XF0", "NDARJZ679KXJ", "NDARKF909WM5", "NDARKN509RP9", "NDARKP815KPZ", "NDARKY667THK", "NDARLF446MT5", "NDARLL720BGU", "NDARLM196YRG", "NDARLR030EW6", "NDARLY483UNZ", "NDARLZ701LJ3", "NDARMA449JDZ", "NDARMA449YB6", "NDARMH249AWF", "NDARMK825WAX", "NDARMM137PT6", "NDARMT784NED", "NDARMU053YEU", "NDARMV319CAT", "NDARMV605LGH", "NDARMW178UDD", "NDARND348HB3", "NDARNE758RD6", "NDARNF873FCV", "NDARNH147WGN", "NDARNL134VF0", "NDARNR734JZH", "NDARNT541VT2", "NDARPC817XZ5", "NDARPE056ACA", "NDARPF937BDQ", "NDARPL215MTH", "NDARPW577WJ7", "NDARPW786GC4", "NDARRC295CHW", "NDARRD326KB9", "NDARRG199RU4", "NDARRJ989YPA", "NDARRK213WCF", "NDARRK882CLT", "NDARRP818DWL", "NDARRU979UBW", "NDARRV480PU1", "NDARRW680PHD", "NDARRW940BL6", "NDARRY006EMB", "NDARRY280KNW", "NDARTE785ZMJ", "NDARTG679NKQ", "NDARTH473LF8", "NDARTK933KL9", "NDARTU777GVV", "NDARTW889JN9", "NDARTX659HAF", "NDARUC851WHU", "NDARUG323DM3", "NDARUJ779NM0", "NDARUL456EER", "NDARUM791WPF", "NDARUP249AMD", "NDARUR987CDM", "NDARUT470BM4", "NDARUV041YCY", "NDARUW816MP3", "NDARVB151GXF", "NDARVC195NLH", "NDARVC711ZK0", "NDARVT488RXJ", "NDARWA622HHZ", "NDARWG798MJG", "NDARWH725TXP", "NDARWN523GVF", "NDARWP595TE6", "NDARWR247CE1", "NDARWR678HLF", "NDARXB692PXC", "NDARXD502MC1", "NDARXE193CZ1", "NDARXF203DCD", "NDARXH597ML1", "NDARXR346UT5", "NDARXR637JER", "NDARXU018RGY", "NDARXV294YRJ", "NDARXY532ZTT", "NDARXZ902NFM", "NDARYA503XVQ", "NDARYA955CY1", "NDARYH697TPA", "NDARYL124VM6", "NDARYL758JGG", "NDARYM277DEA", "NDARYR829KD8", "NDARYU120NDA", "NDARZE963MEU", "NDARZJ016GL0", "NDARZM903TNL", "NDARZW930MF2")
no.sub <- length(subject.names)
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn_thresholded")
setwd("/Users/ss2569/Desktop/bolds1-6_FD05")


# - FD=0.25
subject.names = c("NDARWR247CE1", "NDARKF909WM5", "NDARUL456EER", "NDARPE056ACA", "NDARMH249AWF", "NDARCM135DVC", "NDARCU118LMX", "NDARMM137PT6", "NDARCW933FD5", "NDARXH597ML1", "NDARLF446MT5", "NDARRP818DWL", "NDARTU777GVV", "NDARYH697TPA", "NDARMA449JDZ", "NDARMK825WAX", "NDARNR734JZH", "NDARWN523GVF", "NDARXB692PXC", "NDARLR030EW6", "NDARFM619GTV", "NDARBU928LV0", "NDARRK882CLT", "NDARGZ038DRL", "NDARTH473LF8", "NDARNE758RD6", "NDARPW786GC4", "NDARYM277DEA", "NDARKP815KPZ", "NDARVT488RXJ", "NDARXY532ZTT", "NDARUT470BM4", "NDARWG798MJG", "NDARXR637JER", "NDARJE686DJL", "NDARHC825ZFZ", "NDARGB441VVD", "NDARGX443CEU", "NDARCA690EBC", "NDARRY280KNW", "NDARJV377HG4", "NDARCR582GKJ", "NDARWR678HLF", "NDARFG851ZNZ", "NDARNL134VF0", "NDARNT541VT2", "NDARLM196YRG", "NDARNF873FCV", "NDARRW680PHD", "NDARUJ779NM0", "NDARHW270BD0", "NDARLL720BGU", "NDARLZ701LJ3", "NDARWH725TXP", "NDARZJ016GL0", "NDARFV780ABD", "NDARYU120NDA", "NDARFM749LF3", "NDARTX659HAF", "NDARHU896TWV", "NDARYA503XVQ", "NDARPL215MTH", "NDARDY150ZP9", "NDARUM791WPF", "NDARJV268PNW", "NDARRJ989YPA", "NDARRC295CHW", "NDARFW972KFQ", "NDARJF517HC8", "NDARFY009MNL", "NDARMV605LGH", "NDARJC010YYF", "NDARTG679NKQ", "NDARUW816MP3", "NDARDC704GKW", "NDARHX963YU1", "NDARKY667THK", "NDARZW930MF2", "NDARYR829KD8", "NDARUR987CDM", "NDARCM302VJ1", "NDARZM903TNL", "NDARCG159AAP", "NDARRV480PU1", "NDARND348HB3", "NDARKN509RP9", "NDARBK082PDD", "NDARDL511UND", "NDARRK213WCF", "NDARCL590LPD", "NDARVC195NLH", "NDARVC711ZK0", "NDARHD931FNA", "NDARJZ679KXJ", "NDARCG808HDJ", "NDARMT784NED", "NDAREC964CRA", "NDARGE536BGD", "NDARYA955CY1", "NDARTE785ZMJ", "NDARPC817XZ5", "NDARYL758JGG", "NDARXR346UT5", "NDARTW889JN9", "NDARRG199RU4", "NDARUP249AMD", "NDARCF052AE0", "NDARPF937BDQ", "NDARJL303FKR", "NDARRW940BL6", "NDARDV245WJG", "NDARMA449YB6")
no.sub <- length(subject.names)
no.sub
setwd("/Users/ss2569/Desktop/bolds1-6_FD025")


# - FD=0.22
subject.names = c("NDARVC195NLH", "NDARZJ016GL0", "NDARRY280KNW", "NDARXE193CZ1", "NDARDH086ZKK", "NDARPL215MTH", "NDARRU979UBW", "NDARLZ701LJ3", "NDARWR247CE1", "NDARBU928LV0", "NDARYM277DEA", "NDARRW680PHD", "NDARLY483UNZ", "NDARHD931FNA", "NDARDY150ZP9", "NDARMT784NED", "NDARYH697TPA", "NDARYU120NDA", "NDARLR030EW6", "NDARLF446MT5", "NDARXB692PXC", "NDARJZ679KXJ", "NDARPW577WJ7", "NDARRG199RU4", "NDARTE785ZMJ", "NDARLM196YRG", "NDARTH473LF8", "NDARKY667THK", "NDARJV377HG4", "NDARXZ902NFM", "NDARCA690EBC", "NDARHU896TWV", "NDARMV319CAT", "NDARCG808HDJ", "NDAREC964CRA", "NDARGE536BGD", "NDARMV605LGH", "NDARFW972KFQ", "NDARKF909WM5", "NDARBK082PDD", "NDARND348HB3", "NDARFG851ZNZ", "NDARZW930MF2", "NDARRP818DWL", "NDARCF052AE0", "NDARXF203DCD", "NDARMA449JDZ", "NDARHX963YU1", "NDARXV294YRJ", "NDARPW786GC4", "NDARRW940BL6", "NDARAG340ERT", "NDARKP815KPZ", "NDARFM749LF3", "NDARUW816MP3", "NDARXR346UT5", "NDARCU118LMX", "NDARUP249AMD", "NDARMH249AWF", "NDARDV245WJG", "NDARRC295CHW", "NDARTU777GVV", "NDARJL303FKR", "NDARXH597ML1", "NDARPC817XZ5", "NDARGB441VVD", "NDARTG679NKQ", "NDARUC851WHU", "NDARNH147WGN", "NDARWA622HHZ", "NDARJE686DJL", "NDARHR372GJ7", "NDARYA503XVQ", "NDARVC711ZK0", "NDARNR734JZH", "NDARFY009MNL", "NDARRK213WCF", "NDARNL134VF0", "NDARPF937BDQ", "NDARMK825WAX", "NDARYL758JGG", "NDARWH725TXP", "NDARMW178UDD", "NDARPE056ACA", "NDARUV041YCY", "NDARAV610EY3", "NDARMA449YB6", "NDARTW889JN9", "NDARRJ989YPA", "NDARGL800LDW", "NDARGK041TPB", "NDARTX659HAF", "NDARXU018RGY", "NDARCW963FP9", "NDARYR829KD8", "NDARCR582GKJ", "NDARDL511UND", "NDARUM791WPF", "NDARXR637JER", "NDARJC010YYF", "NDARZE963MEU", "NDARCW933FD5", "NDARJF517HC8", "NDARMM137PT6", "NDARBE123PWH", "NDARGJ395FKP")
no.sub <- length(subject.names)
no.sub
setwd("/Users/ss2569/Desktop/bolds1-6_FD022")


# - FD=0.20
subject.names = c("NDARCW933FD5", "NDARLY483UNZ", "NDARFM749LF3", "NDARUC851WHU", "NDARXB692PXC", "NDARXZ902NFM", "NDARRV480PU1", "NDARPL215MTH", "NDARRJ989YPA", "NDAREE675XRY", "NDARJC010YYF", "NDARPW786GC4", "NDARVC711ZK0", "NDARLM196YRG", "NDARTE785ZMJ", "NDARTX659HAF", "NDARPC817XZ5", "NDARHD931FNA", "NDARNH147WGN", "NDARMH249AWF", "NDARNR734JZH", "NDARMV605LGH", "NDARDL511UND", "NDARXV294YRJ", "NDARCF052AE0", "NDARUW816MP3", "NDARCG808HDJ", "NDARMK825WAX", "NDARYM277DEA", "NDARBE123PWH", "NDARUR987CDM", "NDARPE056ACA", "NDARCW963FP9", "NDARGM196JMM", "NDARJE686DJL", "NDARCL590LPD", "NDARPW577WJ7", "NDARXF203DCD", "NDARUL456EER", "NDARGL800LDW", "NDARCG159AAP", "NDARNL134VF0", "NDARJF517HC8", "NDARZW930MF2", "NDARZM903TNL", "NDARHW270BD0", "NDARVC195NLH", "NDARWR247CE1", "NDARYU120NDA", "NDARWA622HHZ", "NDARHU896TWV", "NDARMT784NED", "NDARRG199RU4", "NDARLF446MT5", "NDARDH086ZKK", "NDARHX963YU1", "NDARFG851ZNZ", "NDARRW940BL6", "NDARXE193CZ1", "NDARRU979UBW", "NDARZE963MEU", "NDARFW972KFQ", "NDARKF909WM5", "NDARRC295CHW", "NDAREC964CRA", "NDARCA690EBC", "NDARRP818DWL", "NDARTG679NKQ", "NDARUJ779NM0", "NDARRY280KNW", "NDARFV780ABD", "NDARNT541VT2", "NDARAV610EY3", "NDARGB441VVD", "NDARUT470BM4", "NDARZJ016GL0", "NDARLZ701LJ3", "NDARCM302VJ1", "NDARUM791WPF", "NDARFM619GTV", "NDARWN523GVF", "NDARMM137PT6", "NDARCR582GKJ", "NDARDY150ZP9", "NDARMA449JDZ", "NDARXU018RGY", "NDARJV377HG4", "NDARYH697TPA", "NDARGE536BGD", "NDARYA955CY1", "NDARXR637JER", "NDARKY667THK", "NDARXH597ML1", "NDARUP249AMD", "NDARMW178UDD", "NDARFY009MNL", "NDARRK882CLT", "NDARWP595TE6", "NDARMV319CAT", "NDARRW680PHD")
no.sub <- length(subject.names)
no.sub
setwd("/Users/ss2569/Desktop/bolds1-6_FD020")

# - FD=0.18
subject.names = c("NDARXH597ML1", "NDARTG679NKQ", "NDARFW972KFQ", "NDARRC295CHW", "NDARZM903TNL", "NDARMH249AWF", "NDARLL720BGU", "NDARAV610EY3", "NDARRY280KNW", "NDARUP249AMD", "NDARWG798MJG", "NDARBK082PDD", "NDARXB692PXC", "NDARPE056ACA", "NDARRV480PU1", "NDARVC195NLH", "NDARCG159AAP", "NDARPW786GC4", "NDARUR987CDM", "NDARLR030EW6", "NDARRK882CLT", "NDARMW178UDD", "NDARNE758RD6", "NDARAG340ERT", "NDARDL511UND", "NDARRW680PHD", "NDARCF052AE0", "NDARPL215MTH", "NDARMA449JDZ", "NDARXE193CZ1", "NDARFM619GTV", "NDARYM277DEA", "NDARYU120NDA", "NDARJE686DJL", "NDARJV377HG4", "NDARGE536BGD", "NDARZJ016GL0", "NDARGK041TPB", "NDARGJ395FKP", "NDARCW933FD5", "NDARCA690EBC", "NDARYL758JGG", "NDARLM196YRG", "NDARPC817XZ5", "NDARXR637JER", "NDARGB441VVD", "NDARTH473LF8", "NDARNR734JZH", "NDARJZ679KXJ", "NDARCG808HDJ", "NDARGM196JMM", "NDARWN523GVF", "NDARZW930MF2", "NDARUC851WHU", "NDARLZ701LJ3", "NDARCL590LPD", "NDARKF909WM5", "NDARRW940BL6", "NDARRK213WCF", "NDARHR372GJ7", "NDARPF937BDQ", "NDARGL800LDW", "NDARFV780ABD", "NDARMA449YB6", "NDARYH697TPA", "NDARMV605LGH", "NDARMM137PT6", "NDARTU777GVV", "NDARMV319CAT", "NDARND348HB3", "NDARPW577WJ7", "NDARFM749LF3", "NDARRG199RU4", "NDARWR247CE1", "NDARZE963MEU", "NDARCR582GKJ", "NDARUT470BM4", "NDARUW816MP3", "NDARKY667THK", "NDARHX963YU1", "NDARXF203DCD", "NDARNH147WGN", "NDARUM791WPF", "NDARHW270BD0", "NDARXV294YRJ", "NDARJC010YYF", "NDARWR678HLF", "NDARJL303FKR", "NDARFG851ZNZ", "NDARUJ779NM0", "NDARTE785ZMJ")
no.sub <- length(subject.names)
no.sub
setwd("/Users/ss2569/Desktop/bolds1-6_FD018")


# - FD=0.15
subject.names = c("NDARYA955CY1", "NDARHX963YU1", "NDARDL511UND", "NDARTU777GVV", "NDARLY483UNZ", "NDARNT541VT2", "NDARPE056ACA", "NDARWA622HHZ", "NDARLL720BGU", "NDARND348HB3", "NDARWG798MJG", "NDARMM137PT6", "NDARMT784NED", "NDARMV605LGH", "NDARCG808HDJ", "NDARNH147WGN", "NDARNF873FCV", "NDARYU120NDA", "NDARLM196YRG", "NDARRK213WCF", "NDARPW786GC4", "NDARXR346UT5", "NDARZM903TNL", "NDARRP818DWL", "NDARGL800LDW", "NDARGK041TPB", "NDARYM277DEA", "NDARRG199RU4", "NDARUT470BM4", "NDARXH597ML1", "NDARCR582GKJ", "NDARJF517HC8", "NDARCM302VJ1", "NDARRJ989YPA", "NDARTX659HAF", "NDARHR372GJ7", "NDARFY009MNL", "NDARMV319CAT", "NDARNR734JZH", "NDARVC195NLH", "NDARWN523GVF", "NDARPC817XZ5", "NDARUM791WPF", "NDARXF203DCD", "NDARWR678HLF", "NDARRC295CHW", "NDARUR987CDM", "NDARXZ902NFM", "NDARUW816MP3", "NDARRY280KNW", "NDARFV780ABD", "NDARJC010YYF", "NDARGB441VVD", "NDARUP249AMD", "NDARXB692PXC", "NDARLZ701LJ3", "NDARGM196JMM", "NDARKY667THK", "NDARMW178UDD", "NDARCA690EBC", "NDARNE758RD6", "NDARPF937BDQ", "NDARCF052AE0", "NDARXE193CZ1", "NDARRU979UBW", "NDARWR247CE1")
no.sub <- length(subject.names)
no.sub
setwd("/Users/ss2569/Desktop/bolds1-6_FD015")


# - MovieDM


pb <- txtProgressBar(0, length(subject.names), style = 3) 
for (name in subject.names){
  setTxtProgressBar(pb, name)
  pconn_movie = paste(name, "_scrub020_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
  pconn_rest = paste(name, "_scrub020_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
  movie.mat <- read.csv(pconn_movie, header=FALSE, sep="\t"); movie.mat = as.matrix(movie.mat)
  rest.mat <- read.csv(pconn_rest, header=FALSE, sep="\t"); rest.mat = as.matrix(rest.mat)
  difference = movie.mat - rest.mat
  write.table(difference, paste0("unthresmat_difference___",name, "_MovieDM_bold7-1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.csv"), row.names=FALSE, col.names=FALSE, sep=",")
}
close(pb)


# -------------- Create movie-rest difference pconns with FULL DATASET (WITHOUT applying a threshold) ----------
# - MovieDM
subject.names = c("NDARAE012DGA", "NDARAG340ERT", "NDARAV610EY3", "NDARBE123PWH", "NDARBG188RA5", "NDARBK082PDD", "NDARBK638HLZ", "NDARBU928LV0", "NDARCA690EBC", "NDARCG159AAP", "NDARCG808HDJ", "NDARCL590LPD", "NDARCM135DVC", "NDARCM302VJ1", "NDARCR582GKJ", "NDARCU118LMX", "NDARCW933FD5", "NDARDC704GKW", "NDARDH086ZKK", "NDARDL511UND", "NDARDR067YMC", "NDARDV245WJG", "NDARDY150ZP9", "NDAREC964CRA", "NDAREE675XRY", "NDAREK801BPB", "NDARFG851ZNZ", "NDARFM619GTV", "NDARFM749LF3", "NDARFV780ABD", "NDARFW972KFQ", "NDARFY009MNL", "NDARGB000CW8", "NDARGB441VVD", "NDARGE536BGD", "NDARGJ395FKP", "NDARGK041TPB", "NDARGL800LDW", "NDARGM196JMM", "NDARGX443CEU", "NDARHB764VZ2", "NDARHC825ZFZ", "NDARHD931FNA", "NDARHR372GJ7", "NDARHX963YU1", "NDARJC010YYF", "NDARJE686DJL", "NDARJF517HC8", "NDARJL303FKR", "NDARJP444DZM", "NDARJV268PNW", "NDARJV377HG4", "NDARJX258XF0", "NDARJZ679KXJ", "NDARKF909WM5", "NDARKP815KPZ", "NDARKY667THK", "NDARLF446MT5", "NDARLL720BGU", "NDARLM196YRG", "NDARLR030EW6", "NDARLY483UNZ", "NDARMA449JDZ", "NDARMA449YB6", "NDARMH249AWF", "NDARMM137PT6", "NDARMT784NED", "NDARMU053YEU", "NDARMV319CAT", "NDARMV605LGH", "NDARMW178UDD", "NDARND348HB3", "NDARNE758RD6", "NDARNF873FCV", "NDARNH147WGN", "NDARNL134VF0", "NDARNR734JZH", "NDARNT541VT2", "NDARPC817XZ5", "NDARPE056ACA", "NDARPF937BDQ", "NDARPL215MTH", "NDARPW577WJ7", "NDARPW786GC4", "NDARRC295CHW", "NDARRD326KB9", "NDARRG199RU4", "NDARRJ989YPA", "NDARRK213WCF", "NDARRK882CLT", "NDARRP818DWL", "NDARRU979UBW", "NDARRV480PU1", "NDARRW680PHD", "NDARRW940BL6", "NDARRY280KNW", "NDARTE785ZMJ", "NDARTG679NKQ", "NDARTH473LF8", "NDARTK933KL9", "NDARTU777GVV", "NDARTW889JN9", "NDARTX659HAF", "NDARUC851WHU", "NDARUG323DM3", "NDARUL456EER", "NDARUM791WPF", "NDARUP249AMD", "NDARUR987CDM", "NDARUT470BM4", "NDARUV041YCY", "NDARUW816MP3", "NDARVB151GXF", "NDARVC195NLH", "NDARWA622HHZ", "NDARWG798MJG", "NDARWH725TXP", "NDARWN523GVF", "NDARWP595TE6", "NDARWR247CE1", "NDARWR678HLF", "NDARXE193CZ1", "NDARXF203DCD", "NDARXH597ML1", "NDARXR637JER", "NDARXU018RGY", "NDARXV294YRJ", "NDARXY532ZTT", "NDARXZ902NFM", "NDARYA503XVQ", "NDARYH697TPA", "NDARYL124VM6", "NDARYL758JGG", "NDARYR829KD8", "NDARYU120NDA", "NDARZE963MEU", "NDARZJ016GL0", "NDARZW930MF2")
no.sub <- length(subject.names)
no.sub
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2_pconn")

pb <- txtProgressBar(0, length(subject.names), style = 3) 
for (name in subject.names){
  setTxtProgressBar(pb, name)
  pconn_movie = paste(name, "_bold7_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
  pconn_rest = paste(name, "_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
  movie.mat <- read.csv(pconn_movie, header=FALSE, sep="\t"); movie.mat = as.matrix(movie.mat)
  rest.mat <- read.csv(pconn_rest, header=FALSE, sep="\t"); rest.mat = as.matrix(rest.mat)
  difference = movie.mat - rest.mat
  write.table(difference, paste0("unthresmat_difference___",name, "_MovieDM_bold7-1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.csv"), row.names=FALSE, col.names=FALSE, sep=",")
}
close(pb)



# -------- Create movie-rest difference pconns with threshold using a mask (WITH a threshold) -----------
#--- Output is Pconn File -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate")
mask <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
subject.names = c("NDARAE012DGA", "NDARAG340ERT", "NDARAV610EY3", "NDARBE123PWH", "NDARBG188RA5", "NDARBK082PDD", "NDARBK638HLZ", "NDARBU928LV0", "NDARCA153NKE", "NDARCA690EBC", "NDARCF052AE0", "NDARCG159AAP", "NDARCG808HDJ", "NDARCL590LPD", "NDARCM135DVC", "NDARCM302VJ1", "NDARCR582GKJ", "NDARCU118LMX", "NDARCW933FD5", "NDARCW963FP9", "NDARDC704GKW", "NDARDH086ZKK", "NDARDL511UND", "NDARDR067YMC", "NDARDV245WJG", "NDARDY150ZP9", "NDAREC964CRA", "NDAREE675XRY", "NDAREK801BPB", "NDARFG851ZNZ", "NDARFM619GTV", "NDARFM749LF3", "NDARFV780ABD", "NDARFW972KFQ", "NDARFY009MNL", "NDARGB000CW8", "NDARGB441VVD", "NDARGE536BGD", "NDARGJ395FKP", "NDARGK041TPB", "NDARGL800LDW", "NDARGM196JMM", "NDARGX443CEU", "NDARGZ038DRL", "NDARHB764VZ2", "NDARHC825ZFZ", "NDARHD931FNA", "NDARHR372GJ7", "NDARHU896TWV", "NDARHW270BD0", "NDARHX963YU1", "NDARJC010YYF", "NDARJE686DJL", "NDARJF517HC8", "NDARJL303FKR", "NDARJP444DZM", "NDARJV268PNW", "NDARJV377HG4", "NDARJX258XF0", "NDARJZ679KXJ", "NDARKF909WM5", "NDARKN509RP9", "NDARKP815KPZ", "NDARKY667THK", "NDARLF446MT5", "NDARLL720BGU", "NDARLM196YRG", "NDARLR030EW6", "NDARLY483UNZ", "NDARLZ701LJ3", "NDARMA449JDZ", "NDARMA449YB6", "NDARMH249AWF", "NDARMK825WAX", "NDARMM137PT6", "NDARMT784NED", "NDARMU053YEU", "NDARMV319CAT", "NDARMV605LGH", "NDARMW178UDD", "NDARND348HB3", "NDARNE758RD6", "NDARNF873FCV", "NDARNH147WGN", "NDARNL134VF0", "NDARNR734JZH", "NDARNT541VT2", "NDARPC817XZ5", "NDARPE056ACA", "NDARPF937BDQ", "NDARPL215MTH", "NDARPW577WJ7", "NDARPW786GC4", "NDARRC295CHW", "NDARRD326KB9", "NDARRG199RU4", "NDARRJ989YPA", "NDARRK213WCF", "NDARRK882CLT", "NDARRP818DWL", "NDARRU979UBW", "NDARRV480PU1", "NDARRW680PHD", "NDARRW940BL6", "NDARRY006EMB", "NDARRY280KNW", "NDARTE785ZMJ", "NDARTG679NKQ", "NDARTH473LF8", "NDARTK933KL9", "NDARTU777GVV", "NDARTW889JN9", "NDARTX659HAF", "NDARUC851WHU", "NDARUG323DM3", "NDARUJ779NM0", "NDARUL456EER", "NDARUM791WPF", "NDARUP249AMD", "NDARUR987CDM", "NDARUT470BM4", "NDARUV041YCY", "NDARUW816MP3", "NDARVB151GXF", "NDARVC195NLH", "NDARVC711ZK0", "NDARVT488RXJ", "NDARWA622HHZ", "NDARWG798MJG", "NDARWH725TXP", "NDARWN523GVF", "NDARWP595TE6", "NDARWR247CE1", "NDARWR678HLF", "NDARXB692PXC", "NDARXD502MC1", "NDARXE193CZ1", "NDARXF203DCD", "NDARXH597ML1", "NDARXR346UT5", "NDARXR637JER", "NDARXU018RGY", "NDARXV294YRJ", "NDARXY532ZTT", "NDARXZ902NFM", "NDARYA503XVQ", "NDARYA955CY1", "NDARYH697TPA", "NDARYL124VM6", "NDARYL758JGG", "NDARYM277DEA", "NDARYR829KD8", "NDARYU120NDA", "NDARZE963MEU", "NDARZJ016GL0", "NDARZM903TNL", "NDARZW930MF2")
no.sub <- length(subject.names)

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn")
fc.edges <-matrix(0, nrow=718, ncol=no.sub)
pb <- txtProgressBar(0, length(subject.names), style = 3) 
lower_mat <- matrix(0,nrow=257403)

for (name in subject.names){
  setTxtProgressBar(pb, name)
  pconn_movie = paste(name, "_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
  pconn_rest = paste(name, "_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
  movie.mat <- read.csv(pconn_movie, header=FALSE, sep="\t"); movie.mat = as.matrix(movie.mat)
  rest.mat <- read.csv(pconn_rest, header=FALSE, sep="\t"); rest.mat = as.matrix(rest.mat)
  
  movie_sig<-matrix(0,nrow=718,ncol=718)
  movie_sig<-ifelse(mask==1,movie.mat,0)
  rest_sig<-matrix(0,nrow=718,ncol=718)
  rest_sig<-ifelse(mask==1,rest.mat,0)
  difference = movie_sig - rest_sig
  write.table(difference, paste0("difference___",name, "_bold6-1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.csv"), row.names=FALSE, col.names=FALSE, sep=",")
}
close(pb)

# Now create the mean across the movie-rest difference files
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn")
files = NULL; filesList = NULL
files <- list.files(pattern = "difference")  #load the file names into the workspace
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE)
})

files.array = array(unlist(filesList), dim=c(718, 718, 157))
dim(files.array)
difference.array = rowSums(files.array, dims = 2)
difference.array = difference.array/157
diag(difference.array) <- max(difference.array)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(difference.array, paste0("fcmatrices_movie_rest_n157_mean_pmask_term2_sum_1050iter_p1.9e-07_pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")


## Now create mean fc per edge to build scalar file

#--- Output is Scalar File -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn")
movie.rest.difference <- read.csv("fcmatrices_movie_rest_n157_mean_pmask_term2_sum_1050iter_p1.9e-07_pconn.csv", header=FALSE) ; movie.rest.difference <- as.matrix(movie.rest.difference); diag(movie.rest.difference) <- 0

no.node=718
fc.edges <-matrix(0, nrow=no.node, ncol=1)

for (i in 1:ncol(movie.rest.difference)){
  sum.edges = sum(movie.rest.difference[,i]); num.edges <- sum(movie.rest.difference[i,]!=0)
  mean.fc <- sum.edges/num.edges
  fc.edges[i] <- mean.fc
}

setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(fc.edges, paste0("fcmatrices_movie_rest_n157_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar.csv"), row.names=FALSE, col.names=FALSE, sep=",")


