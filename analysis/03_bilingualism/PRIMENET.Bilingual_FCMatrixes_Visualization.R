#--- Bilingual Analyses

#---------------------------------------------------------------
#-----------  Sum: Movie1 + Movie 2 ----------------------------
#---------------------------------------------------------------
# -------------- Create movie-rest difference pconns with TRAINING, i.e., 80% of data  (WITHOUT applying a threshold) ----------

#--- Create individual unthresholded pconns -------
subject.names = c("NDARAE012DGA", "NDARBK082PDD", "NDARCG159AAP", "NDARCM302VJ1", "NDARCW933FD5", "NDARDC704GKW", "NDARDH086ZKK", "NDARDL511UND", "NDAREK801BPB", "NDARGB441VVD", "NDARGL800LDW", "NDARGX443CEU", "NDARHC825ZFZ", "NDARHD931FNA", "NDARJF517HC8", "NDARJL303FKR", "NDARLL720BGU", "NDARLR030EW6", "NDARMV319CAT", "NDARMV605LGH", "NDARNL134VF0", "NDARPF937BDQ", "NDARRC295CHW", "NDARRK882CLT", "NDARRV480PU1", "NDARUC851WHU", "NDARUP249AMD", "NDARUR987CDM", "NDARWR247CE1", "NDARAG340ERT", "NDARAV610EY3", "NDARBE123PWH", "NDARBK638HLZ", "NDARBU928LV0", "NDARDV245WJG", "NDARDY150ZP9", "NDARLY483UNZ", "NDARMT784NED", "NDARND348HB3", "NDARNE758RD6", "NDARNF873FCV", "NDARPC817XZ5", "NDARPE056ACA", "NDARPL215MTH", "NDARPW577WJ7", "NDARPW786GC4", "NDARRD326KB9", "NDARRG199RU4", "NDARRW680PHD", "NDARRW940BL6", "NDARRY280KNW", "NDARTG679NKQ", "NDARUG323DM3", "NDARUL456EER", "NDARUV041YCY", "NDARUW816MP3", "NDARVB151GXF", "NDARZW930MF2")
no.sub <- length(subject.names)
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn_thresholded")
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie1+movie2_unthresholded")

pb <- txtProgressBar(0, length(subject.names), style = 3) 
for (name in subject.names){
  setTxtProgressBar(pb, name)
  pconn_movie1 = paste(name, "_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
  pconn_movie2 = paste(name, "_bold7_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
  movie1.mat <- read.csv(pconn_movie1, header=FALSE, sep="\t"); movie1.mat = as.matrix(movie1.mat)
  movie2.mat <- read.csv(pconn_movie2, header=FALSE, sep="\t"); movie2.mat = as.matrix(movie2.mat)
  sum = (movie1.mat + movie2.mat)/2
  write.table(sum, paste0("unthresmat_difference___",name, "_Movie1+Movie2_bold6+7_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.csv"), row.names=FALSE, col.names=FALSE, sep=",")
}
close(pb)

#---------------------------------------------------------------
#-- Full FC Movie - Bilingual-Monolinguals Unthresholded - n=58 -
#---------------------------------------------------------------
library(lattice)
library(ggplot2)
library(reshape2)
library(abind)

# --- Bilinguals first: Create mean fcmatrix for the movie-rest difference
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie1+movie2_unthresholded")
subject.names = c("NDARAE012DGA|NDARBK082PDD|NDARCG159AAP|NDARCM302VJ1|NDARCW933FD5|NDARDC704GKW|NDARDH086ZKK|NDARDL511UND|NDAREK801BPB|NDARGB441VVD|NDARGL800LDW|NDARGX443CEU|NDARHC825ZFZ|NDARHD931FNA|NDARJF517HC8|NDARJL303FKR|NDARLL720BGU|NDARLR030EW6|NDARMV319CAT|NDARMV605LGH|NDARNL134VF0|NDARPF937BDQ|NDARRC295CHW|NDARRK882CLT|NDARRV480PU1|NDARUC851WHU|NDARUP249AMD|NDARUR987CDM|NDARWR247CE1")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "unthresmat_difference"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = ",")
})

no.sub = length(filesList)
no.sub

array.list <- abind(filesList)
BL_mat <-array(array.list,dim= c(718,718,no.sub))
dim(BL_mat)

mean_BL_mat = rowSums(BL_mat, dims = 2)
mean_BL_mat = mean_BL_mat/no.sub
diag(mean_BL_mat) <- max(mean_BL_mat)
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_BL_mat, paste0("fcmatrix_unthresholded_SUM_BL_n29_MovieTP_bold7_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# --- Monolinguals: Create mean fcmatrix for the movie-rest difference
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie1+movie2_unthresholded")
subject.names = c("NDARAG340ERT|NDARAV610EY3|NDARBE123PWH|NDARBK638HLZ|NDARBU928LV0|NDARDV245WJG|NDARDY150ZP9|NDARLY483UNZ|NDARMT784NED|NDARND348HB3|NDARNE758RD6|NDARNF873FCV|NDARPC817XZ5|NDARPE056ACA|NDARPL215MTH|NDARPW577WJ7|NDARPW786GC4|NDARRD326KB9|NDARRG199RU4|NDARRW680PHD|NDARRW940BL6|NDARRY280KNW|NDARTG679NKQ|NDARUG323DM3|NDARUL456EER|NDARUV041YCY|NDARUW816MP3|NDARVB151GXF|NDARZW930MF2")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "unthresmat_difference"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = ",")
})

no.sub = length(filesList)
no.sub

array.list <- abind(filesList)
ML_mat <-array(array.list,dim= c(718,718,no.sub))
dim(ML_mat)

mean_ML_mat = rowSums(ML_mat, dims = 2)
mean_ML_mat = mean_ML_mat/no.sub
diag(mean_ML_mat) <- max(mean_ML_mat)
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_ML_mat, paste0("fcmatrix_unthresholded_SUM_ML_n29_MovieTP_bold7_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# ---- Bilingual - Monolingual
setwd("/Users/ss2569/Desktop/PRIMENET_Bilingual")
bilNet <- read.csv("fcmatrix_unthresholded_SUM_BL_n29_MovieTP_bold7_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE, sep=",")
monNet <- read.csv("fcmatrix_unthresholded_SUM_ML_n29_MovieTP_bold7_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE, sep=",")
differenceNet = bilNet - monNet
write.table(differenceNet, paste0("fcmatrix_difference_SUM_unthresholded_BL-ML_n58_MovieTP_bold7_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# --------- Reorder pconn using script PRIMENET.ciftiConversion -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/PRIMENET_Bilingual")
matNet <- read.csv("fcmatrix_difference_SUM_unthresholded_BL-ML_n58_MovieTP_bold7_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
matNet = as.matrix(matNet)
Network <- c(1:718)
rownames(matNet) <- Network
colnames(matNet) <- Network
dim(matNet)
diag(matNet) <- 1

print(matNet)
longData<-melt(matNet)
#longData<-longData[longData$value!=0,]
longData$Var2 = as.factor(longData$Var2)
max(longData$value) # 1
min(longData$value) # -0.766314


p = ggplot(data = longData, aes(Var1, forcats::fct_rev(Var2)))+
  geom_raster(aes(fill=value)) +
  scale_fill_gradientn(limit = c(-1,1), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "white", "#FDD5C0", "#F29B77",  "#A81627")) +
  #scale_fill_gradientn(limit = c(-1,1), colours = c("#63F0FC", "#1C58F5", "#001CD5", "#000D67", "#000000", "#4B0E08",  "#BA0001", "#EA5B26", "#FEF349")) +
  theme_classic()+ 
  theme(axis.text.x = element_text()) +
  theme(axis.text.y = element_text()) + 
  theme(axis.text.x = element_text()) +
  theme(axis.text.y = element_text()) +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        panel.grid.major = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank(),
        axis.ticks = element_blank(),
        legend.justification = c(1, 0),
        legend.position = c(1, 2), # to visualize legend change to legend.position = c(1, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 11, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("fcmatrix_unthresholded_SUM_difference_BL-ML_n59_MovieDM_bold7-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()





#---------------------------------------------------------------
#-- Full FC Rest - Bilingual-Monolinguals Unthresholded - n=58 -
#---------------------------------------------------------------
library(lattice)
library(ggplot2)
library(reshape2)
library(abind)

# --- Bilinguals first: Create mean fcmatrix for the movie-rest difference
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_rest1_pconn")
subject.names = c("NDARAE012DGA|NDARBK082PDD|NDARCG159AAP|NDARCM302VJ1|NDARCW933FD5|NDARDC704GKW|NDARDH086ZKK|NDARDL511UND|NDAREK801BPB|NDARGB441VVD|NDARGL800LDW|NDARGX443CEU|NDARHC825ZFZ|NDARHD931FNA|NDARJF517HC8|NDARJL303FKR|NDARLL720BGU|NDARLR030EW6|NDARMV319CAT|NDARMV605LGH|NDARNL134VF0|NDARPF937BDQ|NDARRC295CHW|NDARRK882CLT|NDARRV480PU1|NDARUC851WHU|NDARUP249AMD|NDARUR987CDM|NDARWR247CE1")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = "\t")
})

no.sub = length(filesList)
no.sub

array.list <- abind(filesList)
BL_mat <-array(array.list,dim= c(718,718,no.sub))
dim(BL_mat)

mean_BL_mat = rowSums(BL_mat, dims = 2)
mean_BL_mat = mean_BL_mat/no.sub
diag(mean_BL_mat) <- max(mean_BL_mat)
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_BL_mat, paste0("fcmatrix_unthresholded_BL_n29_Rest1_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# --- Monolinguals: Create mean fcmatrix for the movie-rest difference
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_rest1_pconn")
subject.names = c("NDARAG340ERT|NDARAV610EY3|NDARBE123PWH|NDARBK638HLZ|NDARBU928LV0|NDARDV245WJG|NDARDY150ZP9|NDARLY483UNZ|NDARMT784NED|NDARND348HB3|NDARNE758RD6|NDARNF873FCV|NDARPC817XZ5|NDARPE056ACA|NDARPL215MTH|NDARPW577WJ7|NDARPW786GC4|NDARRD326KB9|NDARRG199RU4|NDARRW680PHD|NDARRW940BL6|NDARRY280KNW|NDARTG679NKQ|NDARUG323DM3|NDARUL456EER|NDARUV041YCY|NDARUW816MP3|NDARVB151GXF|NDARZW930MF2")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = "\t")
})

no.sub = length(filesList)
no.sub

array.list <- abind(filesList)
ML_mat <-array(array.list,dim= c(718,718,no.sub))
dim(ML_mat)

mean_ML_mat = rowSums(ML_mat, dims = 2)
mean_ML_mat = mean_ML_mat/no.sub
diag(mean_ML_mat) <- max(mean_ML_mat)
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_ML_mat, paste0("fcmatrix_unthresholded_ML_n29_Rest1_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# ---- Bilingual - Monolingual
setwd("/Users/ss2569/Desktop/PRIMENET_Bilingual")
bilNet <- read.csv("fcmatrix_unthresholded_BL_n29_Rest1_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE, sep=",")
monNet <- read.csv("fcmatrix_unthresholded_ML_n29_Rest1_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE, sep=",")
differenceNet = bilNet - monNet
write.table(differenceNet, paste0("fcmatrix_difference_unthresholded_BL-ML_n58_Rest1_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# --------- Reorder pconn using script PRIMENET.ciftiConversion -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/PRIMENET_Bilingual")
matNet <- read.csv("fcmatrix_difference_unthresholded_BL-ML_n58_Rest1_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
matNet = as.matrix(matNet)
Network <- c(1:718)
rownames(matNet) <- Network
colnames(matNet) <- Network
dim(matNet)
diag(matNet) <- 1

print(matNet)
longData<-melt(matNet)
#longData<-longData[longData$value!=0,]
longData$Var2 = as.factor(longData$Var2)
max(longData$value) # 1
min(longData$value) # -0.766314


p = ggplot(data = longData, aes(Var1, forcats::fct_rev(Var2)))+
  geom_raster(aes(fill=value)) +
  scale_fill_gradientn(limit = c(-1,1), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "white", "#FDD5C0", "#F29B77",  "#A81627")) +
  #scale_fill_gradientn(limit = c(-1,1), colours = c("#63F0FC", "#1C58F5", "#001CD5", "#000D67", "#000000", "#4B0E08",  "#BA0001", "#EA5B26", "#FEF349")) +
  theme_classic()+ 
  theme(axis.text.x = element_text()) +
  theme(axis.text.y = element_text()) + 
  theme(axis.text.x = element_text()) +
  theme(axis.text.y = element_text()) +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        panel.grid.major = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank(),
        axis.ticks = element_blank(),
        legend.justification = c(1, 0),
        legend.position = c(1, 2), # to visualize legend change to legend.position = c(1, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 11, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("fcmatrix_unthresholded_difference_BL-ML_n59_Rest1_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()