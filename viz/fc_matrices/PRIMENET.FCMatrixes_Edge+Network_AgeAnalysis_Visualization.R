#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
library(ggplot2)
library(extrafont)
require(plyr)
library(ggplot2)
library(ggsignif)


#---------------------------------------------------------------
#------- Full FC - Movie-Rest Unthresholded --------------------
#---------------------------------------------------------------


#----------------------- 6-7-year-olds --------------------------
# --------- Create mean fcmatrix for the movie-rest difference
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn_unthresholded")
subject.names = c("NDARAE012DGA|NDARCA153NKE|NDARGL800LDW|NDARKP815KPZ|NDARLL720BGU|NDARUG323DM3|NDARUV041YCY|NDARXB692PXC|NDARYL124VM6|NDARCM135DVC|NDARDC704GKW|NDARDV245WJG|NDAREK801BPB|NDARFM749LF3|NDARGX443CEU|NDARGZ038DRL|NDARHD931FNA|NDARJE686DJL|NDARJV377HG4|NDARKN509RP9|NDARRY280KNW|NDARUW816MP3|NDARVB151GXF|NDARVC711ZK0|NDARXR346UT5|NDARXU018RGY")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "unthresmat"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = ",")
})

no.sub = length(filesList)
no.sub # 26

array.list <- abind(filesList)
difference_6_7yearolds <-array(array.list,dim= c(718,718,no.sub))
dim(difference_6_7yearolds)

mean_difference_6_7yearolds = rowSums(difference_6_7yearolds, dims = 2)
mean_difference_6_7yearolds = mean_difference_6_7yearolds/no.sub
diag(mean_difference_6_7yearolds) <- max(mean_difference_6_7yearolds)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(mean_difference_6_7yearolds, paste0("6-7yearolds_fcmatrix_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# --------- Reorder pconn using script PRIMENET.ciftiVisualization -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
matNet <- read.csv("6-7yearolds_fcmatrix_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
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
min(longData$value) # -0.796032


p = ggplot(data = longData, aes(Var1, forcats::fct_rev(Var2)))+
  #geom_tile(color = "white") +
  geom_raster(aes(fill=value)) +
  #scale_fill_gradient2(low = "blue", high = "black", mid = "red", 
  #                     midpoint = 0, limit = c(-4.,1.2), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  #scale_fill_viridis(limit = c(-1,1), name="Mean FC (Fz)") +
  #scale_fill_gradientn(limit = c(-1.5,1.5), colours = c("#00E7FF", "#0051FF", "#0004AF", "#000143", "#2B0000",  "#BA0001", "#FF3F01",  "#F3E803")) +
  scale_fill_gradientn(limit = c(-1,1), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "white", "#FDD5C0", "#F29B77",  "#A81627")) +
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
        legend.position = c(2, 0.7), # to create legend change to legend.position = c(1, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("6-7yearolds_fcmatrix_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()



#----------------------- 11-12-year-olds --------------------------
# --------- Create mean fcmatrix for the movie-rest difference
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn_unthresholded")
subject.names = c("NDARAV610EY3|NDARCF052AE0|NDARCW933FD5|NDAREE675XRY|NDARGB000CW8|NDARGK041TPB|NDARHU896TWV|NDARKF909WM5|NDARMA449YB6|NDARMK825WAX|NDARNE758RD6|NDARNR734JZH|NDARRG199RU4|NDARRK882CLT|NDARRU979UBW|NDARTH473LF8|NDARUJ779NM0|NDARXZ902NFM|NDARYA503XVQ|NDARYM277DEA|NDARBG188RA5|NDARCA690EBC|NDARCL590LPD|NDARDY150ZP9|NDARFW972KFQ|NDARRC295CHW|NDARRW680PHD|NDARUR987CDM|NDARXR637JER")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "unthresmat"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = ",")
})

no.sub = length(filesList)
no.sub # 29

array.list <- abind(filesList)
difference_11_12yearolds <-array(array.list,dim= c(718,718,no.sub))
dim(difference_11_12yearolds)

mean_difference_11_12yearolds = rowSums(difference_11_12yearolds, dims = 2)
mean_difference_11_12yearolds = mean_difference_11_12yearolds/no.sub
diag(mean_difference_11_12yearolds) <- max(mean_difference_11_12yearolds)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(mean_difference_11_12yearolds, paste0("11-12yearolds_fcmatrix_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# --------- Reorder pconn using script PRIMENET.ciftiVisualization -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
matNet <- read.csv("11-12yearolds_fcmatrix_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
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
min(longData$value) # -0.714118


p = ggplot(data = longData, aes(Var1, forcats::fct_rev(Var2)))+
  #geom_tile(color = "white") +
  geom_raster(aes(fill=value)) +
  #scale_fill_gradient2(low = "blue", high = "black", mid = "red", 
  #                     midpoint = 0, limit = c(-4.,1.2), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  #scale_fill_viridis(limit = c(-1,1), name="Mean FC (Fz)") +
  #scale_fill_gradientn(limit = c(-1.5,1.5), colours = c("#00E7FF", "#0051FF", "#0004AF", "#000143", "#2B0000",  "#BA0001", "#FF3F01",  "#F3E803")) +
  scale_fill_gradientn(limit = c(-1,1), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "white", "#FDD5C0", "#F29B77",  "#A81627")) +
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
        legend.position = c(2, 0.7), # to create legend change to legend.position = c(1, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("11-12yearolds_fcmatrix_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()





#----------------------- 16-17-year-olds --------------------------
# --------- Create mean fcmatrix for the movie-rest difference
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn_unthresholded")
subject.names = c("NDARFM619GTV|NDARMA449JDZ|NDARTG679NKQ|NDARTX659HAF|NDARWR247CE1|NDARWR678HLF|NDARGB441VVD|NDARKY667THK|NDARMV319CAT|NDARNF873FCV|NDARRJ989YPA|NDARUC851WHU|NDARUM791WPF|NDARVC195NLH|NDARVT488RXJ|NDARXV294YRJ")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "unthresmat"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = ",")
})

no.sub = length(filesList)
no.sub # 16

array.list <- abind(filesList)
difference_16_17yearolds <-array(array.list,dim= c(718,718,no.sub))
dim(difference_16_17yearolds)

mean_difference_16_17yearolds = rowSums(difference_16_17yearolds, dims = 2)
mean_difference_16_17yearolds = mean_difference_16_17yearolds/no.sub
diag(mean_difference_16_17yearolds) <- max(mean_difference_16_17yearolds)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(mean_difference_16_17yearolds, paste0("16-17yearolds_fcmatrix_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# --------- Reorder pconn using script PRIMENET.ciftiVisualization -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
matNet <- read.csv("16-17yearolds_fcmatrix_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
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
min(longData$value) # -0.989158


p = ggplot(data = longData, aes(Var1, forcats::fct_rev(Var2)))+
  #geom_tile(color = "white") +
  geom_raster(aes(fill=value)) +
  #scale_fill_gradient2(low = "blue", high = "black", mid = "red", 
  #                     midpoint = 0, limit = c(-4.,1.2), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  #scale_fill_viridis(limit = c(-1,1), name="Mean FC (Fz)") +
  #scale_fill_gradientn(limit = c(-1.5,1.5), colours = c("#00E7FF", "#0051FF", "#0004AF", "#000143", "#2B0000",  "#BA0001", "#FF3F01",  "#F3E803")) +
  scale_fill_gradientn(limit = c(-1,1), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "white", "#FDD5C0", "#F29B77",  "#A81627")) +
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
        legend.position = c(2, 0.7), # to create legend change to legend.position = c(1, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("16-17yearolds_fcmatrix_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()




#---------------------------------------------------------------
#------- Full FC - Movie-Rest Thresholded --------------------
#---------------------------------------------------------------
#----------------------- 6-7-year-olds --------------------------
# Note that the step to calculate difference between difference and difference for each subject was already calculated
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn_thresholded")
subject.names = c("NDARAE012DGA|NDARCA153NKE|NDARGL800LDW|NDARKP815KPZ|NDARLL720BGU|NDARUG323DM3|NDARUV041YCY|NDARXB692PXC|NDARYL124VM6|NDARCM135DVC|NDARDC704GKW|NDARDV245WJG|NDAREK801BPB|NDARFM749LF3|NDARGX443CEU|NDARGZ038DRL|NDARHD931FNA|NDARJE686DJL|NDARJV377HG4|NDARKN509RP9|NDARRY280KNW|NDARUW816MP3|NDARVB151GXF|NDARVC711ZK0|NDARXR346UT5|NDARXU018RGY")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "difference"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = ",")
})

no.sub = length(filesList)
no.sub # 26

array.list <- abind(filesList)
difference_6_7yearolds <-array(array.list,dim= c(718,718,no.sub))
dim(difference_6_7yearolds)

mean_difference_6_7yearolds = rowSums(difference_6_7yearolds, dims = 2)
mean_difference_6_7yearolds = mean_difference_6_7yearolds/no.sub
diag(mean_difference_6_7yearolds) <- max(mean_difference_6_7yearolds)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(mean_difference_6_7yearolds, paste0("6-7yearolds_fcmatrix_thresholded_difference_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# --------- Reorder pconn using script PRIMENET.ciftiVisualization -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
matNet <- read.csv("6-7yearolds_fcmatrix_thresholded_difference_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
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
min(longData$value) # -0.796032


p = ggplot(data = longData, aes(Var1, forcats::fct_rev(Var2)))+
  #geom_tile(color = "white") +
  geom_raster(aes(fill=value)) +
  #scale_fill_gradient2(low = "blue", high = "black", mid = "red", 
  #                     midpoint = 0, limit = c(-4.,1.2), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  #scale_fill_viridis(limit = c(-1,1), name="Mean FC (Fz)") +
  #scale_fill_gradientn(limit = c(-1.5,1.5), colours = c("#00E7FF", "#0051FF", "#0004AF", "#000143", "#2B0000",  "#BA0001", "#FF3F01",  "#F3E803")) +
  scale_fill_gradientn(limit = c(-1,1), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "white", "#FDD5C0", "#F29B77",  "#A81627")) +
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
        legend.position = c(2, 0.7), # to create legend change to legend.position = c(1, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("6-7yearolds_fcmatrix_thresholded_difference_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()




#----------------------- 11-12-year-olds --------------------------
# Note that the step to calculate difference between difference and difference for each subject was already calculated
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn_thresholded")
subject.names = c("NDARAV610EY3|NDARCF052AE0|NDARCW933FD5|NDAREE675XRY|NDARGB000CW8|NDARGK041TPB|NDARHU896TWV|NDARKF909WM5|NDARMA449YB6|NDARMK825WAX|NDARNE758RD6|NDARNR734JZH|NDARRG199RU4|NDARRK882CLT|NDARRU979UBW|NDARTH473LF8|NDARUJ779NM0|NDARXZ902NFM|NDARYA503XVQ|NDARYM277DEA|NDARBG188RA5|NDARCA690EBC|NDARCL590LPD|NDARDY150ZP9|NDARFW972KFQ|NDARRC295CHW|NDARRW680PHD|NDARUR987CDM|NDARXR637JER")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "difference"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = ",")
})

no.sub = length(filesList)
no.sub # 29

array.list <- abind(filesList)
difference_11_12yearolds <-array(array.list,dim= c(718,718,no.sub))
dim(difference_11_12yearolds)

mean_difference_11_12yearolds = rowSums(difference_11_12yearolds, dims = 2)
mean_difference_11_12yearolds = mean_difference_11_12yearolds/no.sub
diag(mean_difference_11_12yearolds) <- max(mean_difference_11_12yearolds)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(mean_difference_11_12yearolds, paste0("11-12yearolds_fcmatrix_thresholded_difference_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# --------- Reorder pconn using script PRIMENET.ciftiVisualization -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
matNet <- read.csv("11-12yearolds_fcmatrix_thresholded_difference_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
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
min(longData$value) # -0.714118


p = ggplot(data = longData, aes(Var1, forcats::fct_rev(Var2)))+
  #geom_tile(color = "white") +
  geom_raster(aes(fill=value)) +
  #scale_fill_gradient2(low = "blue", high = "black", mid = "red", 
  #                     midpoint = 0, limit = c(-4.,1.2), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  #scale_fill_viridis(limit = c(-1,1), name="Mean FC (Fz)") +
  #scale_fill_gradientn(limit = c(-1.5,1.5), colours = c("#00E7FF", "#0051FF", "#0004AF", "#000143", "#2B0000",  "#BA0001", "#FF3F01",  "#F3E803")) +
  scale_fill_gradientn(limit = c(-1,1), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "white", "#FDD5C0", "#F29B77",  "#A81627")) +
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
        legend.position = c(2, 0.7), # to create legend change to legend.position = c(1, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("11-12yearolds_fcmatrix_thresholded_difference_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()




#----------------------- 16-17-year-olds --------------------------
# Note that the step to calculate difference between difference and difference for each subject was already calculated
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn_thresholded")
subject.names = c("NDARFM619GTV|NDARMA449JDZ|NDARTG679NKQ|NDARTX659HAF|NDARWR247CE1|NDARWR678HLF|NDARGB441VVD|NDARKY667THK|NDARMV319CAT|NDARNF873FCV|NDARRJ989YPA|NDARUC851WHU|NDARUM791WPF|NDARVC195NLH|NDARVT488RXJ|NDARXV294YRJ")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "difference"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = ",")
})

no.sub = length(filesList)
no.sub # 16

array.list <- abind(filesList)
difference_16_17yearolds <-array(array.list,dim= c(718,718,no.sub))
dim(difference_16_17yearolds)

mean_difference_16_17yearolds = rowSums(difference_16_17yearolds, dims = 2)
mean_difference_16_17yearolds = mean_difference_16_17yearolds/no.sub
diag(mean_difference_16_17yearolds) <- max(mean_difference_16_17yearolds)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
write.table(mean_difference_16_17yearolds, paste0("16-17yearolds_fcmatrix_thresholded_difference_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# --------- Reorder pconn using script PRIMENET.ciftiVisualization -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
matNet <- read.csv("16-17yearolds_fcmatrix_thresholded_difference_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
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
min(longData$value) # -0.989158


p = ggplot(data = longData, aes(Var1, forcats::fct_rev(Var2)))+
  #geom_tile(color = "white") +
  geom_raster(aes(fill=value)) +
  #scale_fill_gradient2(low = "blue", high = "black", mid = "red", 
  #                     midpoint = 0, limit = c(-4.,1.2), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  #scale_fill_viridis(limit = c(-1,1), name="Mean FC (Fz)") +
  #scale_fill_gradientn(limit = c(-1.5,1.5), colours = c("#00E7FF", "#0051FF", "#0004AF", "#000143", "#2B0000",  "#BA0001", "#FF3F01",  "#F3E803")) +
  scale_fill_gradientn(limit = c(-1,1), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "white", "#FDD5C0", "#F29B77",  "#A81627")) +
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
        legend.position = c(2, 0.7), # to create legend change to legend.position = c(1, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("16-17yearolds_fcmatrix_thresholded_difference_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()








# ------------------------------------------------------------------------------------
# ----------- FC Matrixes by Network -- Movie1 - Rest1 (Group 1-2) ---------------------
# ------------------------------------------------------------------------------------

# -------------- Group1-2 - Create a 10*10 matrix with FC across networks -------------- 
# ------------------- Calculate average of all Movie 1 - FC Network matrices -----------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn")
subject.names = c("NDARAE012DGA|NDARCA153NKE|NDARGL800LDW|NDARKP815KPZ|NDARLL720BGU|NDARUG323DM3|NDARUV041YCY|NDARXB692PXC|NDARYL124VM6|NDARCM135DVC|NDARDC704GKW|NDARDV245WJG|NDAREK801BPB|NDARFM749LF3|NDARGX443CEU|NDARGZ038DRL|NDARHD931FNA|NDARJE686DJL|NDARJV377HG4|NDARKN509RP9|NDARRY280KNW|NDARUW816MP3|NDARVB151GXF|NDARVC711ZK0|NDARXR346UT5|NDARXU018RGY")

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
write.table(mean_fcNetwork_difference, paste0("Group1_2_mean_fc_byNetwork__n157_difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")



# ---------------- Creatre Correlation Matrix ---------
library(lattice)
library(ggplot2)
library(reshape2)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
matNet <- read.csv("Group1_2_mean_fc_byNetwork__n157_difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE, sep=",")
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
max(melted_cormat$value) # 0.3327102
min(melted_cormat$value) # -0.5320942

p = ggplot(data = melted_cormat, aes(Var1, forcats::fct_rev(Var2), fill = value))+
  geom_tile(color = "white")+
  #scale_fill_gradient2(low = "#A81627", high = "#1E5CA3", mid = "#D8DEE2", 
  #                     midpoint = 0, limit = c(-0.,0.4), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  # scale_fill_viridis(limit = c(-0.4,0.4), name="Mean FC (Fz)") +
  scale_fill_gradientn(limit = c(-0.54,0.56), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "#FDD5C0", "#F29B77",  "#A81627")) +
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

png("cormat_6-7year-olds_mean_fc_byNetwork__n157_Difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()



#---------------------------------------------------------------
#--------------- Full FC Movie-Rest - 6-7-year-olds ------------
#---------------------------------------------------------------
# ---------------- Creatre Correlation Matrix ---------
library(lattice)
library(ggplot2)
library(reshape2)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
matNet <- read.csv("fcmatrices_movie_rest_Group1-2_mean_pmask_term2_sum_1050iter_p1.9e-07_REORDERED.pconn.nii.csv", header=FALSE, sep="")
matNet = as.matrix(matNet)
Network <- c(1:718)
rownames(matNet) <- Network
colnames(matNet) <- Network
max(matNet) # 0.629937
min(matNet) # -0.714118
diag(matNet) <- 1


print(matNet)
longData<-melt(matNet)
#longData<-longData[longData$value!=0,]


longData$Var2 = as.factor(longData$Var2)

# geom_raster(aes(fill=value)) + 
#   scale_fill_gradient(low="blue", high="red") +
#   labs(x="letters", y="LETTERS", title="Matrix") +
#   theme_bw() + theme(axis.text.x=element_text(size=9, angle=0, vjust=0.3),
#                      axis.text.y=element_text(size=9),
#                      plot.title=element_text(size=11))



p = ggplot(data = longData, aes(Var1, forcats::fct_rev(Var2)))+
  #geom_tile(color = "white") +
  geom_raster(aes(fill=value)) +
  #scale_fill_gradient2(low = "blue", high = "black", mid = "red", 
  #                     midpoint = 0, limit = c(-4.,1.2), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  #scale_fill_viridis(limit = c(-1,1), name="Mean FC (Fz)") +
  scale_fill_gradientn(limit = c(-1,1), colours = c("#00E7FF", "#0051FF", "#0004AF", "#000143", "#2B0000",  "#BA0001", "#FF3F01",  "#F3E803")) +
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
        legend.position = c(2, 0.7), # to create legend change to legend.position = c(1, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("cormat_6-7-year-olds_fcmatrices_difference_n157_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()


# -------------- 11-12-year-olds - Create a 10*10 matrix with FC across networks -------------- 
# ------------------- Calculate average of all Movie 1 - FC Network matrices -----------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn")
subject.names = c("NDARAV610EY3|NDARCF052AE0|NDARCW933FD5|NDAREE675XRY|NDARGB000CW8|NDARGK041TPB|NDARHU896TWV|NDARKF909WM5|NDARMA449YB6|NDARMK825WAX|NDARNE758RD6|NDARNR734JZH|NDARRG199RU4|NDARRK882CLT|NDARRU979UBW|NDARTH473LF8|NDARUJ779NM0|NDARXZ902NFM|NDARYA503XVQ|NDARYM277DEA|NDARBG188RA5|NDARCA690EBC|NDARCL590LPD|NDARDY150ZP9|NDARFW972KFQ|NDARRC295CHW|NDARRW680PHD|NDARUR987CDM|NDARXR637JER")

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
write.table(mean_fcNetwork_difference, paste0("Group6_7_mean_fc_byNetwork__n157_difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# ---------------- Creatre Correlation Matrix ---------
library(lattice)
library(ggplot2)
library(reshape2)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
matNet <- read.csv("Group6_7_mean_fc_byNetwork__n157_difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE, sep=",")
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
max(melted_cormat$value) # 0.558868
min(melted_cormat$value) # -0.3452752

p = ggplot(data = melted_cormat, aes(Var1, forcats::fct_rev(Var2), fill = value))+
  geom_tile(color = "white")+
  #scale_fill_gradient2(low = "#A81627", high = "#1E5CA3", mid = "#D8DEE2", 
  #                     midpoint = 0, limit = c(-0.,0.4), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  # scale_fill_viridis(limit = c(-0.4,0.4), name="Mean FC (Fz)") +
  scale_fill_gradientn(limit = c(-0.54,0.56), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "#FDD5C0", "#F29B77",  "#A81627")) +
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

png("cormat_11-12-year-olds_mean_fc_byNetwork__n157_difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.png", width = 7, height = 6, units = 'in', res = 800)
p
dev.off()




#---------------------------------------------------------------
#--------------- FULL FC Movie-Rest - 11-12-year-olds ------------
#---------------------------------------------------------------
# ---------------- Creatre Correlation Matrix ---------
library(lattice)
library(ggplot2)
library(reshape2)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
matNet <- read.csv("fcmatrices_movie_rest_Group6_7_mean_pmask_term2_sum_1050iter_p1.9e-07_REORDERED.pconn.nii.csv", header=FALSE, sep="")
matNet = as.matrix(matNet)
Network <- c(1:718)
rownames(matNet) <- Network
colnames(matNet) <- Network
max(matNet) # 0.629937
min(matNet) # -0.714118
diag(matNet) <- 1


print(matNet)
longData<-melt(matNet)
#longData<-longData[longData$value!=0,]


longData$Var2 = as.factor(longData$Var2)

# geom_raster(aes(fill=value)) + 
#   scale_fill_gradient(low="blue", high="red") +
#   labs(x="letters", y="LETTERS", title="Matrix") +
#   theme_bw() + theme(axis.text.x=element_text(size=9, angle=0, vjust=0.3),
#                      axis.text.y=element_text(size=9),
#                      plot.title=element_text(size=11))



p = ggplot(data = longData, aes(Var1, forcats::fct_rev(Var2)))+
  #geom_tile(color = "white") +
  geom_raster(aes(fill=value)) +
  #scale_fill_gradient2(low = "blue", high = "black", mid = "red", 
  #                     midpoint = 0, limit = c(-4.,1.2), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  #scale_fill_viridis(limit = c(-1,1), name="Mean FC (Fz)") +
  scale_fill_gradientn(limit = c(-1,1), colours = c("#00E7FF", "#0051FF", "#0004AF", "#000143", "#2B0000",  "#BA0001", "#FF3F01",  "#F3E803")) +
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
        legend.position = c(2, 0.7), # to create legend change to legend.position = c(1, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("cormat_11-12-year-olds_fcmatrices_difference_n157_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()

# -------------- 16-17-year-olds - Create a 10*10 matrix with FC across networks -------------- 
# ------------------- Calculate average of all Movie 1 - FC Network matrices -----------------------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn")
subject.names = c("NDARFM619GTV|NDARMA449JDZ|NDARTG679NKQ|NDARTX659HAF|NDARWR247CE1|NDARWR678HLF|NDARGB441VVD|NDARKY667THK|NDARMV319CAT|NDARNF873FCV|NDARRJ989YPA|NDARUC851WHU|NDARUM791WPF|NDARVC195NLH|NDARVT488RXJ|NDARXV294YRJ")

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
write.table(mean_fcNetwork_difference, paste0("Group11_12_mean_fc_byNetwork__n157_difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# ---------------- Creatre Correlation Matrix ---------
library(lattice)
library(ggplot2)
library(reshape2)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
matNet <- read.csv("Group11_12_mean_fc_byNetwork__n157_difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE, sep=",")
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
max(melted_cormat$value) # 0.4848808
min(melted_cormat$value) # -0.4882477

p = ggplot(data = melted_cormat, aes(Var1, forcats::fct_rev(Var2), fill = value))+
  geom_tile(color = "white")+
  #scale_fill_gradient2(low = "#A81627", high = "#1E5CA3", mid = "#D8DEE2", 
  #                     midpoint = 0, limit = c(-0.,0.4), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  # scale_fill_viridis(limit = c(-0.4,0.4), name="Mean FC (Fz)") +
  scale_fill_gradientn(limit = c(-0.54,0.56), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "#FDD5C0", "#F29B77",  "#A81627")) +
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

png("cormat_16-17-year-olds_mean_fc_byNetwork__n157_difference_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.png", width = 7, height = 6, units = 'in', res = 800)
p
dev.off()



#---------------------------------------------------------------
#--------------- FULL FC Movie-Rest - 16-17-year-olds ------------
#---------------------------------------------------------------
# ---------------- Creatre Correlation Matrix ---------
library(lattice)
library(ggplot2)
library(reshape2)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/AgeAnalysis")
matNet <- read.csv("fcmatrices_movie_rest_Group11_12_mean_pmask_term2_sum_1050iter_p1.9e-07_REORDERED.pconn.nii.csv", header=FALSE, sep="")
matNet = as.matrix(matNet)
Network <- c(1:718)
rownames(matNet) <- Network
colnames(matNet) <- Network
max(matNet) # 0.629937
min(matNet) # -0.714118
diag(matNet) <- 1


print(matNet)
longData<-melt(matNet)
#longData<-longData[longData$value!=0,]


longData$Var2 = as.factor(longData$Var2)

# geom_raster(aes(fill=value)) + 
#   scale_fill_gradient(low="blue", high="red") +
#   labs(x="letters", y="LETTERS", title="Matrix") +
#   theme_bw() + theme(axis.text.x=element_text(size=9, angle=0, vjust=0.3),
#                      axis.text.y=element_text(size=9),
#                      plot.title=element_text(size=11))



p = ggplot(data = longData, aes(Var1, forcats::fct_rev(Var2)))+
  #geom_tile(color = "white") +
  geom_raster(aes(fill=value)) +
  #scale_fill_gradient2(low = "blue", high = "black", mid = "red", 
  #                     midpoint = 0, limit = c(-4.,1.2), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  #scale_fill_viridis(limit = c(-1,1), name="Mean FC (Fz)") +
  scale_fill_gradientn(limit = c(-1,1), colours = c("#00E7FF", "#0051FF", "#0004AF", "#000143", "#2B0000",  "#BA0001", "#FF3F01",  "#F3E803")) +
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
        legend.position = c(2, 0.7), # to create legend change to legend.position = c(1, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
                               title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

png("cormat_16-17-year-olds_fcmatrices_difference_n157_mean_pmask_term2_sum_1050iter_p1.9e-07_scalar_masked.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()







