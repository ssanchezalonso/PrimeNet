# This script creates the FC matrix used for Figure 2 on the NI manuscript
#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
library(lattice)
library(ggplot2)
library(reshape2)
library(abind)

# full sample = n157, 80% = n125
#---------------------------------------------------------------
#--------- Full FC - Movie1 Unthresholded --- - FULL SAMPLE ----
#---------------------------------------------------------------
# Note that the step to calculate difference between movie and rest for each subject was already calculated using script PRIMENET.ScalarPconn_BrainMaps_Visualization 
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_movie1_pconn")
subject.names = c("NDARAE012DGA|NDARAG340ERT|NDARAV610EY3|NDARBE123PWH|NDARBG188RA5|NDARBK082PDD|NDARBK638HLZ|NDARBU928LV0|NDARCA153NKE|NDARCA690EBC|NDARCF052AE0|NDARCG159AAP|NDARCG808HDJ|NDARCL590LPD|NDARCM135DVC|NDARCM302VJ1|NDARCR582GKJ|NDARCU118LMX|NDARCW933FD5|NDARCW963FP9|NDARDC704GKW|NDARDH086ZKK|NDARDL511UND|NDARDR067YMC|NDARDV245WJG|NDARDY150ZP9|NDAREC964CRA|NDAREE675XRY|NDAREK801BPB|NDARFG851ZNZ|NDARFM619GTV|NDARFM749LF3|NDARFV780ABD|NDARFW972KFQ|NDARFY009MNL|NDARGB000CW8|NDARGB441VVD|NDARGE536BGD|NDARGJ395FKP|NDARGK041TPB|NDARGL800LDW|NDARGM196JMM|NDARGX443CEU|NDARGZ038DRL|NDARHB764VZ2|NDARHC825ZFZ|NDARHD931FNA|NDARHR372GJ7|NDARHU896TWV|NDARHW270BD0|NDARHX963YU1|NDARJC010YYF|NDARJE686DJL|NDARJF517HC8|NDARJL303FKR|NDARJP444DZM|NDARJV268PNW|NDARJV377HG4|NDARJX258XF0|NDARJZ679KXJ|NDARKF909WM5|NDARKN509RP9|NDARKP815KPZ|NDARKY667THK|NDARLF446MT5|NDARLL720BGU|NDARLM196YRG|NDARLR030EW6|NDARLY483UNZ|NDARLZ701LJ3|NDARMA449JDZ|NDARMA449YB6|NDARMH249AWF|NDARMK825WAX|NDARMM137PT6|NDARMT784NED|NDARMU053YEU|NDARMV319CAT|NDARMV605LGH|NDARMW178UDD|NDARND348HB3|NDARNE758RD6|NDARNF873FCV|NDARNH147WGN|NDARNL134VF0|NDARNR734JZH|NDARNT541VT2|NDARPC817XZ5|NDARPE056ACA|NDARPF937BDQ|NDARPL215MTH|NDARPW577WJ7|NDARPW786GC4|NDARRC295CHW|NDARRD326KB9|NDARRG199RU4|NDARRJ989YPA|NDARRK213WCF|NDARRK882CLT|NDARRP818DWL|NDARRU979UBW|NDARRV480PU1|NDARRW680PHD|NDARRW940BL6|NDARRY006EMB|NDARRY280KNW|NDARTE785ZMJ|NDARTG679NKQ|NDARTH473LF8|NDARTK933KL9|NDARTU777GVV|NDARTW889JN9|NDARTX659HAF|NDARUC851WHU|NDARUG323DM3|NDARUJ779NM0|NDARUL456EER|NDARUM791WPF|NDARUP249AMD|NDARUR987CDM|NDARUT470BM4|NDARUV041YCY|NDARUW816MP3|NDARVB151GXF|NDARVC195NLH|NDARVC711ZK0|NDARVT488RXJ|NDARWA622HHZ|NDARWG798MJG|NDARWH725TXP|NDARWN523GVF|NDARWP595TE6|NDARWR247CE1|NDARWR678HLF|NDARXB692PXC|NDARXD502MC1|NDARXE193CZ1|NDARXF203DCD|NDARXH597ML1|NDARXR346UT5|NDARXR637JER|NDARXU018RGY|NDARXV294YRJ|NDARXY532ZTT|NDARXZ902NFM|NDARYA503XVQ|NDARYA955CY1|NDARYH697TPA|NDARYL124VM6|NDARYL758JGG|NDARYM277DEA|NDARYR829KD8|NDARYU120NDA|NDARZE963MEU|NDARZJ016GL0|NDARZM903TNL|NDARZW930MF2")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = ".csv"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = "\t")
})

no.sub = length(filesList)
no.sub

array.list <- abind(filesList)
movie_mat <-array(array.list,dim= c(718,718,no.sub))
dim(movie_mat)

mean_movie_mat = rowSums(movie_mat, dims = 2)
mean_movie_mat = mean_movie_mat/no.sub
diag(mean_movie_mat) <- max(mean_movie_mat)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_movie_mat, paste0("fcmatrix_unthresholded_movie_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# --------- Reorder pconn using script PRIMENET.ciftiConversion.sh (note that this is a bash file with wb-commands) -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
matNet <- read.csv("fcmatrix_unthresholded_movie_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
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
max(longData$value) # 1.81305
min(longData$value) # -0.461055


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

png("fcmatrix_unthresholded_movie_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()

png("fcmatrix_unthresholded_legend.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()


#---------------------------------------------------------------
#--------- Full FC - Movie1 Thresholded ---- FULL SAMPLE -------
#---------------------------------------------------------------
# Note that the step to calculate difference between movie and rest for each subject was already calculated using script PRIMENET.ScalarPconn_BrainMaps_Visualization
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_movie1_pconn/fcmatrices_thresholded")
subject.names = c("NDARAE012DGA|NDARAG340ERT|NDARAV610EY3|NDARBE123PWH|NDARBG188RA5|NDARBK082PDD|NDARBK638HLZ|NDARBU928LV0|NDARCA153NKE|NDARCA690EBC|NDARCF052AE0|NDARCG159AAP|NDARCG808HDJ|NDARCL590LPD|NDARCM135DVC|NDARCM302VJ1|NDARCR582GKJ|NDARCU118LMX|NDARCW933FD5|NDARCW963FP9|NDARDC704GKW|NDARDH086ZKK|NDARDL511UND|NDARDR067YMC|NDARDV245WJG|NDARDY150ZP9|NDAREC964CRA|NDAREE675XRY|NDAREK801BPB|NDARFG851ZNZ|NDARFM619GTV|NDARFM749LF3|NDARFV780ABD|NDARFW972KFQ|NDARFY009MNL|NDARGB000CW8|NDARGB441VVD|NDARGE536BGD|NDARGJ395FKP|NDARGK041TPB|NDARGL800LDW|NDARGM196JMM|NDARGX443CEU|NDARGZ038DRL|NDARHB764VZ2|NDARHC825ZFZ|NDARHD931FNA|NDARHR372GJ7|NDARHU896TWV|NDARHW270BD0|NDARHX963YU1|NDARJC010YYF|NDARJE686DJL|NDARJF517HC8|NDARJL303FKR|NDARJP444DZM|NDARJV268PNW|NDARJV377HG4|NDARJX258XF0|NDARJZ679KXJ|NDARKF909WM5|NDARKN509RP9|NDARKP815KPZ|NDARKY667THK|NDARLF446MT5|NDARLL720BGU|NDARLM196YRG|NDARLR030EW6|NDARLY483UNZ|NDARLZ701LJ3|NDARMA449JDZ|NDARMA449YB6|NDARMH249AWF|NDARMK825WAX|NDARMM137PT6|NDARMT784NED|NDARMU053YEU|NDARMV319CAT|NDARMV605LGH|NDARMW178UDD|NDARND348HB3|NDARNE758RD6|NDARNF873FCV|NDARNH147WGN|NDARNL134VF0|NDARNR734JZH|NDARNT541VT2|NDARPC817XZ5|NDARPE056ACA|NDARPF937BDQ|NDARPL215MTH|NDARPW577WJ7|NDARPW786GC4|NDARRC295CHW|NDARRD326KB9|NDARRG199RU4|NDARRJ989YPA|NDARRK213WCF|NDARRK882CLT|NDARRP818DWL|NDARRU979UBW|NDARRV480PU1|NDARRW680PHD|NDARRW940BL6|NDARRY006EMB|NDARRY280KNW|NDARTE785ZMJ|NDARTG679NKQ|NDARTH473LF8|NDARTK933KL9|NDARTU777GVV|NDARTW889JN9|NDARTX659HAF|NDARUC851WHU|NDARUG323DM3|NDARUJ779NM0|NDARUL456EER|NDARUM791WPF|NDARUP249AMD|NDARUR987CDM|NDARUT470BM4|NDARUV041YCY|NDARUW816MP3|NDARVB151GXF|NDARVC195NLH|NDARVC711ZK0|NDARVT488RXJ|NDARWA622HHZ|NDARWG798MJG|NDARWH725TXP|NDARWN523GVF|NDARWP595TE6|NDARWR247CE1|NDARWR678HLF|NDARXB692PXC|NDARXD502MC1|NDARXE193CZ1|NDARXF203DCD|NDARXH597ML1|NDARXR346UT5|NDARXR637JER|NDARXU018RGY|NDARXV294YRJ|NDARXY532ZTT|NDARXZ902NFM|NDARYA503XVQ|NDARYA955CY1|NDARYH697TPA|NDARYL124VM6|NDARYL758JGG|NDARYM277DEA|NDARYR829KD8|NDARYU120NDA|NDARZE963MEU|NDARZJ016GL0|NDARZM903TNL|NDARZW930MF2")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = ".csv"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = ",")
})

no.sub = length(filesList)
no.sub

array.list <- abind(filesList)
movie_mat <-array(array.list,dim= c(718,718,no.sub))
dim(movie_mat)

mean_movie_mat = rowSums(movie_mat, dims = 2)
mean_movie_mat = mean_movie_mat/no.sub
diag(mean_movie_mat) <- max(mean_movie_mat)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_movie_mat, paste0("fcmatrix_thresholded_movie_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# --------- Reorder pconn using script PRIMENET.cifiVisualization -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
matNet <- read.csv("fcmatrix_thresholded_movie_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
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
max(longData$value) # 1.08365
min(longData$value) # -0.365704


p = ggplot(data = longData, aes(Var1, forcats::fct_rev(Var2)))+
  #geom_tile(color = "white") +
  geom_raster(aes(fill=value)) +
  #scale_fill_gradient2(low = "blue", high = "black", mid = "red", 
  #                     midpoint = 0, limit = c(-4.,1.2), space = "Lab", 
  #                     name="Mean FC (Fz)") +
  #scale_fill_viridis(limit = c(-1,1), name="Mean FC (Fz)") +
  #scale_fill_gradientn(limit = c(-1.5,1.5), colours = c("#00E7FF", "#0051FF", "#0004AF", "#000143", "#2B0000",  "#BA0001", "#FF3F01",  "#F3E803")) +
  scale_fill_gradientn(limit = c(-1,1), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "white", "#FDD5C0", "#F29B77",  "#A81627")) + 
  #scale_fill_gradientn(limit = c(-1,1), colours = c("#6EF2FC", "#2062F6", "#001CDA", "#000972", "#000000", "#550C06",  "#C20000", "#ED662B",  "#FEF552")) +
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

png("fcmatrix_thresholded_movie_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()



#---------------------------------------------------------------
#--------- Full FC - Rest Unthresholded ------ FULL SAMPLE -----
#---------------------------------------------------------------

# Note that the step to calculate difference between rest and rest for each subject was already calculated using script PRIMENET.ScalarPconn_BrainMaps_Visualization
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_rest1_pconn")
subject.names = c("NDARAE012DGA|NDARAG340ERT|NDARAV610EY3|NDARBE123PWH|NDARBG188RA5|NDARBK082PDD|NDARBK638HLZ|NDARBU928LV0|NDARCA153NKE|NDARCA690EBC|NDARCF052AE0|NDARCG159AAP|NDARCG808HDJ|NDARCL590LPD|NDARCM135DVC|NDARCM302VJ1|NDARCR582GKJ|NDARCU118LMX|NDARCW933FD5|NDARCW963FP9|NDARDC704GKW|NDARDH086ZKK|NDARDL511UND|NDARDR067YMC|NDARDV245WJG|NDARDY150ZP9|NDAREC964CRA|NDAREE675XRY|NDAREK801BPB|NDARFG851ZNZ|NDARFM619GTV|NDARFM749LF3|NDARFV780ABD|NDARFW972KFQ|NDARFY009MNL|NDARGB000CW8|NDARGB441VVD|NDARGE536BGD|NDARGJ395FKP|NDARGK041TPB|NDARGL800LDW|NDARGM196JMM|NDARGX443CEU|NDARGZ038DRL|NDARHB764VZ2|NDARHC825ZFZ|NDARHD931FNA|NDARHR372GJ7|NDARHU896TWV|NDARHW270BD0|NDARHX963YU1|NDARJC010YYF|NDARJE686DJL|NDARJF517HC8|NDARJL303FKR|NDARJP444DZM|NDARJV268PNW|NDARJV377HG4|NDARJX258XF0|NDARJZ679KXJ|NDARKF909WM5|NDARKN509RP9|NDARKP815KPZ|NDARKY667THK|NDARLF446MT5|NDARLL720BGU|NDARLM196YRG|NDARLR030EW6|NDARLY483UNZ|NDARLZ701LJ3|NDARMA449JDZ|NDARMA449YB6|NDARMH249AWF|NDARMK825WAX|NDARMM137PT6|NDARMT784NED|NDARMU053YEU|NDARMV319CAT|NDARMV605LGH|NDARMW178UDD|NDARND348HB3|NDARNE758RD6|NDARNF873FCV|NDARNH147WGN|NDARNL134VF0|NDARNR734JZH|NDARNT541VT2|NDARPC817XZ5|NDARPE056ACA|NDARPF937BDQ|NDARPL215MTH|NDARPW577WJ7|NDARPW786GC4|NDARRC295CHW|NDARRD326KB9|NDARRG199RU4|NDARRJ989YPA|NDARRK213WCF|NDARRK882CLT|NDARRP818DWL|NDARRU979UBW|NDARRV480PU1|NDARRW680PHD|NDARRW940BL6|NDARRY006EMB|NDARRY280KNW|NDARTE785ZMJ|NDARTG679NKQ|NDARTH473LF8|NDARTK933KL9|NDARTU777GVV|NDARTW889JN9|NDARTX659HAF|NDARUC851WHU|NDARUG323DM3|NDARUJ779NM0|NDARUL456EER|NDARUM791WPF|NDARUP249AMD|NDARUR987CDM|NDARUT470BM4|NDARUV041YCY|NDARUW816MP3|NDARVB151GXF|NDARVC195NLH|NDARVC711ZK0|NDARVT488RXJ|NDARWA622HHZ|NDARWG798MJG|NDARWH725TXP|NDARWN523GVF|NDARWP595TE6|NDARWR247CE1|NDARWR678HLF|NDARXB692PXC|NDARXD502MC1|NDARXE193CZ1|NDARXF203DCD|NDARXH597ML1|NDARXR346UT5|NDARXR637JER|NDARXU018RGY|NDARXV294YRJ|NDARXY532ZTT|NDARXZ902NFM|NDARYA503XVQ|NDARYA955CY1|NDARYH697TPA|NDARYL124VM6|NDARYL758JGG|NDARYM277DEA|NDARYR829KD8|NDARYU120NDA|NDARZE963MEU|NDARZJ016GL0|NDARZM903TNL|NDARZW930MF2")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = ".csv"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = "\t")
})

no.sub = length(filesList)
no.sub

library(abind)
array.list <- abind(filesList)
rest_mat <-array(array.list,dim= c(718,718,no.sub))
dim(rest_mat)

mean_rest_mat = rowSums(rest_mat, dims = 2)
mean_rest_mat = mean_rest_mat/no.sub
diag(mean_rest_mat) <- max(mean_rest_mat)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_rest_mat, paste0("fcmatrix_unthresholded_rest_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# --------- Reorder pconn using script PRIMENET.ciftiVisualization -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
matNet <- read.csv("fcmatrix_unthresholded_rest_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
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
max(longData$value) # 1.82149
min(longData$value) # -0.52084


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

png("fcmatrix_unthresholded_rest_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()


#---------------------------------------------------------------
#------------ Full FC - Rest Thresholded --- - FULL SAMPLE -----
#---------------------------------------------------------------
# Note that the step to calculate difference between rest and rest for each subject was already calculated using script PRIMENET.ScalarPconn_BrainMaps_Visualization
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_rest1_pconn/fcmatrices_thresholded")
subject.names = c("NDARAE012DGA|NDARAG340ERT|NDARAV610EY3|NDARBE123PWH|NDARBG188RA5|NDARBK082PDD|NDARBK638HLZ|NDARBU928LV0|NDARCA153NKE|NDARCA690EBC|NDARCF052AE0|NDARCG159AAP|NDARCG808HDJ|NDARCL590LPD|NDARCM135DVC|NDARCM302VJ1|NDARCR582GKJ|NDARCU118LMX|NDARCW933FD5|NDARCW963FP9|NDARDC704GKW|NDARDH086ZKK|NDARDL511UND|NDARDR067YMC|NDARDV245WJG|NDARDY150ZP9|NDAREC964CRA|NDAREE675XRY|NDAREK801BPB|NDARFG851ZNZ|NDARFM619GTV|NDARFM749LF3|NDARFV780ABD|NDARFW972KFQ|NDARFY009MNL|NDARGB000CW8|NDARGB441VVD|NDARGE536BGD|NDARGJ395FKP|NDARGK041TPB|NDARGL800LDW|NDARGM196JMM|NDARGX443CEU|NDARGZ038DRL|NDARHB764VZ2|NDARHC825ZFZ|NDARHD931FNA|NDARHR372GJ7|NDARHU896TWV|NDARHW270BD0|NDARHX963YU1|NDARJC010YYF|NDARJE686DJL|NDARJF517HC8|NDARJL303FKR|NDARJP444DZM|NDARJV268PNW|NDARJV377HG4|NDARJX258XF0|NDARJZ679KXJ|NDARKF909WM5|NDARKN509RP9|NDARKP815KPZ|NDARKY667THK|NDARLF446MT5|NDARLL720BGU|NDARLM196YRG|NDARLR030EW6|NDARLY483UNZ|NDARLZ701LJ3|NDARMA449JDZ|NDARMA449YB6|NDARMH249AWF|NDARMK825WAX|NDARMM137PT6|NDARMT784NED|NDARMU053YEU|NDARMV319CAT|NDARMV605LGH|NDARMW178UDD|NDARND348HB3|NDARNE758RD6|NDARNF873FCV|NDARNH147WGN|NDARNL134VF0|NDARNR734JZH|NDARNT541VT2|NDARPC817XZ5|NDARPE056ACA|NDARPF937BDQ|NDARPL215MTH|NDARPW577WJ7|NDARPW786GC4|NDARRC295CHW|NDARRD326KB9|NDARRG199RU4|NDARRJ989YPA|NDARRK213WCF|NDARRK882CLT|NDARRP818DWL|NDARRU979UBW|NDARRV480PU1|NDARRW680PHD|NDARRW940BL6|NDARRY006EMB|NDARRY280KNW|NDARTE785ZMJ|NDARTG679NKQ|NDARTH473LF8|NDARTK933KL9|NDARTU777GVV|NDARTW889JN9|NDARTX659HAF|NDARUC851WHU|NDARUG323DM3|NDARUJ779NM0|NDARUL456EER|NDARUM791WPF|NDARUP249AMD|NDARUR987CDM|NDARUT470BM4|NDARUV041YCY|NDARUW816MP3|NDARVB151GXF|NDARVC195NLH|NDARVC711ZK0|NDARVT488RXJ|NDARWA622HHZ|NDARWG798MJG|NDARWH725TXP|NDARWN523GVF|NDARWP595TE6|NDARWR247CE1|NDARWR678HLF|NDARXB692PXC|NDARXD502MC1|NDARXE193CZ1|NDARXF203DCD|NDARXH597ML1|NDARXR346UT5|NDARXR637JER|NDARXU018RGY|NDARXV294YRJ|NDARXY532ZTT|NDARXZ902NFM|NDARYA503XVQ|NDARYA955CY1|NDARYH697TPA|NDARYL124VM6|NDARYL758JGG|NDARYM277DEA|NDARYR829KD8|NDARYU120NDA|NDARZE963MEU|NDARZJ016GL0|NDARZM903TNL|NDARZW930MF2")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = ".csv"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = ",")
})

no.sub = length(filesList)
no.sub

array.list <- abind(filesList)
rest_mat <-array(array.list,dim= c(718,718,no.sub))
dim(rest_mat)

mean_rest_mat = rowSums(rest_mat, dims = 2)
mean_rest_mat = mean_rest_mat/no.sub
diag(mean_rest_mat) <- max(mean_rest_mat)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_rest_mat, paste0("fcmatrix_thresholded_rest_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# --------- Reorder pconn using script PRIMENET.ciftiVisualization -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
matNet <- read.csv("fcmatrix_thresholded_rest_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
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
max(longData$value) # 1.48751
min(longData$value) # -0.451741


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

png("fcmatrix_thresholded_rest_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()



#---------------------------------------------------------------
#-- Full FC - Movie-Rest Unthresholded - 80% sample per FD value
#---------------------------------------------------------------
# --------- Create mean fcmatrix for the movie-rest difference
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn_unthresholded")

# FD = 0.5, n=125 (80% of sample)
setwd("/Users/ss2569/Desktop/bolds1-6_FD05")
subject.names = c("NDARAE012DGA|NDARAG340ERT|NDARAV610EY3|NDARBE123PWH|NDARBG188RA5|NDARBK082PDD|NDARBK638HLZ|NDARBU928LV0|NDARCA153NKE|NDARCA690EBC|NDARCF052AE0|NDARCG159AAP|NDARCG808HDJ|NDARCL590LPD|NDARCM135DVC|NDARCM302VJ1|NDARCR582GKJ|NDARCU118LMX|NDARCW933FD5|NDARCW963FP9|NDARDC704GKW|NDARDH086ZKK|NDARDL511UND|NDARDR067YMC|NDARDV245WJG|NDARDY150ZP9|NDAREC964CRA|NDAREE675XRY|NDAREK801BPB|NDARFG851ZNZ|NDARFM619GTV|NDARFM749LF3|NDARFV780ABD|NDARFW972KFQ|NDARFY009MNL|NDARGB000CW8|NDARGB441VVD|NDARGE536BGD|NDARGJ395FKP|NDARGK041TPB|NDARGL800LDW|NDARGM196JMM|NDARGX443CEU|NDARGZ038DRL|NDARHB764VZ2|NDARHC825ZFZ|NDARHD931FNA|NDARHR372GJ7|NDARHU896TWV|NDARHW270BD0|NDARHX963YU1|NDARJC010YYF|NDARJE686DJL|NDARJF517HC8|NDARJL303FKR|NDARJP444DZM|NDARJV268PNW|NDARJV377HG4|NDARJX258XF0|NDARJZ679KXJ|NDARKF909WM5|NDARKN509RP9|NDARKP815KPZ|NDARKY667THK|NDARLF446MT5|NDARLL720BGU|NDARLM196YRG|NDARLR030EW6|NDARLY483UNZ|NDARLZ701LJ3|NDARMA449JDZ|NDARMA449YB6|NDARMH249AWF|NDARMK825WAX|NDARMM137PT6|NDARMT784NED|NDARMU053YEU|NDARMV319CAT|NDARMV605LGH|NDARMW178UDD|NDARND348HB3|NDARNE758RD6|NDARNF873FCV|NDARNH147WGN|NDARNL134VF0|NDARNR734JZH|NDARNT541VT2|NDARPC817XZ5|NDARPE056ACA|NDARPF937BDQ|NDARPL215MTH|NDARPW577WJ7|NDARPW786GC4|NDARRC295CHW|NDARRD326KB9|NDARRG199RU4|NDARRJ989YPA|NDARRK213WCF|NDARRK882CLT|NDARRP818DWL|NDARRU979UBW|NDARRV480PU1|NDARRW680PHD|NDARRW940BL6|NDARRY006EMB|NDARRY280KNW|NDARTE785ZMJ|NDARTG679NKQ|NDARTH473LF8|NDARTK933KL9|NDARTU777GVV|NDARTW889JN9|NDARTX659HAF|NDARUC851WHU|NDARUG323DM3|NDARUJ779NM0|NDARUL456EER|NDARUM791WPF|NDARUP249AMD|NDARUR987CDM|NDARUT470BM4|NDARUV041YCY|NDARUW816MP3|NDARVB151GXF|NDARVC195NLH|NDARVC711ZK0|NDARVT488RXJ|NDARWA622HHZ|NDARWG798MJG|NDARWH725TXP|NDARWN523GVF|NDARWP595TE6|NDARWR247CE1|NDARWR678HLF|NDARXB692PXC|NDARXD502MC1|NDARXE193CZ1|NDARXF203DCD|NDARXH597ML1|NDARXR346UT5|NDARXR637JER|NDARXU018RGY|NDARXV294YRJ|NDARXY532ZTT|NDARXZ902NFM|NDARYA503XVQ|NDARYA955CY1|NDARYH697TPA|NDARYL124VM6|NDARYL758JGG|NDARYM277DEA|NDARYR829KD8|NDARYU120NDA|NDARZE963MEU|NDARZJ016GL0|NDARZM903TNL|NDARZW930MF2")

# FD = 0.25, n=112
setwd("/Users/ss2569/Desktop/bolds1-6_FD025")
subject.names = c("NDARWR247CE1|NDARKF909WM5|NDARUL456EER|NDARPE056ACA|NDARMH249AWF|NDARCM135DVC|NDARCU118LMX|NDARMM137PT6|NDARCW933FD5|NDARXH597ML1|NDARLF446MT5|NDARRP818DWL|NDARTU777GVV|NDARYH697TPA|NDARMA449JDZ|NDARMK825WAX|NDARNR734JZH|NDARWN523GVF|NDARXB692PXC|NDARLR030EW6|NDARFM619GTV|NDARBU928LV0|NDARRK882CLT|NDARGZ038DRL|NDARTH473LF8|NDARNE758RD6|NDARPW786GC4|NDARYM277DEA|NDARKP815KPZ|NDARVT488RXJ|NDARXY532ZTT|NDARUT470BM4|NDARWG798MJG|NDARXR637JER|NDARJE686DJL|NDARHC825ZFZ|NDARGB441VVD|NDARGX443CEU|NDARCA690EBC|NDARRY280KNW|NDARJV377HG4|NDARCR582GKJ|NDARWR678HLF|NDARFG851ZNZ|NDARNL134VF0|NDARNT541VT2|NDARLM196YRG|NDARNF873FCV|NDARRW680PHD|NDARUJ779NM0|NDARHW270BD0|NDARLL720BGU|NDARLZ701LJ3|NDARWH725TXP|NDARZJ016GL0|NDARFV780ABD|NDARYU120NDA|NDARFM749LF3|NDARTX659HAF|NDARHU896TWV|NDARYA503XVQ|NDARPL215MTH|NDARDY150ZP9|NDARUM791WPF|NDARJV268PNW|NDARRJ989YPA|NDARRC295CHW|NDARFW972KFQ|NDARJF517HC8|NDARFY009MNL|NDARMV605LGH|NDARJC010YYF|NDARTG679NKQ|NDARUW816MP3|NDARDC704GKW|NDARHX963YU1|NDARKY667THK|NDARZW930MF2|NDARYR829KD8|NDARUR987CDM|NDARCM302VJ1|NDARZM903TNL|NDARCG159AAP|NDARRV480PU1|NDARND348HB3|NDARKN509RP9|NDARBK082PDD|NDARDL511UND|NDARRK213WCF|NDARCL590LPD|NDARVC195NLH|NDARVC711ZK0|NDARHD931FNA|NDARJZ679KXJ|NDARCG808HDJ|NDARMT784NED|NDAREC964CRA|NDARGE536BGD|NDARYA955CY1|NDARTE785ZMJ|NDARPC817XZ5|NDARYL758JGG|NDARXR346UT5|NDARTW889JN9|NDARRG199RU4|NDARUP249AMD|NDARCF052AE0|NDARPF937BDQ|NDARJL303FKR|NDARRW940BL6|NDARDV245WJG|NDARMA449YB6")

# FD = 0.22, n=106
setwd("/Users/ss2569/Desktop/bolds1-6_FD022")
subject.names = c("NDARVC195NLH|NDARZJ016GL0|NDARRY280KNW|NDARXE193CZ1|NDARDH086ZKK|NDARPL215MTH|NDARRU979UBW|NDARLZ701LJ3|NDARWR247CE1|NDARBU928LV0|NDARYM277DEA|NDARRW680PHD|NDARLY483UNZ|NDARHD931FNA|NDARDY150ZP9|NDARMT784NED|NDARYH697TPA|NDARYU120NDA|NDARLR030EW6|NDARLF446MT5|NDARXB692PXC|NDARJZ679KXJ|NDARPW577WJ7|NDARRG199RU4|NDARTE785ZMJ|NDARLM196YRG|NDARTH473LF8|NDARKY667THK|NDARJV377HG4|NDARXZ902NFM|NDARCA690EBC|NDARHU896TWV|NDARMV319CAT|NDARCG808HDJ|NDAREC964CRA|NDARGE536BGD|NDARMV605LGH|NDARFW972KFQ|NDARKF909WM5|NDARBK082PDD|NDARND348HB3|NDARFG851ZNZ|NDARZW930MF2|NDARRP818DWL|NDARCF052AE0|NDARXF203DCD|NDARMA449JDZ|NDARHX963YU1|NDARXV294YRJ|NDARPW786GC4|NDARRW940BL6|NDARAG340ERT|NDARKP815KPZ|NDARFM749LF3|NDARUW816MP3|NDARXR346UT5|NDARCU118LMX|NDARUP249AMD|NDARMH249AWF|NDARDV245WJG|NDARRC295CHW|NDARTU777GVV|NDARJL303FKR|NDARXH597ML1|NDARPC817XZ5|NDARGB441VVD|NDARTG679NKQ|NDARUC851WHU|NDARNH147WGN|NDARWA622HHZ|NDARJE686DJL|NDARHR372GJ7|NDARYA503XVQ|NDARVC711ZK0|NDARNR734JZH|NDARFY009MNL|NDARRK213WCF|NDARNL134VF0|NDARPF937BDQ|NDARMK825WAX|NDARYL758JGG|NDARWH725TXP|NDARMW178UDD|NDARPE056ACA|NDARUV041YCY|NDARAV610EY3|NDARMA449YB6|NDARTW889JN9|NDARRJ989YPA|NDARGL800LDW|NDARGK041TPB|NDARTX659HAF|NDARXU018RGY|NDARCW963FP9|NDARYR829KD8|NDARCR582GKJ|NDARDL511UND|NDARUM791WPF|NDARXR637JER|NDARJC010YYF|NDARZE963MEU|NDARCW933FD5|NDARJF517HC8|NDARMM137PT6|NDARBE123PWH|NDARGJ395FKP")

# FD = 0.20, n=100
setwd("/Users/ss2569/Desktop/bolds1-6_FD020")
subject.names = c("NDARCW933FD5|NDARLY483UNZ|NDARFM749LF3|NDARUC851WHU|NDARXB692PXC|NDARXZ902NFM|NDARRV480PU1|NDARPL215MTH|NDARRJ989YPA|NDAREE675XRY|NDARJC010YYF|NDARPW786GC4|NDARVC711ZK0|NDARLM196YRG|NDARTE785ZMJ|NDARTX659HAF|NDARPC817XZ5|NDARHD931FNA|NDARNH147WGN|NDARMH249AWF|NDARNR734JZH|NDARMV605LGH|NDARDL511UND|NDARXV294YRJ|NDARCF052AE0|NDARUW816MP3|NDARCG808HDJ|NDARMK825WAX|NDARYM277DEA|NDARBE123PWH|NDARUR987CDM|NDARPE056ACA|NDARCW963FP9|NDARGM196JMM|NDARJE686DJL|NDARCL590LPD|NDARPW577WJ7|NDARXF203DCD|NDARUL456EER|NDARGL800LDW|NDARCG159AAP|NDARNL134VF0|NDARJF517HC8|NDARZW930MF2|NDARZM903TNL|NDARHW270BD0|NDARVC195NLH|NDARWR247CE1|NDARYU120NDA|NDARWA622HHZ|NDARHU896TWV|NDARMT784NED|NDARRG199RU4|NDARLF446MT5|NDARDH086ZKK|NDARHX963YU1|NDARFG851ZNZ|NDARRW940BL6|NDARXE193CZ1|NDARRU979UBW|NDARZE963MEU|NDARFW972KFQ|NDARKF909WM5|NDARRC295CHW|NDAREC964CRA|NDARCA690EBC|NDARRP818DWL|NDARTG679NKQ|NDARUJ779NM0|NDARRY280KNW|NDARFV780ABD|NDARNT541VT2|NDARAV610EY3|NDARGB441VVD|NDARUT470BM4|NDARZJ016GL0|NDARLZ701LJ3|NDARCM302VJ1|NDARUM791WPF|NDARFM619GTV|NDARWN523GVF|NDARMM137PT6|NDARCR582GKJ|NDARDY150ZP9|NDARMA449JDZ|NDARXU018RGY|NDARJV377HG4|NDARYH697TPA|NDARGE536BGD|NDARYA955CY1|NDARXR637JER|NDARKY667THK|NDARXH597ML1|NDARUP249AMD|NDARMW178UDD|NDARFY009MNL|NDARRK882CLT|NDARWP595TE6|NDARMV319CAT|NDARRW680PHD")

# FD = 0.18, n=91
setwd("/Users/ss2569/Desktop/bolds1-6_FD018")
subject.names = c("NDARXH597ML1|NDARTG679NKQ|NDARFW972KFQ|NDARRC295CHW|NDARZM903TNL|NDARMH249AWF|NDARLL720BGU|NDARAV610EY3|NDARRY280KNW|NDARUP249AMD|NDARWG798MJG|NDARBK082PDD|NDARXB692PXC|NDARPE056ACA|NDARRV480PU1|NDARVC195NLH|NDARCG159AAP|NDARPW786GC4|NDARUR987CDM|NDARLR030EW6|NDARRK882CLT|NDARMW178UDD|NDARNE758RD6|NDARAG340ERT|NDARDL511UND|NDARRW680PHD|NDARCF052AE0|NDARPL215MTH|NDARMA449JDZ|NDARXE193CZ1|NDARFM619GTV|NDARYM277DEA|NDARYU120NDA|NDARJE686DJL|NDARJV377HG4|NDARGE536BGD|NDARZJ016GL0|NDARGK041TPB|NDARGJ395FKP|NDARCW933FD5|NDARCA690EBC|NDARYL758JGG|NDARLM196YRG|NDARPC817XZ5|NDARXR637JER|NDARGB441VVD|NDARTH473LF8|NDARNR734JZH|NDARJZ679KXJ|NDARCG808HDJ|NDARGM196JMM|NDARWN523GVF|NDARZW930MF2|NDARUC851WHU|NDARLZ701LJ3|NDARCL590LPD|NDARKF909WM5|NDARRW940BL6|NDARRK213WCF|NDARHR372GJ7|NDARPF937BDQ|NDARGL800LDW|NDARFV780ABD|NDARMA449YB6|NDARYH697TPA|NDARMV605LGH|NDARMM137PT6|NDARTU777GVV|NDARMV319CAT|NDARND348HB3|NDARPW577WJ7|NDARFM749LF3|NDARRG199RU4|NDARWR247CE1|NDARZE963MEU|NDARCR582GKJ|NDARUT470BM4|NDARUW816MP3|NDARKY667THK|NDARHX963YU1|NDARXF203DCD|NDARNH147WGN|NDARUM791WPF|NDARHW270BD0|NDARXV294YRJ|NDARJC010YYF|NDARWR678HLF|NDARJL303FKR|NDARFG851ZNZ|NDARUJ779NM0|NDARTE785ZMJ")

# FD = 0.15, n=66
setwd("/Users/ss2569/Desktop/bolds1-6_FD015")
subject.names = c("NDARYA955CY1|NDARHX963YU1|NDARDL511UND|NDARTU777GVV|NDARLY483UNZ|NDARNT541VT2|NDARPE056ACA|NDARWA622HHZ|NDARLL720BGU|NDARND348HB3|NDARWG798MJG|NDARMM137PT6|NDARMT784NED|NDARMV605LGH|NDARCG808HDJ|NDARNH147WGN|NDARNF873FCV|NDARYU120NDA|NDARLM196YRG|NDARRK213WCF|NDARPW786GC4|NDARXR346UT5|NDARZM903TNL|NDARRP818DWL|NDARGL800LDW|NDARGK041TPB|NDARYM277DEA|NDARRG199RU4|NDARUT470BM4|NDARXH597ML1|NDARCR582GKJ|NDARJF517HC8|NDARCM302VJ1|NDARRJ989YPA|NDARTX659HAF|NDARHR372GJ7|NDARFY009MNL|NDARMV319CAT|NDARNR734JZH|NDARVC195NLH|NDARWN523GVF|NDARPC817XZ5|NDARUM791WPF|NDARXF203DCD|NDARWR678HLF|NDARRC295CHW|NDARUR987CDM|NDARXZ902NFM|NDARUW816MP3|NDARRY280KNW|NDARFV780ABD|NDARJC010YYF|NDARGB441VVD|NDARUP249AMD|NDARXB692PXC|NDARLZ701LJ3|NDARGM196JMM|NDARKY667THK|NDARMW178UDD|NDARCA690EBC|NDARNE758RD6|NDARPF937BDQ|NDARCF052AE0|NDARXE193CZ1|NDARRU979UBW|NDARWR247CE1")


files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "unthresmat"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = ",")
})

no.sub = length(filesList)
no.sub

library(abind)
array.list <- abind(filesList)
difference_mat <-array(array.list,dim= c(718,718,no.sub))
dim(difference_mat)

mean_difference_mat = rowSums(difference_mat, dims = 2)
mean_difference_mat = mean_difference_mat/no.sub
diag(mean_difference_mat) <- max(mean_difference_mat)
#diag(mean_difference_mat) <- 0

#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_difference_mat, paste0("fcmatrix_FD015_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")
#write.table(mean_difference_mat, paste0("fcmatrix_FD015_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# --------- Reorder pconn using script PRIMENET.ciftiConversion -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/fcmatrices_movie-rest")
#matNet <- read.csv("fcmatrix_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
matNet <- read.csv("fcmatrix_FD018_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
matNet = as.matrix(matNet)
Network <- c(1:718)
rownames(matNet) <- Network
colnames(matNet) <- Network
dim(matNet)
diag(matNet) <- 1

library(reshape)
print(matNet)
longData<-melt(matNet)
head(longData)
#longData<-longData[longData$value!=0,]
longData$X2 = as.factor(longData$X2)
max(longData$value) # 1
min(longData$value) # -0.766314

library(ggplot2)
p = ggplot(data = longData, aes(X1, forcats::fct_rev(X2)))+
  geom_raster(aes(fill=value)) +
  #scale_fill_gradientn(limit = c(-1,1), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "white", "#FDD5C0", "#F29B77",  "#A81627")) +
  #scale_fill_gradientn(limit = c(-1,1), colours = c("#63F0FC", "#1C58F5", "#001CD5", "#000D67", "#000000", "#4B0E08",  "#BA0001", "#EA5B26", "#FEF349")) +
  scale_fill_gradientn(limit = c(-1,1), colours = c("#1E5CA3", "#87BDD9", "#CBE1EE", "white", "#FDD5C0", "#F29B77",  "#A81627")) +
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
        legend.position = c(2, 0.7), # to visualize legend change to legend.position = c(1, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
        title.position = "top", title.hjust = 0.5)) +
  coord_fixed()

p

#png("fcmatrix_unthresholded_difference_BLACK_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
png("fcmatrix_fcmatrix_FD018_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()

# theme(axis.text.x = element_text(angle = 35, vjust = 1, size = 10, hjust = 1)) +
# theme(axis.text.y = element_text(vjust = 1, size = 10, hjust = 1)) + 
# theme(axis.text.x = element_text(size=10, vjust=1,colour="black", family="Arial")) +
# theme(axis.text.y = element_text(size=10, vjust=1,colour="black", family="Arial")) +



#---------------------------------------------------------------
#-- Full FC - Movie-Rest thresholded - 80% sample per FD value
#---------------------------------------------------------------
# FD = 0.20, n=100
setwd("/Users/ss2569/Desktop/fcmatrices_movie-rest")
matFD020 <- read.csv("fcmatrix_FD020_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE, sep=",")
maskFD020 <- read.csv("iter1_FD0.20__CVresults_pmat_term2___N100_80perc_all_CV-1.9e-07-LOOCV-126.csv", header=FALSE, sep=",")
matFD020 = as.matrix(matFD020)
maskFD020 = as.matrix(maskFD020)

mask020_FD0.20_fcmatrix <-matrix(0,nrow=718,ncol=718)
mask020_FD0.20_fcmatrix<-ifelse(maskFD020==1,matFD020,0)
write.table(mask020_FD0.20_fcmatrix, paste0("fcmatrix_FD020_thresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# FD = 0.18, n=91
setwd("/Users/ss2569/Desktop/fcmatrices_movie-rest")
matFD018 <- read.csv("fcmatrix_FD018_diagZero_unthresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", header=FALSE, sep=",")
maskFD018 <- read.csv("iter1_FD0.18__CVresults_pmat_term2___N91_80perc_all_CV-1.9e-07-LOOCV-114.csv", header=FALSE, sep=",")
matFD018 = as.matrix(matFD018)
maskFD018 = as.matrix(maskFD018)

mask018_FD0.18_fcmatrix <-matrix(0,nrow=718,ncol=718)
mask018_FD0.18_fcmatrix<-ifelse(maskFD018==1,matFD018,0)
write.table(mask018_FD0.18_fcmatrix, paste0("fcmatrix_FD018_thresholded_difference_bold6-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv.csv"), row.names=FALSE, col.names=FALSE, sep=",")


# --------- Reorder pconn using script PRIMENET.ciftiConversion -------





#---------------------------------------------------------------
#---------- Calculate correlations between matrices ------------
#---------------------------------------------------------------
# -- Unthresholded matrices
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

cor(c(FD_0.5_fcmatrix), c(FD_0.25_fcmatrix)) # 0.7159644
cor(c(FD_0.5_fcmatrix), c(FD_0.22_fcmatrix)) # 0.5976164
cor(c(FD_0.5_fcmatrix), c(FD_0.20_fcmatrix)) # 0.5593037
cor(c(FD_0.5_fcmatrix), c(FD_0.18_fcmatrix)) # 0.5043726
cor(c(FD_0.5_fcmatrix), c(FD_0.15_fcmatrix)) # 0.4792506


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
masked_FD_0.5_fcmatrix<-ifelse(mask==1,FD_0.5_fcmatrix,0)
#write.table(masked_FD_0.5_fcmatrix, paste0("masked_FD_0.5_fcmatrix.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# -- FD = 0.25
masked_FD_0.25_fcmatrix <-matrix(0,nrow=718,ncol=718)
masked_FD_0.25_fcmatrix<-ifelse(mask==1,FD_0.25_fcmatrix,0)
#write.table(masked_FD_0.25_fcmatrix, paste0("masked_FD_0.25_fcmatrix.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# -- FD = 0.22
masked_FD_0.22_fcmatrix <-matrix(0,nrow=718,ncol=718)
masked_FD_0.22_fcmatrix<-ifelse(mask==1,FD_0.22_fcmatrix,0)
#write.table(masked_FD_0.22_fcmatrix, paste0("masked_FD_0.22_fcmatrix.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# -- FD = 0.20
masked_FD_0.20_fcmatrix <-matrix(0,nrow=718,ncol=718)
masked_FD_0.20_fcmatrix<-ifelse(mask==1,FD_0.20_fcmatrix,0)
#write.table(masked_FD_0.20_fcmatrix, paste0("masked_FD_0.20_fcmatrix.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# -- FD = 0.18
masked_FD_0.18_fcmatrix <-matrix(0,nrow=718,ncol=718)
masked_FD_0.18_fcmatrix<-ifelse(mask==1,FD_0.18_fcmatrix,0)
#write.table(masked_FD_0.18_fcmatrix, paste0("masked_FD_0.18_fcmatrix.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# -- FD = 0.15
masked_FD_0.15_fcmatrix <-matrix(0,nrow=718,ncol=718)
masked_FD_0.15_fcmatrix<-ifelse(mask==1,FD_0.15_fcmatrix,0)
#write.table(masked_FD_0.15_fcmatrix, paste0("masked_FD_0.15_fcmatrix.csv"), row.names=FALSE, col.names=FALSE, sep=",")




# ----- From here on data used for FC matrixes was denoised with FC<0.5

#---------------------------------------------------------------
#----- Full FC - Movie-Rest Thresholded - FULL SAMPLE ----------
#---------------------------------------------------------------
# Note that the step to calculate movie-rest difference for each subject was already calculated using script PRIMENET.ScalarPconn_BrainMaps_Visualization
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn_thresholded")
subject.names = c("NDARAE012DGA|NDARAG340ERT|NDARAV610EY3|NDARBE123PWH|NDARBG188RA5|NDARBK082PDD|NDARBK638HLZ|NDARBU928LV0|NDARCA153NKE|NDARCA690EBC|NDARCF052AE0|NDARCG159AAP|NDARCG808HDJ|NDARCL590LPD|NDARCM135DVC|NDARCM302VJ1|NDARCR582GKJ|NDARCU118LMX|NDARCW933FD5|NDARCW963FP9|NDARDC704GKW|NDARDH086ZKK|NDARDL511UND|NDARDR067YMC|NDARDV245WJG|NDARDY150ZP9|NDAREC964CRA|NDAREE675XRY|NDAREK801BPB|NDARFG851ZNZ|NDARFM619GTV|NDARFM749LF3|NDARFV780ABD|NDARFW972KFQ|NDARFY009MNL|NDARGB000CW8|NDARGB441VVD|NDARGE536BGD|NDARGJ395FKP|NDARGK041TPB|NDARGL800LDW|NDARGM196JMM|NDARGX443CEU|NDARGZ038DRL|NDARHB764VZ2|NDARHC825ZFZ|NDARHD931FNA|NDARHR372GJ7|NDARHU896TWV|NDARHW270BD0|NDARHX963YU1|NDARJC010YYF|NDARJE686DJL|NDARJF517HC8|NDARJL303FKR|NDARJP444DZM|NDARJV268PNW|NDARJV377HG4|NDARJX258XF0|NDARJZ679KXJ|NDARKF909WM5|NDARKN509RP9|NDARKP815KPZ|NDARKY667THK|NDARLF446MT5|NDARLL720BGU|NDARLM196YRG|NDARLR030EW6|NDARLY483UNZ|NDARLZ701LJ3|NDARMA449JDZ|NDARMA449YB6|NDARMH249AWF|NDARMK825WAX|NDARMM137PT6|NDARMT784NED|NDARMU053YEU|NDARMV319CAT|NDARMV605LGH|NDARMW178UDD|NDARND348HB3|NDARNE758RD6|NDARNF873FCV|NDARNH147WGN|NDARNL134VF0|NDARNR734JZH|NDARNT541VT2|NDARPC817XZ5|NDARPE056ACA|NDARPF937BDQ|NDARPL215MTH|NDARPW577WJ7|NDARPW786GC4|NDARRC295CHW|NDARRD326KB9|NDARRG199RU4|NDARRJ989YPA|NDARRK213WCF|NDARRK882CLT|NDARRP818DWL|NDARRU979UBW|NDARRV480PU1|NDARRW680PHD|NDARRW940BL6|NDARRY006EMB|NDARRY280KNW|NDARTE785ZMJ|NDARTG679NKQ|NDARTH473LF8|NDARTK933KL9|NDARTU777GVV|NDARTW889JN9|NDARTX659HAF|NDARUC851WHU|NDARUG323DM3|NDARUJ779NM0|NDARUL456EER|NDARUM791WPF|NDARUP249AMD|NDARUR987CDM|NDARUT470BM4|NDARUV041YCY|NDARUW816MP3|NDARVB151GXF|NDARVC195NLH|NDARVC711ZK0|NDARVT488RXJ|NDARWA622HHZ|NDARWG798MJG|NDARWH725TXP|NDARWN523GVF|NDARWP595TE6|NDARWR247CE1|NDARWR678HLF|NDARXB692PXC|NDARXD502MC1|NDARXE193CZ1|NDARXF203DCD|NDARXH597ML1|NDARXR346UT5|NDARXR637JER|NDARXU018RGY|NDARXV294YRJ|NDARXY532ZTT|NDARXZ902NFM|NDARYA503XVQ|NDARYA955CY1|NDARYH697TPA|NDARYL124VM6|NDARYL758JGG|NDARYM277DEA|NDARYR829KD8|NDARYU120NDA|NDARZE963MEU|NDARZJ016GL0|NDARZM903TNL|NDARZW930MF2")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "difference"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = ",")
})

no.sub = length(filesList)
no.sub

array.list <- abind(filesList)
difference_mat <-array(array.list,dim= c(718,718,no.sub))
dim(difference_mat)

mean_difference_mat = rowSums(difference_mat, dims = 2)
mean_difference_mat = mean_difference_mat/no.sub
diag(mean_difference_mat) <- max(mean_difference_mat)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_difference_mat, paste0("fcmatrix_thresholded_difference_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# --------- Reorder pconn using script PRIMENET.ciftiVisualization -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssuerest.manuscript/analysis")
matNet <- read.csv("fcmatrix_thresholded_difference_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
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

png("fcmatrix_thresholded_difference_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()




#---------------------------------------------------------------
#---- Full FC - Movie-Rest Unthresholded - 80% SAMPLE ----------
#---------------------------------------------------------------
library(lattice)
library(ggplot2)
library(reshape2)
library(abind)

# --------- Create mean fcmatrix for the movie-rest difference
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2_pconn")
subject.names = c("NDARAE012DGA|NDARAV610EY3|NDARBE123PWH|NDARBU928LV0|NDARCM135DVC|NDARCR582GKJ|NDARCU118LMX|NDARCW933FD5|NDARDL511UND|NDAREC964CRA|NDAREE675XRY|NDARFG851ZNZ|NDARFM619GTV|NDARFM749LF3|NDARFV780ABD|NDARFW972KFQ|NDARGB441VVD|NDARGE536BGD|NDARGK041TPB|NDARGL800LDW|NDARHX963YU1|NDARJC010YYF|NDARJE686DJL|NDARJF517HC8|NDARJL303FKR|NDARJV377HG4|NDARJX258XF0|NDARKF909WM5|NDARKY667THK|NDARLF446MT5|NDARLL720BGU|NDARLR030EW6|NDARLY483UNZ|NDARMA449YB6|NDARMT784NED|NDARMV319CAT|NDARMV605LGH|NDARMW178UDD|NDARND348HB3|NDARNE758RD6|NDARNH147WGN|NDARNL134VF0|NDARNT541VT2|NDARPC817XZ5|NDARPE056ACA|NDARPW786GC4|NDARRG199RU4|NDARRK213WCF|NDARRP818DWL|NDARRU979UBW|NDARRW940BL6|NDARRY280KNW|NDARTE785ZMJ|NDARTG679NKQ|NDARTU777GVV|NDARTX659HAF|NDARUC851WHU|NDARUM791WPF|NDARUP249AMD|NDARUR987CDM|NDARUT470BM4|NDARUV041YCY|NDARUW816MP3|NDARVB151GXF|NDARVC195NLH|NDARWG798MJG|NDARWH725TXP|NDARXE193CZ1|NDARXF203DCD|NDARXH597ML1|NDARXV294YRJ|NDARXY532ZTT|NDARYA503XVQ|NDARYR829KD8|NDARYU120NDA|NDARZE963MEU|NDARZJ016GL0|NDARZW930MF2")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "unthresmat_difference___"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = ",")
})

no.sub = length(filesList)
no.sub

array.list <- abind(filesList)
difference_mat <-array(array.list,dim= c(718,718,no.sub))
dim(difference_mat)

mean_difference_mat = rowSums(difference_mat, dims = 2)
mean_difference_mat = mean_difference_mat/no.sub
diag(mean_difference_mat) <- max(mean_difference_mat)
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_difference_mat, paste0("fcmatrix_unthresholded_difference_n78_MovieDM_bold7-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# --------- Reorder pconn using script PRIMENET.ciftiConversion -------
# Then go to next step

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2_pconn")
matNet <- read.csv("fcmatrix_unthresholded_difference_n78_MovieDM_bold7-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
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

png("fcmatrix_unthresholded_difference_n78_MovieDM_bold7-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()

png("fcmatrix_unthresholded_legend.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()

# theme(axis.text.x = element_text(angle = 35, vjust = 1, size = 10, hjust = 1)) +
# theme(axis.text.y = element_text(vjust = 1, size = 10, hjust = 1)) + 
# theme(axis.text.x = element_text(size=10, vjust=1,colour="black", family="Arial")) +
# theme(axis.text.y = element_text(size=10, vjust=1,colour="black", family="Arial")) +



#---------------------------------------------------------------
#----- Full FC - Movie-Rest Thresholded - 80% SAMPLE ----------
#---------------------------------------------------------------
# Calculate movie-rest difference per subject using 80% sample mask
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/single_iter/full_fmat_untresholded___N125_80perc_all/pvalueSweep_FINAL")
#mask <- read.csv("iter1__CVresults_pmat_term2___N125_80perc_all_CV-1.9e-07-LOOCV-157.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2_pconn")
mask <- read.csv("iter1__CVresults_MovieDM_pmat_term2_N63_80perc_all_CV-1.9e-07-LOOCV-157.csv", header=FALSE) ; mask <- as.matrix(mask); diag(mask) <- 0
subject.names = c("NDARAE012DGA", "NDARAV610EY3", "NDARBE123PWH", "NDARBU928LV0", "NDARCM135DVC", "NDARCR582GKJ", "NDARCU118LMX", "NDARCW933FD5", "NDARDL511UND", "NDAREC964CRA", "NDAREE675XRY", "NDARFG851ZNZ", "NDARFM619GTV", "NDARFM749LF3", "NDARFV780ABD", "NDARFW972KFQ", "NDARGB441VVD", "NDARGE536BGD", "NDARGK041TPB", "NDARGL800LDW", "NDARHX963YU1", "NDARJC010YYF", "NDARJE686DJL", "NDARJF517HC8", "NDARJL303FKR", "NDARJV377HG4", "NDARJX258XF0", "NDARKF909WM5", "NDARKY667THK", "NDARLF446MT5", "NDARLL720BGU", "NDARLR030EW6", "NDARLY483UNZ", "NDARMA449YB6", "NDARMT784NED", "NDARMV319CAT", "NDARMV605LGH", "NDARMW178UDD", "NDARND348HB3", "NDARNE758RD6", "NDARNH147WGN", "NDARNL134VF0", "NDARNT541VT2", "NDARPC817XZ5", "NDARPE056ACA", "NDARPW786GC4", "NDARRG199RU4", "NDARRK213WCF", "NDARRP818DWL", "NDARRU979UBW", "NDARRW940BL6", "NDARRY280KNW", "NDARTE785ZMJ", "NDARTG679NKQ", "NDARTU777GVV", "NDARTX659HAF", "NDARUC851WHU", "NDARUM791WPF", "NDARUP249AMD", "NDARUR987CDM", "NDARUT470BM4", "NDARUV041YCY", "NDARUW816MP3")
no.sub <- length(subject.names)
no.sub

#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn_unthresholded")
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2-bold1_diff_unthresholded")
pb <- txtProgressBar(0, length(subject.names), style = 3) 

for (name in subject.names){
  setTxtProgressBar(pb, name)
  pconn_movie = paste(name, "_bold7_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
  pconn_rest = paste(name, "_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv", sep = "")
  movie.mat <- read.csv(pconn_movie, header=FALSE, sep="\t"); movie.mat = as.matrix(movie.mat)
  movie_sig<-matrix(0,nrow=718,ncol=718); movie_sig<-ifelse(mask==1,movie.mat,0)
  rest.mat <- read.csv(pconn_rest, header=FALSE, sep="\t"); rest.mat = as.matrix(rest.mat)
  rest_sig<-matrix(0,nrow=718,ncol=718); rest_sig<-ifelse(mask==1,rest.mat,0)
  difference = movie_sig - rest_sig
  write.table(difference, paste0("thresmat__1iterMask_difference___",name, "_MovieDM_bold7-1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.csv"), row.names=FALSE, col.names=FALSE, sep=",")
}
close(pb)


library(lattice)
library(ggplot2)
library(reshape2)
library(abind)

# --------- Create mean fcmatrix for the movie-rest difference
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_diff_pconn_thresholded")
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2-bold1_diff_unthresholded")
subject.names = c("NDARAE012DGA|NDARAV610EY3|NDARBE123PWH|NDARBU928LV0|NDARCM135DVC|NDARCR582GKJ|NDARCU118LMX|NDARCW933FD5|NDARDL511UND|NDAREC964CRA|NDAREE675XRY|NDARFG851ZNZ|NDARFM619GTV|NDARFM749LF3|NDARFV780ABD|NDARFW972KFQ|NDARGB441VVD|NDARGE536BGD|NDARGK041TPB|NDARGL800LDW|NDARHX963YU1|NDARJC010YYF|NDARJE686DJL|NDARJF517HC8|NDARJL303FKR|NDARJV377HG4|NDARJX258XF0|NDARKF909WM5|NDARKY667THK|NDARLF446MT5|NDARLL720BGU|NDARLR030EW6|NDARLY483UNZ|NDARMA449YB6|NDARMT784NED|NDARMV319CAT|NDARMV605LGH|NDARMW178UDD|NDARND348HB3|NDARNE758RD6|NDARNH147WGN|NDARNL134VF0|NDARNT541VT2|NDARPC817XZ5|NDARPE056ACA|NDARPW786GC4|NDARRG199RU4|NDARRK213WCF|NDARRP818DWL|NDARRU979UBW|NDARRW940BL6|NDARRY280KNW|NDARTE785ZMJ|NDARTG679NKQ|NDARTU777GVV|NDARTX659HAF|NDARUC851WHU|NDARUM791WPF|NDARUP249AMD|NDARUR987CDM|NDARUT470BM4|NDARUV041YCY|NDARUW816MP3")

files = NULL; filesList = NULL
files = intersect(list.files(pattern = subject.names), list.files(pattern = "thresmat__1iterMask"))
filesList <- lapply(files,function(i){
  read.csv(i, header=FALSE, sep = ",")
})

no.sub = length(filesList)
no.sub

array.list <- abind(filesList)
difference_mat <-array(array.list,dim= c(718,718,no.sub))
dim(difference_mat)

mean_difference_mat = rowSums(difference_mat, dims = 2)
mean_difference_mat = mean_difference_mat/no.sub
diag(mean_difference_mat) <- max(mean_difference_mat)
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
write.table(mean_difference_mat, paste0("fcmatrix_thresholded_difference_n63_MovieDM_bold7-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"), row.names=FALSE, col.names=FALSE, sep=",")

# --------- Reorder pconn using script PRIMENET.ciftiVisualization -------
# -- This is to show the FC matrix, not necessary for brain maps
# -- If creating a thresholded brain map, the step here requires converstion of csv to pconn

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssuerest.manuscript/analysis")
matNet <- read.csv("fcmatrix_thresholded_difference_n125_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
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

png("fcmatrix_thresholded_difference_n125_bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()