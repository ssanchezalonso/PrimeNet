#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
library(lattice)
library(ggplot2)
library(reshape2)
library(abind)


#---------------------------------------------------------------
#--------- Matrix - Edge Sum Unthresholded ---------------------
#---------------------------------------------------------------

# --------- Reorder pconn using script PRIMENET.ciftiVisualization -------
# pmask_term2_sum_1050iter_p1.9e-07_withDiagonal.csv.pconn (from PRIMENET_Mask file)

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
matNet <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_withDiagonal_REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
matNet = as.matrix(matNet)
Network <- c(1:718)
rownames(matNet) <- Network
colnames(matNet) <- Network
dim(matNet)
diag(matNet) <- 1050

print(matNet)
longData<-melt(matNet)
#longData<-longData[longData$value!=0,]
longData$Var2 = as.factor(longData$Var2)
max(longData$value) # 1050
min(longData$value) # 0


p = ggplot(data = longData, aes(Var1, forcats::fct_rev(Var2)))+
  geom_raster(aes(fill=value)) +
  #scale_fill_gradientn(limit = c(0,1050), colours = c("#0F0200", "#4C0F00", "#8A1500",  "#CD1C01", "#FF3001", "#FF5F01", "#FF9102", "#FFB902", "#FFF303")) + 
  scale_fill_gradientn(limit = c(0,1050), colours = c("white",  "#FDD5C0", "#F29B77",  "#A81627")) + # #1E5CA3", "#87BDD9", "#CBE1EE",
  theme_classic()+ theme(axis.text.x = element_text(angle = 35, vjust = 1, size = 10, hjust = 1)) +
  theme(axis.text.y = element_text(vjust = 1, size = 10, hjust = 1)) + 
  theme(axis.text.x = element_text(size=10, vjust=1,colour="black", family="Arial")) +
  theme(axis.text.y = element_text(size=10, vjust=1,colour="black", family="Arial")) +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        panel.grid.major = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank(),
        axis.ticks = element_blank(),
        legend.justification = c(1, 0),
        legend.position = c(1, 0.7), # to create legend change to legend.position = c(1, 0.7),
        legend.direction = "horizontal")+
  guides(fill = guide_colorbar(barwidth = 7, barheight = 1,
        title.position = "top", title.hjust = 0.5)) +coord_fixed()
p

png("pmask_term2_sum_1050iter_p1.9e-07_edgeSum_unthresholded_withDiagonal_REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()

png("legend_pmask_term2_sum_1050iter_p1.9e-07_edgeSum_unthresholded_withDiagonal_REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()





#---------------------------------------------------------------
#--------- Matrix - Edge Sum Thresholded -----------------------
#---------------------------------------------------------------

# --------- Reorder pconn using script PRIMENET.ciftiVisualization -------

# --------- load reordered pconn and create FC matrix -------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis")
matNet <- read.csv("pmask_term2_sum_1050iter_p1.9e-07_scalar_withDiagonal_max1050.REORDERED.pconn.nii.csv", header=FALSE, sep="\t")
matNet = as.matrix(matNet)
Network <- c(1:718)
rownames(matNet) <- Network
colnames(matNet) <- Network
dim(matNet)
diag(matNet) <- 1050

print(matNet)
longData<-melt(matNet)
#longData<-longData[longData$value!=0,]
longData$Var2 = as.factor(longData$Var2)
max(longData$value) # 1050
min(longData$value) # 0


p = ggplot(data = longData, aes(Var1, forcats::fct_rev(Var2)))+
  geom_raster(aes(fill=value)) +
  # scale_fill_gradientn(limit = c(0,1050), colours = c("#0F0200", "#4C0F00", "#8A1500",  "#CD1C01", "#FF3001", "#FF5F01", "#FF9102", "#FFB902", "#FFF303")) +
  scale_fill_gradientn(limit = c(0,1050), colours = c("white",  "#FDD5C0", "#F29B77",  "#A81627")) + # #1E5CA3", "#87BDD9", "#CBE1EE",
  theme_classic()+ theme(axis.text.x = element_text(angle = 35, vjust = 1, size = 10, hjust = 1)) +
  theme(axis.text.y = element_text(vjust = 1, size = 10, hjust = 1)) + 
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
                               title.position = "top", title.hjust = 0.5)) +coord_fixed()
p

png("pmask_term2_sum_1050iter_p1.9e-07_edgeSum_thresholded_withDiagonal_max1050.REORDERED.pconn.png", width = 8, height = 6, units = 'in', res = 300)
p
dev.off()





