# -- This script creates lineplots of mean ACC and AUC across truncted bolds

# Packages
library("extrafont")

# -- Functions
std.error <- function(x, na.rm = T) {
  sqrt(var(x, na.rm = na.rm)/length(x[complete.cases(x)]))
}

# alternative way of calculating SE of the mean
# Remember that SD= square root of the variance
#computation of the standard error of the mean
#sem<-sd(x)/sqrt(length(x))
#95% confidence intervals of the mean
#c(mean(x)-2*sem,mean(x)+2*sem)

# -------------------------------------------
# -- Load data from folder with ACC values --
# -------------------------------------------

setwd("/Users/ss2569/Desktop/bold7_movie2DM_concatenatedRest/Accuracy")
#setwd("/Users/ss2569/Desktop/bold6_movie1TP_concatenatedRest/Accuracy")
#setwd("/Users/ss2569/Desktop/bold6_movie1TP/Accuracy")
#setwd("/Users/ss2569/Desktop/bold7_movie2DM/Accuracy")

file_list <- list.files(getwd(), pattern="bold7_ACC")
# length(file_list)
# file_list = file_list[1:53]
length(file_list)

# -- row bind individual ACC files
for (file in file_list){
  
  # if the merged dataset doesn't exist, create it
  if (!exists("ACC_dataset")){
    ACC_dataset <- read.csv(file, header=TRUE)
    ACC_dataset <- ACC_dataset
  }
  
  # if the merged dataset does exist, append to it
  else {
    temp_dataset <-read.csv(file, header=TRUE)
    ACC_dataset<-rbind(ACC_dataset, temp_dataset)
    rm(temp_dataset)
  }
  
}

head(ACC_dataset)
write.csv(ACC_dataset, file="ACC_dataset.csv",row.names=FALSE)


# -- Load data if needed 
ACC_data <- read.csv("ACC_dataset.csv", header=TRUE)
head(ACC_data)


# Calculate means and SD for train and test
library(plyr)
# acc_agg = ddply(ACC_data, .(prediction, frames, dataset), function(x){
#   c(mean=mean(x$accuracy), se = std.error(x$accuracy))
# })

acc_agg = ddply(ACC_data, .(prediction, frames, dataset), function(x){
  c(mean=mean(x$accuracy), sd = sd(x$accuracy))
})
head(acc_agg)
write.csv(acc_agg, file="ACC_dataset_means.csv",row.names=FALSE)


# ---- Plot for train data
setwd("/Users/ss2569/Desktop/bolds6-7_truncated_plots")
bold6_movie1TP_acc <- read.csv("bold6_movie1TP_ACC_dataset_means.csv", header=TRUE)
bold7_movie2DM_acc <- read.csv("bold7_movie2DM_ACC_dataset_means.csv", header=TRUE)
bold6_movie1TP_acc_trunc <- read.csv("bold6_movie1TP_truncBolds_ACC_dataset_means.csv", header=TRUE)
bold7_movie2DM_acc_trunc <- read.csv("bold7_movie2DM_truncBolds_ACC_dataset_means.csv", header=TRUE)


# -- create dataset with only train data
movie1TP_acc_train <- bold6_movie1TP_acc[ which(bold6_movie1TP_acc$dataset=='train'),]
movie1TP_acc_train$frames = as.numeric(as.character(movie1TP_acc_train$frames))

movie2DM_acc_train <- bold7_movie2DM_acc[ which(bold7_movie2DM_acc$dataset=='train'),]
movie2DM_acc_train$frames = as.numeric(as.character(movie2DM_acc_train$frames))

movie1TP_acc_train_trunc <- bold6_movie1TP_acc_trunc[ which(bold6_movie1TP_acc_trunc$dataset=='train'),]
movie1TP_acc_train_trunc$frames = as.numeric(as.character(movie1TP_acc_train_trunc$frames))

movie2DM_acc_train_trunc <- bold7_movie2DM_acc_trunc[ which(bold7_movie2DM_acc_trunc$dataset=='train'),]
movie2DM_acc_train_trunc$frames = as.numeric(as.character(movie2DM_acc_train_trunc$frames))

# -- computer standard error bars
movie1TP_acc_train$lower = movie1TP_acc_train$mean + movie1TP_acc_train$sd
movie1TP_acc_train$upper = movie1TP_acc_train$mean - movie1TP_acc_train$sd

movie2DM_acc_train$lower = movie2DM_acc_train$mean + movie2DM_acc_train$sd
movie2DM_acc_train$upper = movie2DM_acc_train$mean - movie2DM_acc_train$sd

movie1TP_acc_train_trunc$lower = movie1TP_acc_train_trunc$mean + movie1TP_acc_train_trunc$sd
movie1TP_acc_train_trunc$upper = movie1TP_acc_train_trunc$mean - movie1TP_acc_train_trunc$sd

movie2DM_acc_train_trunc$lower = movie2DM_acc_train_trunc$mean + movie2DM_acc_train_trunc$sd
movie2DM_acc_train_trunc$upper = movie2DM_acc_train_trunc$mean - movie2DM_acc_train_trunc$sd


# -- combine datasets
#acc_train <- rbind(movie1TP_acc_train, movie2DM_acc_train)
acc_train <- rbind(movie1TP_acc_train_trunc, movie2DM_acc_train_trunc)


library("extrafont")
#font_import()
loadfonts()
library(ggplot2)

pd <- position_dodge(width = 0.2) # move them .2 to the left and right

gbase  = ggplot(acc_train, aes(y=mean, colour=prediction)) + 
  geom_errorbar(aes(ymin=lower, ymax=upper), width=.3, position=pd) +
  geom_point(position=pd) + theme_classic() +
  labs(x = "Accuracy", y = "", fill = "" ) +
  theme(axis.title.x = element_text(size=18, face="bold", vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=18, face="bold", vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=18, face="bold", vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=18, face="bold", vjust=1,colour="black",family="Arial")) +
  scale_y_continuous(limits = c(0.5,1), breaks=scales::pretty_breaks(n=3)) +
  scale_x_continuous(limits = c(50,750), breaks=scales::pretty_breaks(n=8))  #+ scale_x_continuous(limits = c(75,750))
  gline = gbase + geom_line(position=pd)  + aes(x=frames)
  #print(gline + aes(x=Frames))
gline

png("acc_train__bold7vsRest1+2_trainData__term2_80perc_all_CV--1.9e-07-LOOCV-84_test_fittedValues.png", width = 6, height = 4, units = 'in', res = 800)
gline
dev.off()




library(ggplot2)
# ---- Plot for test data
# acc_test <- acc_agg[ which(acc_agg$dataset=='test'),]
# str(acc_test)

setwd("/Users/ss2569/Desktop/bolds6-7_truncated_plots")
bold6_movie1TP_acc <- read.csv("bold6_movie1TP_ACC_dataset_means.csv", header=TRUE)
bold7_movie2DM_acc <- read.csv("bold7_movie2DM_ACC_dataset_means.csv", header=TRUE)
bold6_movie1TP_acc_trunc <- read.csv("bold6_movie1TP_truncBolds_ACC_dataset_means.csv", header=TRUE)
bold7_movie2DM_acc_trunc <- read.csv("bold7_movie2DM_truncBolds_ACC_dataset_means.csv", header=TRUE)

# -- create dataset with only train data
movie1TP_acc_test <- bold6_movie1TP_acc[ which(bold6_movie1TP_acc$dataset=='test'),]
movie1TP_acc_test$frames = as.numeric(as.character(movie1TP_acc_test$frames))

movie2DM_acc_test <- bold7_movie2DM_acc[ which(bold7_movie2DM_acc$dataset=='test'),]
movie2DM_acc_test$frames = as.numeric(as.character(movie2DM_acc_test$frames))

movie1TP_acc_test_trunc <- bold6_movie1TP_acc_trunc[ which(bold6_movie1TP_acc_trunc$dataset=='test'),]
movie1TP_acc_test_trunc$frames = as.numeric(as.character(movie1TP_acc_test_trunc$frames))

movie2DM_acc_test_trunc <- bold7_movie2DM_acc_trunc[ which(bold7_movie2DM_acc_trunc$dataset=='test'),]
movie2DM_acc_test_trunc$frames = as.numeric(as.character(movie2DM_acc_test_trunc$frames))


# -- computer standard error bars
movie1TP_acc_test$lower = movie1TP_acc_test$mean + movie1TP_acc_test$sd
movie1TP_acc_test$upper = movie1TP_acc_test$mean - movie1TP_acc_test$sd

movie2DM_acc_test$lower = movie2DM_acc_test$mean + movie2DM_acc_test$sd
movie2DM_acc_test$upper = movie2DM_acc_test$mean - movie2DM_acc_test$sd

movie1TP_acc_test_trunc$lower = movie1TP_acc_test_trunc$mean + movie1TP_acc_test_trunc$sd
movie1TP_acc_test_trunc$upper = movie1TP_acc_test_trunc$mean - movie1TP_acc_test_trunc$sd

movie2DM_acc_test_trunc$lower = movie2DM_acc_test_trunc$mean + movie2DM_acc_test_trunc$sd
movie2DM_acc_test_trunc$upper = movie2DM_acc_test_trunc$mean - movie2DM_acc_test_trunc$sd

# --- Here is where you define your dataset
#acc_test <- rbind(movie1TP_acc_test, movie2DM_acc_test)
#acc_test <- rbind(movie1TP_acc_test_trunc, movie2DM_acc_test_trunc)
acc_test <- rbind(movie1TP_acc_test_trunc, movie2DM_acc_test_trunc)

acc_test$frames = as.numeric(as.character(acc_test$frames))

acc_test$lower = acc_test$mean + acc_test$sd
acc_test$upper = acc_test$mean - acc_test$sd

pd <- position_dodge(width = 0.2) # move them .2 to the left and right

gbase  = ggplot(acc_test, aes(y=mean, colour=prediction)) + 
  geom_errorbar(aes(ymin=lower, ymax=upper), width=.3, position=pd) +
  geom_point(position=pd) + theme_classic() +
  labs(x = "Accuracy", y = "", fill = "" ) +
  theme(axis.title.x = element_text(size=18, face="bold", vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=18, face="bold", vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=18, face="bold", vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=18, face="bold", vjust=1,colour="black",family="Arial")) +
  scale_y_continuous(limits = c(0.5,1))
gline = gbase + geom_line(position=pd)  + aes(x=frames)
#print(gline + aes(x=Frames))
gline

png("acc_test__bold6-7vsRest1+2_testData__term2_80perc_all_CV--1.9e-07-LOOCV-84_test_fittedValues.png", width = 6, height = 4, units = 'in', res = 800)
gline
dev.off()


# --- Plot with only means and standard errors
colnames(acc_test)
head(acc_test)

pd <- position_dodge(width =0.2) # move them .2 to the left and right
library(ggplot2)
plot = ggplot(acc_test,aes(x = frames, y = mean,colour=prediction)) +
  geom_errorbar(aes(ymin = lower, ymax = upper),width = 0.1,size= 0.5, position=pd) +
  geom_point(shape = 15,size=4, position=pd) + theme_classic() +
  labs(x = "Frames in Movie Scan", y = "Accuracy", fill = "" ) +
  scale_colour_manual(values = c("#F76A62", "#2F85B8")) +
  theme(axis.title.x = element_text(size=18, vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=18,  vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=18,  vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=18, vjust=1,colour="black",family="Arial")) +
  scale_y_continuous(limits = c(0.2,1), breaks=scales::pretty_breaks(n=3)) +
  scale_x_continuous(limits = c(65,750), breaks=scales::pretty_breaks(n=7)) 

plot

png("acc_test__bold6-7vsRest1+2_testData__term2_80perc_all_CV--1.9e-07-LOOCV-84_test_fittedValues.png", width = 10, height = 3, units = 'in', res = 800)
plot
dev.off()



# -------------------------------------------
# ------ ROC Curves per Truncated BOLD ------
# -------------------------------------------
frame ="750"
#setwd(paste0("/Users/ss2569/Desktop/bold6_movie1TP/", frame, "F_testFitted"))
#setwd(paste0("/Users/ss2569/Desktop/bold7_movie2DM/", frame, "F_testFitted"))
setwd(paste0("/Users/ss2569/Desktop/bold7_movie2DM_concatenatedRest/", frame, "F_testFitted"))
#setwd(paste0("/Users/ss2569/Desktop/bold6_movie1TP_concatenatedRest/", frame, "F_testFitted"))

list.files()

file_list1 <- list.files(getwd())
length(file_list1)
file_list = file_list1[1:500]
#file_list = file_list1 # unselected if you want all data
length(file_list)

fittedValues=NULL
for (file in file_list){
  
  # if the merged dataset doesn't exist, create it
  if (!exists("fittedValues")){
    fittedValues <- read.csv(file, header=TRUE)
    fittedValues <- fittedValues[ -c(1) ]
  }
  
  # if the merged dataset does exist, append to it
  else {
    temp_dataset <-read.csv(file, header=TRUE)
    temp_dataset <- temp_dataset[ -c(1) ]
    fittedValues<-rbind(fittedValues, temp_dataset)
    rm(temp_dataset)
  }
  
}

setwd("/Users/ss2569/Desktop/bold7_movie2DM_concatenatedRest")
#setwd("/Users/ss2569/Desktop/bold6_movie1TP_concatenatedRest")

trainLabels <- read.csv("testLabels.csv", header=FALSE); labels <- trainLabels$V1
fittedValues$labels <- rep_len(labels, length.out=500*32)
fittedValues$frames <- rep_len(frame, length.out=500*32)
write.table(fittedValues, paste0("fittedValuesbyFrame/", frame, "F__fittedValues.csv"), row.names=FALSE, col.names=TRUE, sep=",")



# Combine all datasets together
#setwd("/Users/ss2569/Desktop/bold6_movie1TP/fittedValuesbyFrame")
#setwd("/Users/ss2569/Desktop/bold7_movie2DM/fittedValuesbyFrame")
setwd("/Users/ss2569/Desktop/bold7_movie2DM_concatenatedRest/fittedValuesbyFrame")
#setwd("/Users/ss2569/Desktop/bold6_movie1TP_concatenatedRest/fittedValuesbyFrame")


list.files()
df75<- read.csv("75F__fittedValues.csv", header=TRUE, sep=",")
df100<- read.csv("100F__fittedValues.csv", header=TRUE, sep=",")
df125<- read.csv("125F__fittedValues.csv", header=TRUE, sep=",")
df150<- read.csv("150F__fittedValues.csv", header=TRUE, sep=",")
df175<- read.csv("175F__fittedValues.csv", header=TRUE, sep=",")
df200<- read.csv("200F__fittedValues.csv", header=TRUE, sep=",")
df225<- read.csv("225F__fittedValues.csv", header=TRUE, sep=",")
df250<- read.csv("250F__fittedValues.csv", header=TRUE, sep=",")

df275<- read.csv("275F__fittedValues.csv", header=TRUE, sep=",")
df300<- read.csv("300F__fittedValues.csv", header=TRUE, sep=",")
df325<- read.csv("325F__fittedValues.csv", header=TRUE, sep=",")
df350<- read.csv("350F__fittedValues.csv", header=TRUE, sep=",")
df375<- read.csv("375F__fittedValues.csv", header=TRUE, sep=",")
df400<- read.csv("400F__fittedValues.csv", header=TRUE, sep=",")
df425<- read.csv("425F__fittedValues.csv", header=TRUE, sep=",")
df450<- read.csv("450F__fittedValues.csv", header=TRUE, sep=",")

df475<- read.csv("475F__fittedValues.csv", header=TRUE, sep=",")
df500<- read.csv("500F__fittedValues.csv", header=TRUE, sep=",")
df525<- read.csv("525F__fittedValues.csv", header=TRUE, sep=",")
df550<- read.csv("550F__fittedValues.csv", header=TRUE, sep=",")
df575<- read.csv("575F__fittedValues.csv", header=TRUE, sep=",")
df600<- read.csv("600F__fittedValues.csv", header=TRUE, sep=",")
df625<- read.csv("625F__fittedValues.csv", header=TRUE, sep=",")
df650<- read.csv("650F__fittedValues.csv", header=TRUE, sep=",")
df675<- read.csv("675F__fittedValues.csv", header=TRUE, sep=",")
df700<- read.csv("700F__fittedValues.csv", header=TRUE, sep=",")
df725<- read.csv("725F__fittedValues.csv", header=TRUE, sep=",")
df750<- read.csv("750F__fittedValues.csv", header=TRUE, sep=",")



#test.fitted.values = rbind(df75, df100, df125, df150, df175, df200, df225, df250)
#test.fitted.values = rbind(df75, df100, df125, df150, df175, df200, df225, df250, df275, df300, df325, df350, df375, df400, df425, df450, 
#                           df475, df500, df525, df550, df575, df600, df625, df650, df675, df700, df725, df750)
test.fitted.values = rbind(df100, df125, df150, df175, df200, df225, df250, df275, df300, df325, df350, df375, df400, df425, df450, 
                           df475, df500, df525, df550, df575, df600, df625, df650, df675, df700, df725, df750)
#test.fitted.values = rbind(df100, df125, df150, df175, df200, df225, df250)

head(test.fitted.values)

# -- Create plot with ROC curves
colnames(test.fitted.values)
head(test.fitted.values)
sapply(test.fitted.values, class)


test.fitted.values$labels = as.factor(test.fitted.values$labels)
test.fitted.values$frames = as.factor(test.fitted.values$frames)
levels(test.fitted.values$frames)
levels(test.fitted.values$labels)
levels(test.fitted.values$labels) <- c("movie","rest")

library(colorspace)
sequential_hcl(36, palette = "Blues3")
# [1] "#00366C" "#003E75" "#00477F" "#005089" "#005995" "#0062A0" "#006BAC" "#0074B7" "#017DC3" "#2C86CA" "#438ECF" "#5596D5" "#659FDA" "#72A7DF" "#7FAFE4" "#8CB6E9"
# [17] "#97BEEE" "#A2C5F2" "#ADCCF6" "#B7D3F9" "#C1DAFC" "#CBE0FF" "#D4E6FF" "#DCEBFF" "#E4F0FF" "#ECF4FF" "#F3F7FF" "#F9F9F9"
sequential_hcl(16, palette = "Reds3")

head(test.fitted.values)
#---- ROC Curves with ggplot
library(viridis)
library(plotROC)
ROCAge <- ggplot(test.fitted.values, aes(d = labels, m = rest.movie, colour=frames)) + 
  geom_roc(n.cuts=0, lwd =1) + theme_classic() + theme(legend.position="right") + #scale_colour_viridis_d(option = "plasma", direction =1) +
  #scale_colour_manual(values = c("#990000", "#d7301f", "#ef6548", "#fc8d59", "#fdbb84", "#fdd49e", "#fee8c8", "#fff7ec")) +
  # scale_colour_manual(values = c("#FF636D", "#F84855", "#EE253A", "#D21E32", "#B71729", "#9D0F20", "#820617", "#69000C")) +
   scale_colour_manual(values = c("#C9DFFE", "#C2DAFC", "#BAD5FA", "#B2D0F8", "#AACBF5", "#A2C5F2", "#99BFEF", "#91BAEB", "#88B4E8", "#7EAEE4", 
                                  "#74A8E0", "#69A1DC", "#5E9BD8", "#5295D4", "#448ECF", "#3388CB", "#1A81C7", "#74A8E0", "#007BC0", "#0074B7", 
                                  "#006DAE", "#0066A5", "#005F9C", "#005893", "#00518A", "#00437A", "#003C73", "#00366C")) +
  labs(x = "False Positive Rate", y = "True Positive Rate", fill = "Age" ) +
  theme(axis.title.x = element_text(size=15, vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=15, vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=15, vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=15, vjust=1,colour="black",family="Arial")) +
  theme(axis.line = element_line(colour = "black", size = 1)) +
  theme(axis.ticks.y = element_line(colour = "black", size=1), axis.ticks.length = unit(.2, "cm"),
        axis.ticks.x = element_line(colour = "black", size=1))+
  geom_abline(color="black", linetype="dashed", size=1) +
  scale_y_continuous(breaks=scales::pretty_breaks(n=2)) +   scale_x_continuous(breaks=scales::pretty_breaks(n=3)) 
ROCAge


png("OutputROC/test.fitted.values_iter500_movie1TP_Rest1+2.png", width = 4, height = 2.5, units = 'in', res = 300)
ROCAge
dev.off()

png("OutputROC/test.fitted.values_iter500_movie2DM_Rest1_2.png", width = 4.5, height = 2.5, units = 'in', res = 300)
ROCAge
dev.off()





# -------------------------------------------
# -- Load data from folder with AUC values --
# -------------------------------------------
# -- Functions
std.error <- function(x, na.rm = T) {
  sqrt(var(x, na.rm = na.rm)/length(x[complete.cases(x)]))
}

#setwd("/Users/ss2569/Desktop/bold7_movie2DM_concatenatedRest/AUC")
#setwd("/Users/ss2569/Desktop/bold6_movie1TP/AUC")
setwd("/Users/ss2569/Desktop/bold7_movie2DM/AUC")


file_list <- list.files(getwd(), pattern="bold7_AUC")
length(file_list)

# -- row bind individual ACC files
for (file in file_list){
  
  # if the merged dataset doesn't exist, create it
  if (!exists("AUC_dataset")){
    AUC_dataset <- read.csv(file, header=TRUE)
    AUC_dataset <- AUC_dataset
  }
  
  # if the merged dataset does exist, append to it
  else {
    temp_dataset <-read.csv(file, header=TRUE)
    AUC_dataset<-rbind(AUC_dataset, temp_dataset)
    rm(temp_dataset)
  }
  
}

write.csv(AUC_dataset, file="AUC_dataset.csv",row.names=FALSE)


# -- Load data if needed 
AUC_data <- read.csv("AUC_dataset.csv", header=TRUE)
head(AUC_data)


# Calculate means and SD for train and test
library(plyr)
# auc_agg = ddply(AUC_data, .(prediction, frames, dataset), function(x){
#   c(mean=mean(x$auc), se = std.error(x$auc))
# })

auc_agg = ddply(AUC_data, .(prediction, frames, dataset), function(x){
  c(mean=mean(x$auc), sd = sd(x$auc))
})
head(auc_agg)
write.csv(auc_agg, file="AUC_dataset_means.csv",row.names=FALSE)


# ---- Plot for train data
auc_train <- auc_agg[ which(auc_agg$dataset=='train'),]
str(auc_train)
auc_train$frames = as.numeric(as.character(auc_train$frames))

auc_train$lower = auc_train$mean + auc_train$sd
auc_train$upper = auc_train$mean - auc_train$sd

pd <- position_dodge(width = 0.2) # move them .2 to the left and right

gbase  = ggplot(auc_train, aes(y=mean, colour=prediction)) + 
  geom_errorbar(aes(ymin=lower, ymax=upper), width=.3, position=pd) +
  geom_point(position=pd) + theme_classic() +
  labs(x = "AUC", y = "", fill = "" ) +
  theme(axis.title.x = element_text(size=18, face="bold", vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=18, face="bold", vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=18, face="bold", vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=18, face="bold", vjust=1,colour="black",family="Arial")) +
  scale_y_continuous(limits = c(0.5,1))
gline = gbase + geom_line(position=pd)  + aes(x=frames)
#print(gline + aes(x=Frames))
gline

png("auc_train__bold6vsRest1_trainData__term2_80perc_all_CV--1.9e-07-LOOCV-84_test_fittedValues.png", width = 6, height = 4, units = 'in', res = 800)
gline
dev.off()


# ---- Plot for test data
auc_test <- auc_agg[ which(auc_agg$dataset=='test'),]
str(auc_test)
auc_test$Frames = as.numeric(as.character(auc_test$frames))

auc_test$lower = auc_test$mean + auc_test$sd
auc_test$upper = auc_test$mean - auc_test$sd

pd <- position_dodge(width = 0.2) # move them .2 to the left and right

gbase  = ggplot(auc_test, aes(y=mean, colour=prediction)) + 
  geom_errorbar(aes(ymin=lower, ymax=upper), width=.3, position=pd) +
  geom_point(position=pd) + theme_classic() +
  labs(x = "AUC", y = "", fill = "" ) +
  theme(axis.title.x = element_text(size=18, face="bold", vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=18, face="bold", vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=18, face="bold", vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=18, face="bold", vjust=1,colour="black",family="Arial")) +
  scale_y_continuous(limits = c(0.45,1))
gline = gbase + geom_line(position=pd)  + aes(x=frames)
#print(gline + aes(x=Frames))
gline

png("auc_test__bold6vsRest1_testData__term2_80perc_all_CV--1.9e-07-LOOCV-84_test_fittedValues.png", width = 6, height = 4, units = 'in', res = 800)
gline
dev.off()


