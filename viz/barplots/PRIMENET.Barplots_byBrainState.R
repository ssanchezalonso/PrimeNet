# -- Packages
library(tidyr)
library(plyr)

# -- Functions
std.error <- function(x) sd(x)/sqrt(length(x))
data_summary <- function(data, varname, groupnames){
  require(plyr)
  summary_func <- function(x, col){
    c(mean = mean(x[[col]], na.rm=TRUE),
      std.error = std.error(x[[col]]))
  }
  data_sum<-ddply(data, groupnames, .fun=summary_func,
                  varname)
  data_sum <- rename(data_sum, c("mean" = varname))
  return(data_sum)
}


# -- Load files
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis_review1/FD_DVARS_analysis/FD020")
dataset <- read.csv("FD020_percentFrames.csv", header=TRUE)
head(dataset)
colnames(dataset)


new_df <- data.frame(dataset$rest1, dataset$movie1_TP); head(new_df)
# -- run t-test on %Frames
frames.test = t.test(new_df$dataset.movie1_TP, new_df$dataset.rest1)
frames.test

# Welch Two Sample t-test
# 
# data:  new_df$dataset.movie1_TP and new_df$dataset.rest1
# t = -1.5288, df = 246.38, p-value = 0.1276
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -7.5987053  0.9574244
# sample estimates:
#   mean of x mean of y 
# 74.98730  78.30794 

# -- Prepare data for plot
data_long <- gather(new_df, condition, frames, dataset.rest1:dataset.movie1_TP, factor_key=TRUE)

levels(data_long$condition)
levels(data_long$condition) <- c("Rest", "Movie")
sapply(data_long, class)

# -- summary
new_df2 <- data_summary(data_long, varname="frames", groupnames=c("condition")); new_df2
# condition   frames std.error
# 1     rest1 94.08408 0.7307838
# 2  movie1TP 92.04841 0.8272301

# condition   frames std.error
# 1      Rest 78.30794  1.439709
# 2     Movie 74.98730  1.626296

sapply(new_df2, class)

# -- create plot
library(ggplot2)
p <- ggplot(new_df2, aes(x=condition, y=frames, fill=condition)) + 
  geom_bar(stat="identity", position=position_dodge()) + scale_fill_manual(values = c("black", "grey")) + #scale_fill_brewer(palette = "Dark2") + # +
  geom_errorbar(aes(ymin=frames-std.error, ymax=frames+std.error), width=.2, size=0.5,
  position=position_dodge(.9)) + scale_y_continuous(limits = c(0,100),  breaks=scales::pretty_breaks(n=2)) + theme_minimal()    +
 # theme(axis.title.x = element_text(size=35, face="bold", vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=25, vjust=1,colour="black", family="Arial")) +
 # theme(axis.title.y = element_text(size=35, face="bold", vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=25, vjust=1,colour="black",family="Arial")) 

p 

png("frames_by_condition_FD020.png", width = 5, height = 2, units = 'in', res = 800)
p
dev.off()



  

  

#---------------------------------------------------------------
#---- BARPLOTS with Mean Predictive Accuracy Across Models -----
#---------------------------------------------------------------
# Models: movie1TP vs Rest1, movie1TP vs Rest1+2, movie2DM vs Rest1, movie2DM vs Rest1+2
# -- Load files
setwd("/Users/ss2569/Desktop/modelsComparison")
dataset1 <- read.csv("bold6_ACC_250F_testData.csv", header=TRUE)
dataset2 <- read.csv("bold6_Rest1+2_ACC_250F_testData.csv", header=TRUE)
dataset3 <- read.csv("bold7_ACC_750F_testData.csv", header=TRUE)
dataset4 <- read.csv("bold7_Rest1+2_ACC_750F_testData.csv", header=TRUE)

head(dataset)
colnames(dataset)


new_df <- data.frame(dataset$rest1, dataset$movie1_TP); head(new_df)
# -- run t-test on %Frames
frames.test = t.test(new_df$dataset.movie1_TP, new_df$dataset.rest1)
frames.test

# Welch Two Sample t-test
# 
# data:  new_df$dataset.movie1_TP and new_df$dataset.rest1
# t = -1.5288, df = 246.38, p-value = 0.1276
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#   -7.5987053  0.9574244
# sample estimates:
#   mean of x mean of y 
# 74.98730  78.30794 

# -- Prepare data for plot
data_long <- gather(new_df, condition, frames, dataset.rest1:dataset.movie1_TP, factor_key=TRUE)

levels(data_long$condition)
levels(data_long$condition) <- c("Rest", "Movie")
sapply(data_long, class)

# -- summary
new_df2 <- data_summary(data_long, varname="frames", groupnames=c("condition")); new_df2
# condition   frames std.error
# 1     rest1 94.08408 0.7307838
# 2  movie1TP 92.04841 0.8272301

# condition   frames std.error
# 1      Rest 78.30794  1.439709
# 2     Movie 74.98730  1.626296

sapply(new_df2, class)

# -- create plot
library(ggplot2)
p <- ggplot(new_df2, aes(x=condition, y=frames, fill=condition)) + 
  geom_bar(stat="identity", position=position_dodge()) + scale_fill_manual(values = c("black", "grey")) + #scale_fill_brewer(palette = "Dark2") + # +
  geom_errorbar(aes(ymin=frames-std.error, ymax=frames+std.error), width=.2, size=0.5,
                position=position_dodge(.9)) + scale_y_continuous(limits = c(0,100),  breaks=scales::pretty_breaks(n=2)) + theme_minimal()    +
  # theme(axis.title.x = element_text(size=35, face="bold", vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=25, vjust=1,colour="black", family="Arial")) +
  # theme(axis.title.y = element_text(size=35, face="bold", vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=25, vjust=1,colour="black",family="Arial")) 

p 

png("frames_by_condition_FD020.png", width = 5, height = 2, units = 'in', res = 800)
p
dev.off()



