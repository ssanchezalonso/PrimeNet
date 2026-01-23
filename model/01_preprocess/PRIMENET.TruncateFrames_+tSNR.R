# -- This script subsets data from bold.use files into subsets by number of rames
# -- Then, for each subset, it calculates the percentage of frames retained

# -- Packages
library(Hmisc)
library(dplyr)

# -- Load data
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis_review2/bolds6-7_use")
bold6_use_CBIC <- read.csv("CBIC_bold6.bstats.use.header.csv", header=TRUE)
bold6_use_RU <- read.csv("RU_bold6.bstats.use.header.csv", header=TRUE)
bold6_use = rbind(bold6_use_CBIC,bold6_use_RU)
head(bold6_use)
describe(bold6_use)

# Movie1 - TP
# ------------ Dataset with 25 frames -------------
# Subset by number of frames
bold6_25F <- subset(bold6_use, Frame <= 25, select=c(ID, UseFrames))
head(bold6_25F); tail(bold6_25F)
write.csv(bold6_25F, file="bold6_use_25F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold6_25F_temp <-bold6_25F %>% 
                group_by(ID) %>% 
                mutate(Percent = (sum(UseFrames)/25)*100)

# Reserve only unique rows ans save file
bold6_25F_mov <- bold6_25F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold6_25F_mov, file="bold6_25F_mov.csv",row.names=FALSE)



# ------------ Dataset with 50 frames -------------
bold6_50F <- subset(bold6_use, Frame <= 50, select=c(ID, UseFrames))
head(bold6_50F); tail(bold6_50F)
write.csv(bold6_50F, file="bold6_use_50F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold6_50F_temp <-bold6_50F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/50)*100)

# Reserve only unique rows ans save file
bold6_50F_mov <- bold6_50F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold6_50F_mov, file="bold6_50F_mov.csv",row.names=FALSE)


# ------------ Dataset with 75 frames -------------
bold6_75F <- subset(bold6_use, Frame <= 75, select=c(ID, UseFrames))
head(bold6_75F); tail(bold6_75F)
write.csv(bold6_75F, file="bold6_use_75F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold6_75F_temp <-bold6_75F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/75)*100)

# Reserve only unique rows ans save file
bold6_75F_mov <- bold6_75F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold6_75F_mov, file="bold6_75F_mov.csv",row.names=FALSE)


# ------------ Dataset with 100 frames -------------
bold6_100F <- subset(bold6_use, Frame <= 100, select=c(ID, UseFrames))
head(bold6_100F); tail(bold6_100F)
write.csv(bold6_100F, file="bold6_use_100F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold6_100F_temp <-bold6_100F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/100)*100)

# Reserve only unique rows ans save file
bold6_100F_mov <- bold6_100F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold6_100F_mov, file="bold6_100F_mov.csv",row.names=FALSE)


# ------------ Dataset with 125 frames -------------
bold6_125F <- subset(bold6_use, Frame <= 125, select=c(ID, UseFrames))
head(bold6_125F); tail(bold6_125F)
write.csv(bold6_125F, file="bold6_use_125F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold6_125F_temp <-bold6_125F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/125)*100)

# Reserve only unique rows ans save file
bold6_125F_mov <- bold6_125F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold6_125F_mov, file="bold6_125F_mov.csv",row.names=FALSE)



# ------------ Dataset with 150 frames -------------
bold6_150F <- subset(bold6_use, Frame <= 150, select=c(ID, UseFrames))
head(bold6_150F); tail(bold6_150F)
write.csv(bold6_150F, file="bold6_use_150F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold6_150F_temp <-bold6_150F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/150)*100)

# Reserve only unique rows ans save file
bold6_150F_mov <- bold6_150F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold6_150F_mov, file="bold6_150F_mov.csv",row.names=FALSE)


# ------------ Dataset with 175 frames -------------
bold6_175F <- subset(bold6_use, Frame <= 175, select=c(ID, UseFrames))
head(bold6_175F); tail(bold6_175F)
write.csv(bold6_175F, file="bold6_use_175F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold6_175F_temp <-bold6_175F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/175)*100)

# Reserve only unique rows ans save file
bold6_175F_mov <- bold6_175F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold6_175F_mov, file="bold6_175F_mov.csv",row.names=FALSE)



# ------------ Dataset with 200 frames -------------
bold6_200F <- subset(bold6_use, Frame <= 200, select=c(ID, UseFrames))
head(bold6_200F); tail(bold6_200F)
write.csv(bold6_200F, file="bold6_use_200F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold6_200F_temp <-bold6_200F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/200)*100)

# Reserve only unique rows ans save file
bold6_200F_mov <- bold6_200F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold6_200F_mov, file="bold6_200F_mov.csv",row.names=FALSE)


# ------------ Dataset with 225 frames -------------
bold6_225F <- subset(bold6_use, Frame <= 225, select=c(ID, UseFrames))
head(bold6_225F); tail(bold6_225F)
write.csv(bold6_225F, file="bold6_use_225F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold6_225F_temp <-bold6_225F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/225)*100)

# Reserve only unique rows ans save file
bold6_225F_mov <- bold6_225F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold6_225F_mov, file="bold6_225F_mov.csv",row.names=FALSE)


# ------------ Dataset with 250 frames -------------
bold6_250F <- subset(bold6_use, Frame <= 250, select=c(ID, UseFrames))
head(bold6_250F); tail(bold6_250F)
write.csv(bold6_250F, file="bold6_use_250F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold6_250F_temp <-bold6_250F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/250)*100)

# Reserve only unique rows ans save file
bold6_250F_mov <- bold6_250F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold6_250F_mov, file="bold6_250F_mov.csv",row.names=FALSE)





# Movie2 - DM

# -- Load data
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis_review2/bolds6-7_use")
bold7_use_CBIC <- read.csv("CBIC_bold7.bstats.use.header.csv", header=TRUE)
bold7_use_RU <- read.csv("RU_bold7.bstats.use.header.csv", header=TRUE)
bold7_use = rbind(bold7_use_CBIC,bold7_use_RU)
head(bold7_use)
describe(bold7_use)


# ------------ Dataset with 25 frames -------------
# Subset by number of frames
bold7_25F <- subset(bold7_use, Frame <= 25, select=c(ID, UseFrames))
head(bold7_25F); tail(bold7_25F)
write.csv(bold7_25F, file="bold7_use_25F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_25F_temp <-bold7_25F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/25)*100)

# Reserve only unique rows ans save file
bold7_25F_mov <- bold7_25F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_25F_mov, file="bold7_25F_mov.csv",row.names=FALSE)


# ------------ Dataset with 50 frames -------------
# Subset by number of frames
bold7_50F <- subset(bold7_use, Frame <= 50, select=c(ID, UseFrames))
head(bold7_50F); tail(bold7_50F)
write.csv(bold7_50F, file="bold7_use_50F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_50F_temp <-bold7_50F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/50)*100)

# Reserve only unique rows ans save file
bold7_50F_mov <- bold7_50F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_50F_mov, file="bold7_50F_mov.csv",row.names=FALSE)



# ------------ Dataset with 75 frames -------------
# Subset by number of frames
bold7_75F <- subset(bold7_use, Frame <= 75, select=c(ID, UseFrames))
head(bold7_75F); tail(bold7_75F)
write.csv(bold7_75F, file="bold7_use_75F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_75F_temp <-bold7_75F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/75)*100)

# Reserve only unique rows ans save file
bold7_75F_mov <- bold7_75F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_75F_mov, file="bold7_75F_mov.csv",row.names=FALSE)



# ------------ Dataset with 100 frames -------------
# Subset by number of frames
bold7_100F <- subset(bold7_use, Frame <= 100, select=c(ID, UseFrames))
head(bold7_100F); tail(bold7_100F)
write.csv(bold7_100F, file="bold7_use_100F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_100F_temp <-bold7_100F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/100)*100)

# Reserve only unique rows ans save file
bold7_100F_mov <- bold7_100F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_100F_mov, file="bold7_100F_mov.csv",row.names=FALSE)



# ------------ Dataset with 125 frames -------------
# Subset by number of frames
bold7_125F <- subset(bold7_use, Frame <= 125, select=c(ID, UseFrames))
head(bold7_125F); tail(bold7_125F)
write.csv(bold7_125F, file="bold7_use_125F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_125F_temp <-bold7_125F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/125)*100)

# Reserve only unique rows ans save file
bold7_125F_mov <- bold7_125F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_125F_mov, file="bold7_125F_mov.csv",row.names=FALSE)


# ------------ Dataset with 150 frames -------------
# Subset by number of frames
bold7_150F <- subset(bold7_use, Frame <= 150, select=c(ID, UseFrames))
head(bold7_150F); tail(bold7_150F)
write.csv(bold7_150F, file="bold7_use_150F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_150F_temp <-bold7_150F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/150)*100)

# Reserve only unique rows ans save file
bold7_150F_mov <- bold7_150F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_150F_mov, file="bold7_150F_mov.csv",row.names=FALSE)


# ------------ Dataset with 175 frames -------------
# Subset by number of frames
bold7_175F <- subset(bold7_use, Frame <= 175, select=c(ID, UseFrames))
head(bold7_175F); tail(bold7_175F)
write.csv(bold7_175F, file="bold7_use_175F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_175F_temp <-bold7_175F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/175)*100)

# Reserve only unique rows ans save file
bold7_175F_mov <- bold7_175F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_175F_mov, file="bold7_175F_mov.csv",row.names=FALSE)


# ------------ Dataset with 200 frames -------------
# Subset by number of frames
bold7_200F <- subset(bold7_use, Frame <= 200, select=c(ID, UseFrames))
head(bold7_200F); tail(bold7_200F)
write.csv(bold7_200F, file="bold7_use_200F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_200F_temp <-bold7_200F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/200)*100)

# Reserve only unique rows ans save file
bold7_200F_mov <- bold7_200F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_200F_mov, file="bold7_200F_mov.csv",row.names=FALSE)



# ------------ Dataset with 225 frames -------------
# Subset by number of frames
bold7_225F <- subset(bold7_use, Frame <= 225, select=c(ID, UseFrames))
head(bold7_225F); tail(bold7_225F)
write.csv(bold7_225F, file="bold7_use_225F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_225F_temp <-bold7_225F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/225)*100)

# Reserve only unique rows ans save file
bold7_225F_mov <- bold7_225F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_225F_mov, file="bold7_225F_mov.csv",row.names=FALSE)


# ------------ Dataset with 250 frames -------------
# Subset by number of frames
bold7_250F <- subset(bold7_use, Frame <= 250, select=c(ID, UseFrames))
head(bold7_250F); tail(bold7_250F)
write.csv(bold7_250F, file="bold7_use_250F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_250F_temp <-bold7_250F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/250)*100)

# Reserve only unique rows ans save file
bold7_250F_mov <- bold7_250F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_250F_mov, file="bold7_250F_mov.csv",row.names=FALSE)



# ------------ Dataset with 275 frames -------------
# Subset by number of frames
bold7_275F <- subset(bold7_use, Frame <= 275, select=c(ID, UseFrames))
head(bold7_275F); tail(bold7_275F)
write.csv(bold7_275F, file="bold7_use_275F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_275F_temp <-bold7_275F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/275)*100)

# Reserve only unique rows ans save file
bold7_275F_mov <- bold7_275F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_275F_mov, file="bold7_275F_mov.csv",row.names=FALSE)




# ------------ Dataset with 300 frames -------------
# Subset by number of frames
bold7_300F <- subset(bold7_use, Frame <= 300, select=c(ID, UseFrames))
head(bold7_300F); tail(bold7_300F)
write.csv(bold7_300F, file="bold7_use_300F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_300F_temp <-bold7_300F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/300)*100)

# Reserve only unique rows ans save file
bold7_300F_mov <- bold7_300F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_300F_mov, file="bold7_300F_mov.csv",row.names=FALSE)


# ------------ Dataset with 325 frames -------------
# Subset by number of frames
bold7_325F <- subset(bold7_use, Frame <= 325, select=c(ID, UseFrames))
head(bold7_325F); tail(bold7_325F)
write.csv(bold7_325F, file="bold7_use_325F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_325F_temp <-bold7_325F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/325)*100)

# Reserve only unique rows ans save file
bold7_325F_mov <- bold7_325F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_325F_mov, file="bold7_325F_mov.csv",row.names=FALSE)



# ------------ Dataset with 350 frames -------------
# Subset by number of frames
bold7_350F <- subset(bold7_use, Frame <= 350, select=c(ID, UseFrames))
head(bold7_350F); tail(bold7_350F)
write.csv(bold7_350F, file="bold7_use_350F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_350F_temp <-bold7_350F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/350)*100)

# Reserve only unique rows ans save file
bold7_350F_mov <- bold7_350F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_350F_mov, file="bold7_350F_mov.csv",row.names=FALSE)


# ------------ Dataset with 375 frames -------------
# Subset by number of frames
bold7_375F <- subset(bold7_use, Frame <= 375, select=c(ID, UseFrames))
head(bold7_375F); tail(bold7_375F)
write.csv(bold7_375F, file="bold7_use_375F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_375F_temp <-bold7_375F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/375)*100)

# Reserve only unique rows ans save file
bold7_375F_mov <- bold7_375F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_375F_mov, file="bold7_375F_mov.csv",row.names=FALSE)


# ------------ Dataset with 400 frames -------------
# Subset by number of frames
bold7_400F <- subset(bold7_use, Frame <= 400, select=c(ID, UseFrames))
head(bold7_400F); tail(bold7_400F)
write.csv(bold7_400F, file="bold7_use_400F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_400F_temp <-bold7_400F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/400)*100)

# Reserve only unique rows ans save file
bold7_400F_mov <- bold7_400F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_400F_mov, file="bold7_400F_mov.csv",row.names=FALSE)


# ------------ Dataset with 425 frames -------------
# Subset by number of frames
bold7_425F <- subset(bold7_use, Frame <= 425, select=c(ID, UseFrames))
head(bold7_425F); tail(bold7_425F)
write.csv(bold7_425F, file="bold7_use_425F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_425F_temp <-bold7_425F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/425)*100)

# Reserve only unique rows ans save file
bold7_425F_mov <- bold7_425F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_425F_mov, file="bold7_425F_mov.csv",row.names=FALSE)


# ------------ Dataset with 450 frames -------------
# Subset by number of frames
bold7_450F <- subset(bold7_use, Frame <= 450, select=c(ID, UseFrames))
head(bold7_450F); tail(bold7_450F)
write.csv(bold7_450F, file="bold7_use_450F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_450F_temp <-bold7_450F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/450)*100)

# Reserve only unique rows ans save file
bold7_450F_mov <- bold7_450F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_450F_mov, file="bold7_450F_mov.csv",row.names=FALSE)


# ------------ Dataset with 475 frames -------------
# Subset by number of frames
bold7_475F <- subset(bold7_use, Frame <= 475, select=c(ID, UseFrames))
head(bold7_475F); tail(bold7_475F)
write.csv(bold7_475F, file="bold7_use_475F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_475F_temp <-bold7_475F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/475)*100)

# Reserve only unique rows ans save file
bold7_475F_mov <- bold7_475F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_475F_mov, file="bold7_475F_mov.csv",row.names=FALSE)


# ------------ Dataset with 500 frames -------------
# Subset by number of frames
bold7_500F <- subset(bold7_use, Frame <= 500, select=c(ID, UseFrames))
head(bold7_500F); tail(bold7_500F)
write.csv(bold7_500F, file="bold7_use_500F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_500F_temp <-bold7_500F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/500)*100)

# Reserve only unique rows ans save file
bold7_500F_mov <- bold7_500F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_500F_mov, file="bold7_500F_mov.csv",row.names=FALSE)


# ------------ Dataset with 525 frames -------------
# Subset by number of frames
bold7_525F <- subset(bold7_use, Frame <= 525, select=c(ID, UseFrames))
head(bold7_525F); tail(bold7_525F)
write.csv(bold7_525F, file="bold7_use_525F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_525F_temp <-bold7_525F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/525)*100)

# Reserve only unique rows ans save file
bold7_525F_mov <- bold7_525F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_525F_mov, file="bold7_525F_mov.csv",row.names=FALSE)



# ------------ Dataset with 550 frames -------------
# Subset by number of frames
bold7_550F <- subset(bold7_use, Frame <= 550, select=c(ID, UseFrames))
head(bold7_550F); tail(bold7_550F)
write.csv(bold7_550F, file="bold7_use_550F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_550F_temp <-bold7_550F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/550)*100)

# Reserve only unique rows ans save file
bold7_550F_mov <- bold7_550F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_550F_mov, file="bold7_550F_mov.csv",row.names=FALSE)



# ------------ Dataset with 575 frames -------------
# Subset by number of frames
bold7_575F <- subset(bold7_use, Frame <= 575, select=c(ID, UseFrames))
head(bold7_575F); tail(bold7_575F)
write.csv(bold7_575F, file="bold7_use_575F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_575F_temp <-bold7_575F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/575)*100)

# Reserve only unique rows ans save file
bold7_575F_mov <- bold7_575F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_575F_mov, file="bold7_575F_mov.csv",row.names=FALSE)



# ------------ Dataset with 600 frames -------------
# Subset by number of frames
bold7_600F <- subset(bold7_use, Frame <= 600, select=c(ID, UseFrames))
head(bold7_600F); tail(bold7_600F)
write.csv(bold7_600F, file="bold7_use_600F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_600F_temp <-bold7_600F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/600)*100)

# Reserve only unique rows ans save file
bold7_600F_mov <- bold7_600F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_600F_mov, file="bold7_600F_mov.csv",row.names=FALSE)



# ------------ Dataset with 625 frames -------------
# Subset by number of frames
bold7_625F <- subset(bold7_use, Frame <= 625, select=c(ID, UseFrames))
head(bold7_625F); tail(bold7_625F)
write.csv(bold7_625F, file="bold7_use_625F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_625F_temp <-bold7_625F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/625)*100)

# Reserve only unique rows ans save file
bold7_625F_mov <- bold7_625F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_625F_mov, file="bold7_625F_mov.csv",row.names=FALSE)


# ------------ Dataset with 650 frames -------------
# Subset by number of frames
bold7_650F <- subset(bold7_use, Frame <= 650, select=c(ID, UseFrames))
head(bold7_650F); tail(bold7_650F)
write.csv(bold7_650F, file="bold7_use_650F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_650F_temp <-bold7_650F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/650)*100)

# Reserve only unique rows ans save file
bold7_650F_mov <- bold7_650F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_650F_mov, file="bold7_650F_mov.csv",row.names=FALSE)



# ------------ Dataset with 675 frames -------------
# Subset by number of frames
bold7_675F <- subset(bold7_use, Frame <= 675, select=c(ID, UseFrames))
head(bold7_675F); tail(bold7_675F)
write.csv(bold7_675F, file="bold7_use_675F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_675F_temp <-bold7_675F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/675)*100)

# Reserve only unique rows ans save file
bold7_675F_mov <- bold7_675F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_675F_mov, file="bold7_675F_mov.csv",row.names=FALSE)


# ------------ Dataset with 700 frames -------------
# Subset by number of frames
bold7_700F <- subset(bold7_use, Frame <= 700, select=c(ID, UseFrames))
head(bold7_700F); tail(bold7_700F)
write.csv(bold7_700F, file="bold7_use_700F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_700F_temp <-bold7_700F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/700)*100)

# Reserve only unique rows ans save file
bold7_700F_mov <- bold7_700F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_700F_mov, file="bold7_700F_mov.csv",row.names=FALSE)


# ------------ Dataset with 725 frames -------------
# Subset by number of frames
bold7_725F <- subset(bold7_use, Frame <= 725, select=c(ID, UseFrames))
head(bold7_725F); tail(bold7_725F)
write.csv(bold7_725F, file="bold7_use_725F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_725F_temp <-bold7_725F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/725)*100)

# Reserve only unique rows ans save file
bold7_725F_mov <- bold7_725F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_725F_mov, file="bold7_725F_mov.csv",row.names=FALSE)



# ------------ Dataset with 750 frames -------------
# Subset by number of frames
bold7_750F <- subset(bold7_use, Frame <= 750, select=c(ID, UseFrames))
head(bold7_750F); tail(bold7_750F)
write.csv(bold7_750F, file="bold7_use_750F.csv",row.names=FALSE)

# Calculate percentage frames retained
bold7_750F_temp <-bold7_750F %>% 
  group_by(ID) %>% 
  mutate(Percent = (sum(UseFrames)/750)*100)

# Reserve only unique rows ans save file
bold7_750F_mov <- bold7_750F_temp %>% distinct(ID, Percent, .keep_all = TRUE)
write.csv(bold7_750F_mov, file="bold7_750F_mov.csv",row.names=FALSE)

