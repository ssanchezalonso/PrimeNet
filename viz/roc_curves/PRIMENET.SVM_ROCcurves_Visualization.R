#---------------------------------------------------------------
#--------------- Load necessary datasets -----------------------
#---------------------------------------------------------------  
library(pROC) # install with install.packages("pROC")
library(rattle)
library(ggplot2)  
library(extrafont)
library(ROCR)

----------------------------------------------------------------
#----------------- ROC Curve with Five p-values ----------------
#---------------------------------------------------------------  
# NOT USED IN CURRENT NEUROIMAGE VERSION, THERE ONLY 5 CURVES, ONE PER P-VALUE
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/July_analyses/July_PRIMENET_iterations/Results")
fittedValues.05 <- read.csv("term2_N125_80perc_all_CV--0.05-LOOCV-157__train_fittedValues.csv", header=TRUE)
fittedValues.01 <- read.csv("term2_N125_80perc_all_CV--0.01-LOOCV-157__train_fittedValues.csv", header=TRUE)
fittedValues.001 <- read.csv("term2_N125_80perc_all_CV--0.001-LOOCV-157__train_fittedValues.csv", header=TRUE)
fittedValues.0001 <- read.csv("term2_N125_80perc_all_CV--1e-04-LOOCV-157__train_fittedValues.csv", header=TRUE)
fittedValues.00001 <- read.csv("term2_N125_80perc_all_CV--1e-05-LOOCV-157__train_fittedValues.csv", header=TRUE)
testLabels <- read.csv("test_labels.csv", header=FALSE)

fittedValues.05   <- as.numeric(fittedValues.05$x)
fittedValues.01   <- as.numeric(fittedValues.01$x)
fittedValues.001   <- as.numeric(fittedValues.001$x)
fittedValues.0001   <- as.numeric(fittedValues.0001$x)
fittedValues.00001   <- as.numeric(fittedValues.00001$x)

testLabels <- as.numeric(testLabels$V1)


par(pty = "s") ## pty sets the aspect ratio of the plot region. Two options:
##                "s" - creates a square plotting region
##                "m" - (the default) creates a maximal plotting region
#roc(testLabels, fittedValues.01, plot=TRUE, legacy.axes=TRUE, xlab="False Positive Rate", ylab="True Positive Rate", col="#377eb8", lwd=4, print.auc=TRUE)

# Ploting multiple ROC curves
add_legend <- function(...) {
  opar <- par(fig=c(0, 1, 0, 1), oma=c(0, 0, 0, 0), 
              mar=c(0, 0, 0, 0), new=TRUE)
  on.exit(par(opar))
  plot(0,0, type='n', bty='n', xaxt='n', yaxt='n')
  legend(...)
}
pdf('rplot.pdf')
roc(testLabels, fittedValues.05, plot=TRUE, legacy.axes=TRUE, percent=FALSE, xlab="False Positive Rate", ylab="True Postive Rate", col="#377eb8", print.auc.y=6, print.auc.x=30, lwd=4, print.auc=TRUE)
plot.roc(testLabels, fittedValues.01, percent=FALSE, col="#006600", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=12, print.auc.x=30)
plot.roc(testLabels, fittedValues.001, percent=FALSE, col="#FF3633", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=17, print.auc.x=30)
plot.roc(testLabels, fittedValues.0001, percent=FALSE, col="black", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=22, print.auc.x=30)
plot.roc(testLabels, fittedValues.00001, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
#legend("topright", inset=c(-6.5,3), legend=c("p=.01", "p=.001", p='p=.05'), col=c("#377eb8","#FF3633", "#006600"), lwd=2)
#add_legend("top", legend=c("p=.05", "p=.01", "p=.001", "p=.0001", "p=.00001"), pch=20, col=c("#377eb8", "#FF3633", "#006600","black", "deeppink3"),
#           horiz=TRUE, bty='n', cex=0.8) # "bottomright", "bottom", "bottomleft", "left", "topleft", "top", "topright", "right" and "center"
dev.off()
par(pty = "m")


####--------------- Term 8: Interaction Age * Task ---------
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results")
fittedValues.05 <- read.csv("term8_N125_80perc_all_CV--0.05-LOOCV-157__train_fittedValues.csv", header=TRUE)
fittedValues.01 <- read.csv("term8_N125_80perc_all_CV--0.01-LOOCV-157__train_fittedValues.csv", header=TRUE)
fittedValues.001 <- read.csv("term8_N125_80perc_all_CV--0.001-LOOCV-157__train_fittedValues.csv", header=TRUE)
fittedValues.0001 <- read.csv("term8_N125_80perc_all_CV--1e-04-LOOCV-157__train_fittedValues.csv", header=TRUE)
fittedValues.00001 <- read.csv("term8_N125_80perc_all_CV--1e-05-LOOCV-157__train_fittedValues.csv", header=TRUE)
testLabels <- read.csv("test_labels.csv", header=FALSE)

fittedValues.05   <- as.numeric(fittedValues.05$x)
fittedValues.01   <- as.numeric(fittedValues.01$x)
fittedValues.001   <- as.numeric(fittedValues.001$x)
fittedValues.0001   <- as.numeric(fittedValues.0001$x)
fittedValues.00001   <- as.numeric(fittedValues.00001$x)

testLabels <- as.numeric(testLabels$V1)

par(pty = "s") ## pty sets the aspect ratio of the plot region. Two options:
##                "s" - creates a square plotting region
##                "m" - (the default) creates a maximal plotting region
#roc(testLabels, fittedValues.01, plot=TRUE, legacy.axes=TRUE, xlab="False Positive Rate", ylab="True Positive Rate", col="#377eb8", lwd=4, print.auc=TRUE)

# Ploting multiple ROC curves
add_legend <- function(...) {
  opar <- par(fig=c(0, 1, 0, 1), oma=c(0, 0, 0, 0), 
              mar=c(0, 0, 0, 0), new=TRUE)
  on.exit(par(opar))
  plot(0,0, type='n', bty='n', xaxt='n', yaxt='n')
  legend(...)
}
pdf('rplot_term8.pdf')
roc(testLabels, fittedValues.05, plot=TRUE, legacy.axes=TRUE, percent=FALSE, xlab="False Positive Rate", ylab="True Postive Rate", col="#377eb8", print.auc.y=6, print.auc.x=30, lwd=2, print.auc=TRUE)
plot.roc(testLabels, fittedValues.01, percent=FALSE, col="#006600", lwd=2, print.auc=TRUE, add=TRUE, print.auc.y=12, print.auc.x=30)
plot.roc(testLabels, fittedValues.001, percent=FALSE, col="#FF3633", lwd=2, print.auc=TRUE, add=TRUE, print.auc.y=17, print.auc.x=30)
plot.roc(testLabels, fittedValues.0001, percent=FALSE, col="black", lwd=2, print.auc=TRUE, add=TRUE, print.auc.y=22, print.auc.x=30)
plot.roc(testLabels, fittedValues.00001, percent=FALSE, col="deeppink3", lwd=2, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
#legend("topright", inset=c(-6.5,3), legend=c("p=.01", "p=.001", p='p=.05'), col=c("#377eb8","#FF3633", "#006600"), lwd=2)
add_legend("top", legend=c("p=.05", "p=.01", "p=.001", "p=.0001", "p=.00001"), pch=20, col=c("#377eb8", "#FF3633", "#006600","black", "deeppink3"),
           horiz=TRUE, bty='n', cex=0.8) # "bottomright", "bottom", "bottomleft", "left", "topleft", "top", "topright", "right" and "center"
dev.off()
par(pty = "m")

---------------------------------------------------------------
#--------------- Multiple ROC Curves with ggplot---------------
#--------------------------------------------------------------- 
# script used for P-VALUE SWEEP visualization

library(plotROC)
library(ggplot2)

#--------------- Load Fitted Values --------------
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1iter/full_fmat_untresholded___N125_80perc_all/pvalueSweep_FINAL")
setwd("/Users/ss2569/Desktop/Desktop_folders/pvalueSweep_FD020")

# file_names = NULL
# file_names = list.files(getwd())
# file_names = file_names[grepl("train_fittedValues",file_names)]
# file_names = file_names[grepl("term2",file_names)]


file_names <- read.csv("file_names.csv", header=FALSE)
file_names
str(file_names)
file_names = as.character(file_names$V1)
 
 for (file in file_names){
   
   # if the merged dataset doesn't exist, create it
   if (!exists("fittedValues")){
     fittedValues <- read.csv(file, header=TRUE)
     fittedValues <- fittedValues[ -c(1) ]
   }
   
   # if the merged dataset does exist, append to it
   else {
     temp_dataset <-read.csv(file, header=TRUE)
     temp_dataset <- temp_dataset[ -c(1) ]
     fittedValues<-cbind(fittedValues, temp_dataset)
     rm(temp_dataset)
   }
   
 }

dim(fittedValues)
colnames(fittedValues) <- c("0.001-LOOCV", "0.0011-LOOCV", "0.0012-LOOCV", "0.0013-LOOCV", "0.0014-LOOCV", "0.0015-LOOCV", "0.0016-LOOCV", "0.0017-LOOCV", 
                            "0.0018-LOOCV", "0.0019-LOOCV", "0.002-LOOCV", "0.0021-LOOCV", "0.0022-LOOCV", "0.0023-LOOCV", "0.0024-LOOCV", "0.0025-LOOCV", 
                            "0.0026-LOOCV", "0.0027-LOOCV", "0.0028-LOOCV", "0.0029-LOOCV", "0.003-LOOCV", "0.0031-LOOCV", "0.0032-LOOCV", "0.0033-LOOCV", 
                            "0.0034-LOOCV", "0.0035-LOOCV", "0.0036-LOOCV", "0.0037-LOOCV", "0.0038-LOOCV", "0.0039-LOOCV", "0.004-LOOCV", "0.0041-LOOCV", 
                            "0.0042-LOOCV", "0.0043-LOOCV", "0.0044-LOOCV", "0.0045-LOOCV", "0.0046-LOOCV", "0.0047-LOOCV", "0.0048-LOOCV", "0.0049-LOOCV", 
                            "0.005-LOOCV", "0.0051-LOOCV", "0.0052-LOOCV", "0.0053-LOOCV", "0.0054-LOOCV", "0.0055-LOOCV", "0.0056-LOOCV", "0.0057-LOOCV", 
                            "0.0058-LOOCV", "0.0059-LOOCV", "0.006-LOOCV", "0.0061-LOOCV", "0.0062-LOOCV", "0.0063-LOOCV", "0.0064-LOOCV", "0.0065-LOOCV", 
                            "0.0066-LOOCV", "0.0067-LOOCV", "0.0068-LOOCV", "0.0069-LOOCV", "0.007-LOOCV", "0.0071-LOOCV", "0.0072-LOOCV", "0.0073-LOOCV", 
                            "0.0074-LOOCV", "0.0075-LOOCV", "0.0076-LOOCV", "0.0077-LOOCV", "0.0078-LOOCV", "0.0079-LOOCV", "0.008-LOOCV", "0.0081-LOOCV", 
                            "0.0082-LOOCV", "0.0083-LOOCV", "0.0084-LOOCV", "0.0085-LOOCV", "0.0086-LOOCV", "0.0087-LOOCV", "0.0088-LOOCV", "0.0089-LOOCV", 
                            "0.009-LOOCV", "0.0091-LOOCV", "0.0092-LOOCV", "0.0093-LOOCV", "0.0094-LOOCV", "0.0095-LOOCV", "0.0096-LOOCV", "0.0097-LOOCV", 
                            "0.0098-LOOCV", "0.0099-LOOCV", "0.01-LOOCV", "0.0101-LOOCV", "0.0102-LOOCV", "0.0103-LOOCV", "0.0104-LOOCV", "0.0105-LOOCV", 
                            "0.0106-LOOCV", "0.0107-LOOCV", "0.0108-LOOCV", "0.0109-LOOCV", "0.011-LOOCV", "0.0111-LOOCV", "0.0112-LOOCV", "0.0113-LOOCV", 
                            "0.0114-LOOCV", "0.0115-LOOCV", "0.0116-LOOCV", "0.0117-LOOCV", "0.0118-LOOCV", "0.0119-LOOCV", "0.012-LOOCV", "0.0121-LOOCV", 
                            "0.0122-LOOCV", "0.0123-LOOCV", "0.0124-LOOCV", "0.0125-LOOCV", "0.0126-LOOCV", "0.0127-LOOCV", "0.0128-LOOCV", "0.0129-LOOCV", 
                            "0.013-LOOCV", "0.0131-LOOCV", "0.0132-LOOCV", "0.0133-LOOCV", "0.0134-LOOCV", "0.0135-LOOCV", "0.0136-LOOCV", "0.0137-LOOCV", 
                            "0.0138-LOOCV", "0.0139-LOOCV", "0.014-LOOCV", "0.0141-LOOCV", "0.0142-LOOCV", "0.0143-LOOCV", "0.0144-LOOCV", "0.0145-LOOCV", 
                            "0.0146-LOOCV", "0.0147-LOOCV", "0.0148-LOOCV", "0.0149-LOOCV", "0.015-LOOCV", "0.0151-LOOCV", "0.0152-LOOCV", "0.0153-LOOCV", 
                            "0.0154-LOOCV", "0.0155-LOOCV", "0.0156-LOOCV", "0.0157-LOOCV", "0.0158-LOOCV", "0.0159-LOOCV", "0.016-LOOCV", "0.0161-LOOCV", 
                            "0.0162-LOOCV", "0.0163-LOOCV", "0.0164-LOOCV", "0.0165-LOOCV", "0.0166-LOOCV", "0.0167-LOOCV", "0.0168-LOOCV", "0.0169-LOOCV", 
                            "0.017-LOOCV", "0.0171-LOOCV", "0.0172-LOOCV", "0.0173-LOOCV", "0.0174-LOOCV", "0.0175-LOOCV", "0.0176-LOOCV", "0.0177-LOOCV", 
                            "0.0178-LOOCV", "0.0179-LOOCV", "0.018-LOOCV", "0.0181-LOOCV", "0.0182-LOOCV", "0.0183-LOOCV", "0.0184-LOOCV", "0.0185-LOOCV", 
                            "0.0186-LOOCV", "0.0187-LOOCV", "0.0188-LOOCV", "0.0189-LOOCV", "0.019-LOOCV", "0.0191-LOOCV", "0.0192-LOOCV", "0.0193-LOOCV", 
                            "0.0194-LOOCV", "0.0195-LOOCV", "0.0196-LOOCV", "0.0197-LOOCV", "0.0198-LOOCV", "0.0199-LOOCV", "0.02-LOOCV", "0.0201-LOOCV", 
                            "0.0202-LOOCV", "0.0203-LOOCV", "0.0204-LOOCV", "0.0205-LOOCV", "0.0206-LOOCV", "0.0207-LOOCV", "0.0208-LOOCV", "0.0209-LOOCV", 
                            "0.021-LOOCV", "0.0211-LOOCV", "0.0212-LOOCV", "0.0213-LOOCV", "0.0214-LOOCV", "0.0215-LOOCV", "0.0216-LOOCV", "0.0217-LOOCV", 
                            "0.0218-LOOCV", "0.0219-LOOCV", "0.022-LOOCV", "0.0221-LOOCV", "0.0222-LOOCV", "0.0223-LOOCV", "0.0224-LOOCV", "0.0225-LOOCV", 
                            "0.0226-LOOCV", "0.0227-LOOCV", "0.0228-LOOCV", "0.0229-LOOCV", "0.023-LOOCV", "0.0231-LOOCV", "0.0232-LOOCV", "0.0233-LOOCV", 
                            "0.0234-LOOCV", "0.0235-LOOCV", "0.0236-LOOCV", "0.0237-LOOCV", "0.0238-LOOCV", "0.0239-LOOCV", "0.024-LOOCV", "0.0241-LOOCV", 
                            "0.0242-LOOCV", "0.0243-LOOCV", "0.0244-LOOCV", "0.0245-LOOCV", "0.0246-LOOCV", "0.0247-LOOCV", "0.0248-LOOCV", "0.0249-LOOCV", 
                            "0.025-LOOCV", "0.0251-LOOCV", "0.0252-LOOCV", "0.0253-LOOCV", "0.0254-LOOCV", "0.0255-LOOCV", "0.0256-LOOCV", "0.0257-LOOCV", 
                            "0.0258-LOOCV", "0.0259-LOOCV", "0.026-LOOCV", "0.0261-LOOCV", "0.0262-LOOCV", "0.0263-LOOCV", "0.0264-LOOCV", "0.0265-LOOCV", 
                            "0.0266-LOOCV", "0.0267-LOOCV", "0.0268-LOOCV", "0.0269-LOOCV", "0.027-LOOCV", "0.0271-LOOCV", "0.0272-LOOCV", "0.0273-LOOCV", 
                            "0.0274-LOOCV", "0.0275-LOOCV", "0.0276-LOOCV", "0.0277-LOOCV", "0.0278-LOOCV", "0.0279-LOOCV", "0.028-LOOCV", "0.0281-LOOCV", 
                            "0.0282-LOOCV", "0.0283-LOOCV", "0.0284-LOOCV", "0.0285-LOOCV", "0.0286-LOOCV", "0.0287-LOOCV", "0.0288-LOOCV", "0.0289-LOOCV", 
                            "0.029-LOOCV", "0.0291-LOOCV", "0.0292-LOOCV", "0.0293-LOOCV", "0.0294-LOOCV", "0.0295-LOOCV", "0.0296-LOOCV", "0.0297-LOOCV", 
                            "0.0298-LOOCV", "0.0299-LOOCV", "0.03-LOOCV", "0.0301-LOOCV", "0.0302-LOOCV", "0.0303-LOOCV", "0.0304-LOOCV", "0.0305-LOOCV", 
                            "0.0306-LOOCV", "0.0307-LOOCV", "0.0308-LOOCV", "0.0309-LOOCV", "0.031-LOOCV", "0.0311-LOOCV", "0.0312-LOOCV", "0.0313-LOOCV", 
                            "0.0314-LOOCV", "0.0315-LOOCV", "0.0316-LOOCV", "0.0317-LOOCV", "0.0318-LOOCV", "0.0319-LOOCV", "0.032-LOOCV", "0.0321-LOOCV", 
                            "0.0322-LOOCV", "0.0323-LOOCV", "0.0324-LOOCV", "0.0325-LOOCV", "0.0326-LOOCV", "0.0327-LOOCV", "0.0328-LOOCV", "0.0329-LOOCV", 
                            "0.033-LOOCV", "0.0331-LOOCV", "0.0332-LOOCV", "0.0333-LOOCV", "0.0334-LOOCV", "0.0335-LOOCV", "0.0336-LOOCV", "0.0337-LOOCV", 
                            "0.0338-LOOCV", "0.0339-LOOCV", "0.034-LOOCV", "0.0341-LOOCV", "0.0342-LOOCV", "0.0343-LOOCV", "0.0344-LOOCV", "0.0345-LOOCV", 
                            "0.0346-LOOCV", "0.0347-LOOCV", "0.0348-LOOCV", "0.0349-LOOCV", "0.035-LOOCV", "0.0351-LOOCV", "0.0352-LOOCV", "0.0353-LOOCV", 
                            "0.0354-LOOCV", "0.0355-LOOCV", "0.0356-LOOCV", "0.0357-LOOCV", "0.0358-LOOCV", "0.0359-LOOCV", "0.036-LOOCV", "0.0361-LOOCV", 
                            "0.0362-LOOCV", "0.0363-LOOCV", "0.0364-LOOCV", "0.0365-LOOCV", "0.0366-LOOCV", "0.0367-LOOCV", "0.0368-LOOCV", "0.0369-LOOCV", 
                            "0.037-LOOCV", "0.0371-LOOCV", "0.0372-LOOCV", "0.0373-LOOCV", "0.0374-LOOCV", "0.0375-LOOCV", "0.0376-LOOCV", "0.0377-LOOCV", 
                            "0.0378-LOOCV", "0.0379-LOOCV", "0.038-LOOCV", "0.0381-LOOCV", "0.0382-LOOCV", "0.0383-LOOCV", "0.0384-LOOCV", "0.0385-LOOCV", 
                            "0.0386-LOOCV", "0.0387-LOOCV", "0.0388-LOOCV", "0.0389-LOOCV", "0.039-LOOCV", "0.0391-LOOCV", "0.0392-LOOCV", "0.0393-LOOCV", 
                            "0.0394-LOOCV", "0.0395-LOOCV", "0.0396-LOOCV", "0.0397-LOOCV", "0.0398-LOOCV", "0.0399-LOOCV", "0.04-LOOCV", "0.0401-LOOCV", 
                            "0.0402-LOOCV", "0.0403-LOOCV", "0.0404-LOOCV", "0.0405-LOOCV", "0.0406-LOOCV", "0.0407-LOOCV", "0.0408-LOOCV", "0.0409-LOOCV", 
                            "0.041-LOOCV", "0.0411-LOOCV", "0.0412-LOOCV", "0.0413-LOOCV", "0.0414-LOOCV", "0.0415-LOOCV", "0.0416-LOOCV", "0.0417-LOOCV", 
                            "0.0418-LOOCV", "0.0419-LOOCV", "0.042-LOOCV", "0.0421-LOOCV", "0.0422-LOOCV", "0.0423-LOOCV", "0.0424-LOOCV", "0.0425-LOOCV", 
                            "0.0426-LOOCV", "0.0427-LOOCV", "0.0428-LOOCV", "0.0429-LOOCV", "0.043-LOOCV", "0.0431-LOOCV", "0.0432-LOOCV", "0.0433-LOOCV", 
                            "0.0434-LOOCV", "0.0435-LOOCV", "0.0436-LOOCV", "0.0437-LOOCV", "0.0438-LOOCV", "0.0439-LOOCV", "0.044-LOOCV", "0.0441-LOOCV", 
                            "0.0442-LOOCV", "0.0443-LOOCV", "0.0444-LOOCV", "0.0445-LOOCV", "0.0446-LOOCV", "0.0447-LOOCV", "0.0448-LOOCV", "0.0449-LOOCV",
                            "0.045-LOOCV", "0.0451-LOOCV", "0.0452-LOOCV", "0.0453-LOOCV", "0.0454-LOOCV", "0.0455-LOOCV", "0.0456-LOOCV", "0.0457-LOOCV", 
                            "0.0458-LOOCV", "0.0459-LOOCV", "0.046-LOOCV", "0.0461-LOOCV", "0.0462-LOOCV", "0.0463-LOOCV", "0.0464-LOOCV", "0.0465-LOOCV", 
                            "0.0466-LOOCV", "0.0467-LOOCV", "0.0468-LOOCV", "0.0469-LOOCV", "0.047-LOOCV", "0.0471-LOOCV", "0.0472-LOOCV", "0.0473-LOOCV", 
                            "0.0474-LOOCV", "0.0475-LOOCV", "0.0476-LOOCV", "0.0477-LOOCV", "0.0478-LOOCV", "0.0479-LOOCV", "0.048-LOOCV", "0.0481-LOOCV", 
                            "0.0482-LOOCV", "0.0483-LOOCV", "0.0484-LOOCV", "0.0485-LOOCV", "0.0486-LOOCV", "0.0487-LOOCV", "0.0488-LOOCV", "0.0489-LOOCV", 
                            "0.049-LOOCV", "0.0491-LOOCV", "0.0492-LOOCV", "0.0493-LOOCV", "0.0494-LOOCV", "0.0495-LOOCV", "0.0496-LOOCV", "0.0497-LOOCV", 
                            "0.0498-LOOCV", "0.0499-LOOCV", "0.05-LOOCV", 
                            "05-LOOCVCV--1.01", "05-LOOCVCV--1.02", "05-LOOCVCV--1.03", "05-LOOCVCV--1.04", "05-LOOCVCV--1.05", "05-LOOCVCV--1.06", "05-LOOCVCV--1.07", "05-LOOCVCV--1.08", 
                            "05-LOOCVCV--1.09", "05-LOOCVCV--1.11", "05-LOOCVCV--1.12", "05-LOOCVCV--1.13", "05-LOOCVCV--1.14", "05-LOOCVCV--1.15", "05-LOOCVCV--1.16", "05-LOOCVCV--1.17", 
                            "05-LOOCVCV--1.18", "05-LOOCVCV--1.19", "05-LOOCVCV--1.1", "06-LOOCVCV--1.1", "05-LOOCVCV--1.21", "05-LOOCVCV--1.22", "05-LOOCVCV--1.23", "05-LOOCVCV--1.24", 
                            "05-LOOCVCV--1.25", "05-LOOCVCV--1.26", "05-LOOCVCV--1.27", "05-LOOCVCV--1.28", "05-LOOCVCV--1.29", "05-LOOCVCV--1.2", "06-LOOCVCV--1.2", "05-LOOCVCV--1.31", 
                            "05-LOOCVCV--1.32", "05-LOOCVCV--1.33", "05-LOOCVCV--1.34", "05-LOOCVCV--1.35", "05-LOOCVCV--1.36", "05-LOOCVCV--1.37", "05-LOOCVCV--1.38", "05-LOOCVCV--1.39", 
                            "05-LOOCVCV--1.3", "06-LOOCVCV--1.3", "05-LOOCVCV--1.41", "05-LOOCVCV--1.42", "05-LOOCVCV--1.43", "05-LOOCVCV--1.44", "05-LOOCVCV--1.45", "05-LOOCVCV--1.46", 
                            "05-LOOCVCV--1.47", "05-LOOCVCV--1.48", "05-LOOCVCV--1.49", "05-LOOCVCV--1.4", "06-LOOCVCV--1.4", "05-LOOCVCV--1.51", "05-LOOCVCV--1.52", "05-LOOCVCV--1.53",
                            "05-LOOCVCV--1.54", "05-LOOCVCV--1.55", "05-LOOCVCV--1.56", "05-LOOCVCV--1.57", "05-LOOCVCV--1.58", "05-LOOCVCV--1.59", "05-LOOCVCV--1.5", "06-LOOCVCV--1.5", 
                            "05-LOOCVCV--1.61", "05-LOOCVCV--1.62", "05-LOOCVCV--1.63", "05-LOOCVCV--1.64", "05-LOOCVCV--1.65", "05-LOOCVCV--1.66", "05-LOOCVCV--1.67", "05-LOOCVCV--1.68", 
                            "05-LOOCVCV--1.69", "05-LOOCVCV--1.6", "06-LOOCVCV--1.6", "05-LOOCVCV--1.71", "05-LOOCVCV--1.72", "05-LOOCVCV--1.73", "05-LOOCVCV--1.74", "05-LOOCVCV--1.75", 
                            "05-LOOCVCV--1.76", "05-LOOCVCV--1.77", "05-LOOCVCV--1.78", "05-LOOCVCV--1.79", "05-LOOCVCV--1.7", "06-LOOCVCV--1.7", "05-LOOCVCV--1.81", "05-LOOCVCV--1.82", "05-LOOCVCV--1.83",
                            "05-LOOCVCV--1.84", "05-LOOCVCV--1.85", "05-LOOCVCV--1.86", "05-LOOCVCV--1.87", "05-LOOCVCV--1.88", "05-LOOCVCV--1.89", "05-LOOCVCV--1.8", "06-LOOCVCV--1.8", "05-LOOCVCV--1.91",
                            "07-LOOCVCV--1.91", "05-LOOCVCV--1.92", "07-LOOCVCV--1.92", "05-LOOCVCV--1.93", "07-LOOCVCV--1.93", "05-LOOCVCV--1.94", "07-LOOCVCV--1.94", "05-LOOCVCV--1.95", "07-LOOCVCV--1.95",
                            "05-LOOCVCV--1.96", "07-LOOCVCV--1.96", "05-LOOCVCV--1.97", "07-LOOCVCV--1.97", "05-LOOCVCV--1.98", "07-LOOCVCV--1.98", "05-LOOCVCV--1.99", "07-LOOCVCV--1.99", "05-LOOCVCV--1.9",
                            "06-LOOCVCV--1.9", "07-LOOCVCV--1.9", "04-LOOCVCV--1", "05-LOOCVCV--1", "06-LOOCVCV--1", "05-LOOCVCV--2.01", "07-LOOCVCV--2.01", "05-LOOCVCV--2.02", "07-LOOCVCV--2.02", 
                            "05-LOOCVCV--2.03", "07-LOOCVCV--2.03", "05-LOOCVCV--2.04", "07-LOOCVCV--2.04", "05-LOOCVCV--2.05", "07-LOOCVCV--2.05", "05-LOOCVCV--2.06", "07-LOOCVCV--2.06", "05-LOOCVCV--2.07",
                            "07-LOOCVCV--2.07", "05-LOOCVCV--2.08", "07-LOOCVCV--2.08", "05-LOOCVCV--2.09", "07-LOOCVCV--2.09", "05-LOOCVCV--2.11", "07-LOOCVCV--2.11", "05-LOOCVCV--2.12", "07-LOOCVCV--2.12",
                            "05-LOOCVCV--2.13", "07-LOOCVCV--2.13", "05-LOOCVCV--2.14", "07-LOOCVCV--2.14", "05-LOOCVCV--2.15", "07-LOOCVCV--2.15", "05-LOOCVCV--2.16", "07-LOOCVCV--2.16", "05-LOOCVCV--2.17",
                            "07-LOOCVCV--2.17", "05-LOOCVCV--2.18", "07-LOOCVCV--2.18", "05-LOOCVCV--2.19", "07-LOOCVCV--2.19", "05-LOOCVCV--2.1", "06-LOOCVCV--2.1", "07-LOOCVCV--2.1", "05-LOOCVCV--2.21",
                            "07-LOOCVCV--2.21", "05-LOOCVCV--2.22", "07-LOOCVCV--2.22", "05-LOOCVCV--2.23", "07-LOOCVCV--2.23", "05-LOOCVCV--2.24", "07-LOOCVCV--2.24", "05-LOOCVCV--2.25", "07-LOOCVCV--2.25",
                            "05-LOOCVCV--2.26", "07-LOOCVCV--2.26", "05-LOOCVCV--2.27", "07-LOOCVCV--2.27", "05-LOOCVCV--2.28", "07-LOOCVCV--2.28", "05-LOOCVCV--2.29", "07-LOOCVCV--2.29", "05-LOOCVCV--2.2",
                            "06-LOOCVCV--2.2", "07-LOOCVCV--2.2", "05-LOOCVCV--2.31", "07-LOOCVCV--2.31", "05-LOOCVCV--2.32", "07-LOOCVCV--2.32", "05-LOOCVCV--2.33", "07-LOOCVCV--2.33", "05-LOOCVCV--2.34", 
                            "07-LOOCVCV--2.34", "05-LOOCVCV--2.35", "07-LOOCVCV--2.35", "05-LOOCVCV--2.36", "07-LOOCVCV--2.36", "05-LOOCVCV--2.37", "07-LOOCVCV--2.37", "05-LOOCVCV--2.38", "07-LOOCVCV--2.38",
                            "05-LOOCVCV--2.39", "07-LOOCVCV--2.39", "05-LOOCVCV--2.3", "06-LOOCVCV--2.3", "07-LOOCVCV--2.3", "05-LOOCVCV--2.41", "07-LOOCVCV--2.41", "05-LOOCVCV--2.42", "07-LOOCVCV--2.42",
                            "05-LOOCVCV--2.43", "07-LOOCVCV--2.43", "05-LOOCVCV--2.44", "07-LOOCVCV--2.44", "05-LOOCVCV--2.45", "07-LOOCVCV--2.45", "05-LOOCVCV--2.46", "07-LOOCVCV--2.46", "05-LOOCVCV--2.47",
                            "07-LOOCVCV--2.47", "05-LOOCVCV--2.48", "07-LOOCVCV--2.48", "05-LOOCVCV--2.49", "07-LOOCVCV--2.49", "05-LOOCVCV--2.4", "06-LOOCVCV--2.4", "07-LOOCVCV--2.4", "05-LOOCVCV--2.51",
                            "07-LOOCVCV--2.51", "05-LOOCVCV--2.52", "07-LOOCVCV--2.52", "05-LOOCVCV--2.53", "07-LOOCVCV--2.53", "05-LOOCVCV--2.54", "07-LOOCVCV--2.54", "05-LOOCVCV--2.55", "07-LOOCVCV--2.55",
                            "05-LOOCVCV--2.56", "07-LOOCVCV--2.56", "05-LOOCVCV--2.57", "07-LOOCVCV--2.57", "05-LOOCVCV--2.58", "07-LOOCVCV--2.58", "05-LOOCVCV--2.59", "07-LOOCVCV--2.59", "05-LOOCVCV--2.5",
                            "06-LOOCVCV--2.5", "07-LOOCVCV--2.5", "05-LOOCVCV--2.61", "07-LOOCVCV--2.61", "05-LOOCVCV--2.62", "07-LOOCVCV--2.62", "05-LOOCVCV--2.63", "07-LOOCVCV--2.63", "05-LOOCVCV--2.64",
                            "07-LOOCVCV--2.64", "05-LOOCVCV--2.65", "07-LOOCVCV--2.65", "05-LOOCVCV--2.66", "07-LOOCVCV--2.66", "05-LOOCVCV--2.67", "07-LOOCVCV--2.67", "05-LOOCVCV--2.68", "07-LOOCVCV--2.68",
                            "05-LOOCVCV--2.69", "07-LOOCVCV--2.69", "05-LOOCVCV--2.6", "06-LOOCVCV--2.6", "07-LOOCVCV--2.6", "05-LOOCVCV--2.71", "07-LOOCVCV--2.71", "05-LOOCVCV--2.72", "07-LOOCVCV--2.72",
                            "05-LOOCVCV--2.73", "07-LOOCVCV--2.73", "05-LOOCVCV--2.74", "07-LOOCVCV--2.74", "05-LOOCVCV--2.75", "07-LOOCVCV--2.75", "05-LOOCVCV--2.76", "07-LOOCVCV--2.76", "05-LOOCVCV--2.77",
                            "07-LOOCVCV--2.77", "05-LOOCVCV--2.78", "07-LOOCVCV--2.78", "05-LOOCVCV--2.79", "07-LOOCVCV--2.79", "05-LOOCVCV--2.7", "06-LOOCVCV--2.7", "07-LOOCVCV--2.7", "05-LOOCVCV--2.81",
                            "07-LOOCVCV--2.81", "05-LOOCVCV--2.82", "07-LOOCVCV--2.82", "05-LOOCVCV--2.83", "07-LOOCVCV--2.83", "05-LOOCVCV--2.84", "07-LOOCVCV--2.84", "05-LOOCVCV--2.85", "07-LOOCVCV--2.85",
                            "05-LOOCVCV--2.86", "07-LOOCVCV--2.86", "05-LOOCVCV--2.87", "07-LOOCVCV--2.87", "05-LOOCVCV--2.88", "07-LOOCVCV--2.88", "05-LOOCVCV--2.89", "07-LOOCVCV--2.89", "05-LOOCVCV--2.8",
                            "06-LOOCVCV--2.8", "07-LOOCVCV--2.8", "05-LOOCVCV--2.91", "07-LOOCVCV--2.91", "05-LOOCVCV--2.92", "07-LOOCVCV--2.92", "05-LOOCVCV--2.93", "07-LOOCVCV--2.93", "05-LOOCVCV--2.94",
                            "07-LOOCVCV--2.94", "05-LOOCVCV--2.95", "07-LOOCVCV--2.95", "05-LOOCVCV--2.96", "07-LOOCVCV--2.96", "05-LOOCVCV--2.97", "07-LOOCVCV--2.97", "05-LOOCVCV--2.98", "07-LOOCVCV--2.98",
                            "05-LOOCVCV--2.99", "07-LOOCVCV--2.99", "05-LOOCVCV--2.9", "06-LOOCVCV--2.9", "07-LOOCVCV--2.9", "04-LOOCVCV--2", "05-LOOCVCV--2", "06-LOOCVCV--2", "07-LOOCVCV--2", "05-LOOCVCV--3.01",
                            "05-LOOCVCV--3.02", "05-LOOCVCV--3.03", "05-LOOCVCV--3.04", "05-LOOCVCV--3.05", "05-LOOCVCV--3.06", "05-LOOCVCV--3.07", "05-LOOCVCV--3.08", "05-LOOCVCV--3.09", "05-LOOCVCV--3.11", 
                            "05-LOOCVCV--3.12", "05-LOOCVCV--3.13", "05-LOOCVCV--3.14", "05-LOOCVCV--3.15", "05-LOOCVCV--3.16", "05-LOOCVCV--3.17", "05-LOOCVCV--3.18", "05-LOOCVCV--3.19", "05-LOOCVCV--3.1",
                            "06-LOOCVCV--3.1", "05-LOOCVCV--3.21", "05-LOOCVCV--3.22", "05-LOOCVCV--3.23", "05-LOOCVCV--3.24", "05-LOOCVCV--3.25", "05-LOOCVCV--3.26", "05-LOOCVCV--3.27", "05-LOOCVCV--3.28",
                            "05-LOOCVCV--3.29", "05-LOOCVCV--3.2", "06-LOOCVCV--3.2", "05-LOOCVCV--3.31", "05-LOOCVCV--3.32", "05-LOOCVCV--3.33", "05-LOOCVCV--3.34", "05-LOOCVCV--3.35", "05-LOOCVCV--3.36",
                            "05-LOOCVCV--3.37", "05-LOOCVCV--3.38", "05-LOOCVCV--3.39", "05-LOOCVCV--3.3", "06-LOOCVCV--3.3", "05-LOOCVCV--3.41", "05-LOOCVCV--3.42", "05-LOOCVCV--3.43", "05-LOOCVCV--3.44", 
                            "05-LOOCVCV--3.45", "05-LOOCVCV--3.46", "05-LOOCVCV--3.47", "05-LOOCVCV--3.48", "05-LOOCVCV--3.49", "05-LOOCVCV--3.4", "06-LOOCVCV--3.4", "05-LOOCVCV--3.51", "05-LOOCVCV--3.52", 
                            "05-LOOCVCV--3.53", "05-LOOCVCV--3.54", "05-LOOCVCV--3.55", "05-LOOCVCV--3.56", "05-LOOCVCV--3.57", "05-LOOCVCV--3.58", "05-LOOCVCV--3.59", "05-LOOCVCV--3.5", "06-LOOCVCV--3.5", 
                            "05-LOOCVCV--3.61", "05-LOOCVCV--3.62", "05-LOOCVCV--3.63", "05-LOOCVCV--3.64", "05-LOOCVCV--3.65", "05-LOOCVCV--3.66", "05-LOOCVCV--3.67", "05-LOOCVCV--3.68", "05-LOOCVCV--3.69",
                            "05-LOOCVCV--3.6", "06-LOOCVCV--3.6", "05-LOOCVCV--3.71", "05-LOOCVCV--3.72", "05-LOOCVCV--3.73", "05-LOOCVCV--3.74", "05-LOOCVCV--3.75", "05-LOOCVCV--3.76", "05-LOOCVCV--3.77", 
                            "05-LOOCVCV--3.78", "05-LOOCVCV--3.79", "05-LOOCVCV--3.7", "06-LOOCVCV--3.7", "05-LOOCVCV--3.81", "05-LOOCVCV--3.82", "05-LOOCVCV--3.83", "05-LOOCVCV--3.84", "05-LOOCVCV--3.85", 
                            "05-LOOCVCV--3.86", "05-LOOCVCV--3.87", "05-LOOCVCV--3.88", "05-LOOCVCV--3.89", "05-LOOCVCV--3.8", "06-LOOCVCV--3.8", "05-LOOCVCV--3.91", "05-LOOCVCV--3.92", "05-LOOCVCV--3.93",
                            "05-LOOCVCV--3.94", "05-LOOCVCV--3.95", "05-LOOCVCV--3.96", "05-LOOCVCV--3.97", "05-LOOCVCV--3.98", "05-LOOCVCV--3.99", "05-LOOCVCV--3.9", "06-LOOCVCV--3.9", "04-LOOCVCV--3", 
                            "05-LOOCVCV--3", "06-LOOCVCV--3", "07-LOOCVCV--3", "05-LOOCVCV--4.01", "05-LOOCVCV--4.02", "05-LOOCVCV--4.03", "05-LOOCVCV--4.04", "05-LOOCVCV--4.05", "05-LOOCVCV--4.06", 
                            "05-LOOCVCV--4.07", "05-LOOCVCV--4.08", "05-LOOCVCV--4.09", "05-LOOCVCV--4.11", "05-LOOCVCV--4.12", "05-LOOCVCV--4.13", "05-LOOCVCV--4.14", "05-LOOCVCV--4.15", "05-LOOCVCV--4.16", 
                            "05-LOOCVCV--4.17", "05-LOOCVCV--4.18", "05-LOOCVCV--4.19", "05-LOOCVCV--4.1", "06-LOOCVCV--4.1", "05-LOOCVCV--4.21", "05-LOOCVCV--4.22", "05-LOOCVCV--4.23", "05-LOOCVCV--4.24",
                            "05-LOOCVCV--4.25", "05-LOOCVCV--4.26", "05-LOOCVCV--4.27", "05-LOOCVCV--4.28", "05-LOOCVCV--4.29", "05-LOOCVCV--4.2", "06-LOOCVCV--4.2", "05-LOOCVCV--4.31", "05-LOOCVCV--4.32",
                            "05-LOOCVCV--4.33", "05-LOOCVCV--4.34", "05-LOOCVCV--4.35", "05-LOOCVCV--4.36", "05-LOOCVCV--4.37", "05-LOOCVCV--4.38", "05-LOOCVCV--4.39", "05-LOOCVCV--4.3", "06-LOOCVCV--4.3", 
                            "05-LOOCVCV--4.41", "05-LOOCVCV--4.42", "05-LOOCVCV--4.43", "05-LOOCVCV--4.44", "05-LOOCVCV--4.45", "05-LOOCVCV--4.46", "05-LOOCVCV--4.47", "05-LOOCVCV--4.48", "05-LOOCVCV--4.49",
                            "05-LOOCVCV--4.4", "06-LOOCVCV--4.4", "05-LOOCVCV--4.51", "05-LOOCVCV--4.52", "05-LOOCVCV--4.53", "05-LOOCVCV--4.54", "05-LOOCVCV--4.55", "05-LOOCVCV--4.56", "05-LOOCVCV--4.57", 
                            "05-LOOCVCV--4.58", "05-LOOCVCV--4.59", "05-LOOCVCV--4.5", "06-LOOCVCV--4.5", "05-LOOCVCV--4.61", "05-LOOCVCV--4.62", "05-LOOCVCV--4.63", "05-LOOCVCV--4.64", "05-LOOCVCV--4.65", 
                            "05-LOOCVCV--4.66", "05-LOOCVCV--4.67", "05-LOOCVCV--4.68", "05-LOOCVCV--4.69", "05-LOOCVCV--4.6", "06-LOOCVCV--4.6", "05-LOOCVCV--4.71", "05-LOOCVCV--4.72", "05-LOOCVCV--4.73", 
                            "05-LOOCVCV--4.74", "05-LOOCVCV--4.75", "05-LOOCVCV--4.76", "05-LOOCVCV--4.77", "05-LOOCVCV--4.78", "05-LOOCVCV--4.79", "05-LOOCVCV--4.7", "06-LOOCVCV--4.7", "05-LOOCVCV--4.81", 
                            "05-LOOCVCV--4.82", "05-LOOCVCV--4.83", "05-LOOCVCV--4.84", "05-LOOCVCV--4.85", "05-LOOCVCV--4.86", "05-LOOCVCV--4.87", "05-LOOCVCV--4.88", "05-LOOCVCV--4.89", "05-LOOCVCV--4.8", 
                            "06-LOOCVCV--4.8", "05-LOOCVCV--4.91", "05-LOOCVCV--4.92", "05-LOOCVCV--4.93", "05-LOOCVCV--4.94", "05-LOOCVCV--4.95", "05-LOOCVCV--4.96", "05-LOOCVCV--4.97", "05-LOOCVCV--4.98", 
                            "05-LOOCVCV--4.99", "05-LOOCVCV--4.9", "06-LOOCVCV--4.9", "04-LOOCVCV--4", "05-LOOCVCV--4", "06-LOOCVCV--4", "07-LOOCVCV--4", "05-LOOCVCV--5.01", "05-LOOCVCV--5.02", "05-LOOCVCV--5.03", 
                            "05-LOOCVCV--5.04", "05-LOOCVCV--5.05", "05-LOOCVCV--5.06", "05-LOOCVCV--5.07", "05-LOOCVCV--5.08", "05-LOOCVCV--5.09", "05-LOOCVCV--5.11", "05-LOOCVCV--5.12", "05-LOOCVCV--5.13",
                            "05-LOOCVCV--5.14", "05-LOOCVCV--5.15", "05-LOOCVCV--5.16", "05-LOOCVCV--5.17", "05-LOOCVCV--5.18", "05-LOOCVCV--5.19", "05-LOOCVCV--5.1", "06-LOOCVCV--5.1", "05-LOOCVCV--5.21", 
                            "05-LOOCVCV--5.22", "05-LOOCVCV--5.23", "05-LOOCVCV--5.24", "05-LOOCVCV--5.25", "05-LOOCVCV--5.26", "05-LOOCVCV--5.27", "05-LOOCVCV--5.28", "05-LOOCVCV--5.29", "05-LOOCVCV--5.2", 
                            "06-LOOCVCV--5.2", "05-LOOCVCV--5.31", "05-LOOCVCV--5.32", "05-LOOCVCV--5.33", "05-LOOCVCV--5.34", "05-LOOCVCV--5.35", "05-LOOCVCV--5.36", "05-LOOCVCV--5.37", "05-LOOCVCV--5.38", 
                            "05-LOOCVCV--5.39", "05-LOOCVCV--5.3", "06-LOOCVCV--5.3", "05-LOOCVCV--5.41", "05-LOOCVCV--5.42", "05-LOOCVCV--5.43", "05-LOOCVCV--5.44", "05-LOOCVCV--5.45", "05-LOOCVCV--5.46", 
                            "05-LOOCVCV--5.47", "05-LOOCVCV--5.48", "05-LOOCVCV--5.49", "05-LOOCVCV--5.4", "06-LOOCVCV--5.4", "05-LOOCVCV--5.51", "05-LOOCVCV--5.52", "05-LOOCVCV--5.53", "05-LOOCVCV--5.54", 
                            "05-LOOCVCV--5.55", "05-LOOCVCV--5.56", "05-LOOCVCV--5.57", "05-LOOCVCV--5.58", "05-LOOCVCV--5.59", "05-LOOCVCV--5.5", "06-LOOCVCV--5.5", "05-LOOCVCV--5.61", "05-LOOCVCV--5.62", 
                            "05-LOOCVCV--5.63", "05-LOOCVCV--5.64", "05-LOOCVCV--5.65", "05-LOOCVCV--5.66", "05-LOOCVCV--5.67", "05-LOOCVCV--5.68", "05-LOOCVCV--5.69", "05-LOOCVCV--5.6", "06-LOOCVCV--5.6", 
                            "05-LOOCVCV--5.71", "05-LOOCVCV--5.72", "05-LOOCVCV--5.73", "05-LOOCVCV--5.74", "05-LOOCVCV--5.75", "05-LOOCVCV--5.76", "05-LOOCVCV--5.77", "05-LOOCVCV--5.78", "05-LOOCVCV--5.79", 
                            "05-LOOCVCV--5.7", "06-LOOCVCV--5.7", "05-LOOCVCV--5.81", "05-LOOCVCV--5.82", "05-LOOCVCV--5.83", "05-LOOCVCV--5.84", "05-LOOCVCV--5.85", "05-LOOCVCV--5.86", "05-LOOCVCV--5.87", 
                            "05-LOOCVCV--5.88", "05-LOOCVCV--5.89", "05-LOOCVCV--5.8", "06-LOOCVCV--5.8", "05-LOOCVCV--5.91", "05-LOOCVCV--5.92", "05-LOOCVCV--5.93", "05-LOOCVCV--5.94", "05-LOOCVCV--5.95", 
                            "05-LOOCVCV--5.96", "05-LOOCVCV--5.97", "05-LOOCVCV--5.98", "05-LOOCVCV--5.99", "05-LOOCVCV--5.9", "06-LOOCVCV--5.9", "04-LOOCVCV--5", "05-LOOCVCV--5", "06-LOOCVCV--5", "07-LOOCVCV--5",
                            "05-LOOCVCV--6.01", "05-LOOCVCV--6.02", "05-LOOCVCV--6.03", "05-LOOCVCV--6.04", "05-LOOCVCV--6.05", "05-LOOCVCV--6.06", "05-LOOCVCV--6.07", "05-LOOCVCV--6.08", "05-LOOCVCV--6.09", 
                            "05-LOOCVCV--6.11", "05-LOOCVCV--6.12", "05-LOOCVCV--6.13", "05-LOOCVCV--6.14", "05-LOOCVCV--6.15", "05-LOOCVCV--6.16", "05-LOOCVCV--6.17", "05-LOOCVCV--6.18", "05-LOOCVCV--6.19", 
                            "05-LOOCVCV--6.1", "06-LOOCVCV--6.1", "05-LOOCVCV--6.21", "05-LOOCVCV--6.22", "05-LOOCVCV--6.23", "05-LOOCVCV--6.24", "05-LOOCVCV--6.25", "05-LOOCVCV--6.26", "05-LOOCVCV--6.27", 
                            "05-LOOCVCV--6.28", "05-LOOCVCV--6.29", "05-LOOCVCV--6.2", "06-LOOCVCV--6.2", "05-LOOCVCV--6.31", "05-LOOCVCV--6.32", "05-LOOCVCV--6.33", "05-LOOCVCV--6.34", "05-LOOCVCV--6.35", 
                            "05-LOOCVCV--6.36", "05-LOOCVCV--6.37", "05-LOOCVCV--6.38", "05-LOOCVCV--6.39", "05-LOOCVCV--6.3", "06-LOOCVCV--6.3", "05-LOOCVCV--6.41", "05-LOOCVCV--6.42", "05-LOOCVCV--6.43", 
                            "05-LOOCVCV--6.44", "05-LOOCVCV--6.45", "05-LOOCVCV--6.46", "05-LOOCVCV--6.47", "05-LOOCVCV--6.48", "05-LOOCVCV--6.49", "05-LOOCVCV--6.4", "06-LOOCVCV--6.4", "05-LOOCVCV--6.51", 
                            "05-LOOCVCV--6.52", "05-LOOCVCV--6.53", "05-LOOCVCV--6.54", "05-LOOCVCV--6.55", "05-LOOCVCV--6.56", "05-LOOCVCV--6.57", "05-LOOCVCV--6.58", "05-LOOCVCV--6.59", "05-LOOCVCV--6.5", 
                            "06-LOOCVCV--6.5", "05-LOOCVCV--6.61", "05-LOOCVCV--6.62", "05-LOOCVCV--6.63", "05-LOOCVCV--6.64", "05-LOOCVCV--6.65", "05-LOOCVCV--6.66", "05-LOOCVCV--6.67", "05-LOOCVCV--6.68",
                            "05-LOOCVCV--6.69", "05-LOOCVCV--6.6", "06-LOOCVCV--6.6", "05-LOOCVCV--6.71", "05-LOOCVCV--6.72", "05-LOOCVCV--6.73", "05-LOOCVCV--6.74", "05-LOOCVCV--6.75", "05-LOOCVCV--6.76",
                            "05-LOOCVCV--6.77", "05-LOOCVCV--6.78", "05-LOOCVCV--6.79", "05-LOOCVCV--6.7", "06-LOOCVCV--6.7", "05-LOOCVCV--6.81", "05-LOOCVCV--6.82", "05-LOOCVCV--6.83", "05-LOOCVCV--6.84", 
                            "05-LOOCVCV--6.85", "05-LOOCVCV--6.86", "05-LOOCVCV--6.87", "05-LOOCVCV--6.88", "05-LOOCVCV--6.89", "05-LOOCVCV--6.8", "06-LOOCVCV--6.8", "05-LOOCVCV--6.91", "05-LOOCVCV--6.92", 
                            "05-LOOCVCV--6.93", "05-LOOCVCV--6.94", "05-LOOCVCV--6.95", "05-LOOCVCV--6.96", "05-LOOCVCV--6.97", "05-LOOCVCV--6.98", "05-LOOCVCV--6.99", "05-LOOCVCV--6.9", "06-LOOCVCV--6.9", 
                            "04-LOOCVCV--6", "05-LOOCVCV--6", "06-LOOCVCV--6", "07-LOOCVCV--6", "05-LOOCVCV--7.01", "05-LOOCVCV--7.02", "05-LOOCVCV--7.03", "05-LOOCVCV--7.04", "05-LOOCVCV--7.05", "05-LOOCVCV--7.06",
                            "05-LOOCVCV--7.07", "05-LOOCVCV--7.08", "05-LOOCVCV--7.09", "05-LOOCVCV--7.11", "05-LOOCVCV--7.12", "05-LOOCVCV--7.13", "05-LOOCVCV--7.14", "05-LOOCVCV--7.15", "05-LOOCVCV--7.16",
                            "05-LOOCVCV--7.17", "05-LOOCVCV--7.18", "05-LOOCVCV--7.19", "05-LOOCVCV--7.1", "06-LOOCVCV--7.1", "05-LOOCVCV--7.21", "05-LOOCVCV--7.22", "05-LOOCVCV--7.23", "05-LOOCVCV--7.24", 
                            "05-LOOCVCV--7.25", "05-LOOCVCV--7.26", "05-LOOCVCV--7.27", "05-LOOCVCV--7.28", "05-LOOCVCV--7.29", "05-LOOCVCV--7.2", "06-LOOCVCV--7.2", "05-LOOCVCV--7.31", "05-LOOCVCV--7.32", 
                            "05-LOOCVCV--7.33", "05-LOOCVCV--7.34", "05-LOOCVCV--7.35", "05-LOOCVCV--7.36", "05-LOOCVCV--7.37", "05-LOOCVCV--7.38", "05-LOOCVCV--7.39", "05-LOOCVCV--7.3", "06-LOOCVCV--7.3", 
                            "05-LOOCVCV--7.41", "05-LOOCVCV--7.42", "05-LOOCVCV--7.43", "05-LOOCVCV--7.44", "05-LOOCVCV--7.45", "05-LOOCVCV--7.46", "05-LOOCVCV--7.47", "05-LOOCVCV--7.48", "05-LOOCVCV--7.49", 
                            "05-LOOCVCV--7.4", "06-LOOCVCV--7.4", "05-LOOCVCV--7.51", "05-LOOCVCV--7.52", "05-LOOCVCV--7.53", "05-LOOCVCV--7.54", "05-LOOCVCV--7.55", "05-LOOCVCV--7.56", "05-LOOCVCV--7.57", 
                            "05-LOOCVCV--7.58", "05-LOOCVCV--7.59", "05-LOOCVCV--7.5", "06-LOOCVCV--7.5", "05-LOOCVCV--7.61", "05-LOOCVCV--7.62", "05-LOOCVCV--7.63", "05-LOOCVCV--7.64", "05-LOOCVCV--7.65", 
                            "05-LOOCVCV--7.66", "05-LOOCVCV--7.67", "05-LOOCVCV--7.68", "05-LOOCVCV--7.69", "05-LOOCVCV--7.6", "06-LOOCVCV--7.6", "05-LOOCVCV--7.71", "05-LOOCVCV--7.72", "05-LOOCVCV--7.73", 
                            "05-LOOCVCV--7.74", "05-LOOCVCV--7.75", "05-LOOCVCV--7.76", "05-LOOCVCV--7.77", "05-LOOCVCV--7.78", "05-LOOCVCV--7.79", "05-LOOCVCV--7.7", "06-LOOCVCV--7.7", "05-LOOCVCV--7.81", 
                            "05-LOOCVCV--7.82", "05-LOOCVCV--7.83", "05-LOOCVCV--7.84", "05-LOOCVCV--7.85", "05-LOOCVCV--7.86", "05-LOOCVCV--7.87", "05-LOOCVCV--7.88", "05-LOOCVCV--7.89", "05-LOOCVCV--7.8", 
                            "06-LOOCVCV--7.8", "05-LOOCVCV--7.91", "05-LOOCVCV--7.9", "06-LOOCVCV--7.9", "04-LOOCVCV--7", "05-LOOCVCV--7", "06-LOOCVCV--7", "07-LOOCVCV--7", "05-LOOCVCV--8.01", "05-LOOCVCV--8.02",
                            "05-LOOCVCV--8.03", "05-LOOCVCV--8.04", "05-LOOCVCV--8.05", "05-LOOCVCV--8.06", "05-LOOCVCV--8.07", "05-LOOCVCV--8.08", "05-LOOCVCV--8.09", "05-LOOCVCV--8.11", "05-LOOCVCV--8.12", 
                            "05-LOOCVCV--8.13", "05-LOOCVCV--8.14", "05-LOOCVCV--8.15", "05-LOOCVCV--8.16", "05-LOOCVCV--8.17", "05-LOOCVCV--8.18", "05-LOOCVCV--8.19", "05-LOOCVCV--8.1", "06-LOOCVCV--8.1",
                            "05-LOOCVCV--8.21", "05-LOOCVCV--8.22", "05-LOOCVCV--8.23", "05-LOOCVCV--8.24", "05-LOOCVCV--8.25", "05-LOOCVCV--8.26", "05-LOOCVCV--8.27", "05-LOOCVCV--8.28", "05-LOOCVCV--8.29", 
                            "05-LOOCVCV--8.2", "06-LOOCVCV--8.2", "05-LOOCVCV--8.31", "05-LOOCVCV--8.32", "05-LOOCVCV--8.33", "05-LOOCVCV--8.34", "05-LOOCVCV--8.35", "05-LOOCVCV--8.36", "05-LOOCVCV--8.37",
                            "05-LOOCVCV--8.38", "05-LOOCVCV--8.39", "05-LOOCVCV--8.3", "06-LOOCVCV--8.3", "05-LOOCVCV--8.41", "05-LOOCVCV--8.42", "05-LOOCVCV--8.43", "05-LOOCVCV--8.44", "05-LOOCVCV--8.45",
                            "05-LOOCVCV--8.46", "05-LOOCVCV--8.47", "05-LOOCVCV--8.48", "05-LOOCVCV--8.49", "05-LOOCVCV--8.4", "06-LOOCVCV--8.4", "05-LOOCVCV--8.51", "05-LOOCVCV--8.52", "05-LOOCVCV--8.53",
                            "05-LOOCVCV--8.54", "05-LOOCVCV--8.55", "05-LOOCVCV--8.56", "05-LOOCVCV--8.57", "05-LOOCVCV--8.58", "05-LOOCVCV--8.59", "05-LOOCVCV--8.5", "06-LOOCVCV--8.5", "05-LOOCVCV--8.61", 
                            "05-LOOCVCV--8.62", "05-LOOCVCV--8.63", "05-LOOCVCV--8.64", "05-LOOCVCV--8.65", "05-LOOCVCV--8.66", "05-LOOCVCV--8.67", "05-LOOCVCV--8.68", "05-LOOCVCV--8.69", "05-LOOCVCV--8.6", 
                            "06-LOOCVCV--8.6", "05-LOOCVCV--8.71", "05-LOOCVCV--8.72", "05-LOOCVCV--8.73", "05-LOOCVCV--8.74", "05-LOOCVCV--8.75", "05-LOOCVCV--8.76", "05-LOOCVCV--8.77", "05-LOOCVCV--8.78",
                            "05-LOOCVCV--8.79", "05-LOOCVCV--8.7", "06-LOOCVCV--8.7", "05-LOOCVCV--8.81", "05-LOOCVCV--8.82", "05-LOOCVCV--8.83", "05-LOOCVCV--8.84", "05-LOOCVCV--8.85", "05-LOOCVCV--8.86", 
                            "05-LOOCVCV--8.87", "05-LOOCVCV--8.88", "05-LOOCVCV--8.89", "05-LOOCVCV--8.8", "06-LOOCVCV--8.8", "05-LOOCVCV--8.91", "05-LOOCVCV--8.92", "05-LOOCVCV--8.93", "05-LOOCVCV--8.94", 
                            "05-LOOCVCV--8.95", "05-LOOCVCV--8.96", "05-LOOCVCV--8.97", "05-LOOCVCV--8.98", "05-LOOCVCV--8.99", "05-LOOCVCV--8.9", "06-LOOCVCV--8.9", "04-LOOCVCV--8", "06-LOOCVCV--8", "07-LOOCVCV--8",
                            "05-LOOCVCV--9.01", "05-LOOCVCV--9.02", "05-LOOCVCV--9.03", "05-LOOCVCV--9.04", "05-LOOCVCV--9.05", "05-LOOCVCV--9.06", "05-LOOCVCV--9.07", "05-LOOCVCV--9.08", "05-LOOCVCV--9.09",
                            "05-LOOCVCV--9.11", "05-LOOCVCV--9.12", "05-LOOCVCV--9.13", "05-LOOCVCV--9.14", "05-LOOCVCV--9.15", "05-LOOCVCV--9.16", "05-LOOCVCV--9.17", "05-LOOCVCV--9.18", "05-LOOCVCV--9.19", 
                            "05-LOOCVCV--9.1", "06-LOOCVCV--9.1", "05-LOOCVCV--9.21", "05-LOOCVCV--9.22", "05-LOOCVCV--9.23", "05-LOOCVCV--9.24", "05-LOOCVCV--9.25", "05-LOOCVCV--9.26", "05-LOOCVCV--9.27", 
                            "05-LOOCVCV--9.28", "05-LOOCVCV--9.29", "05-LOOCVCV--9.2", "06-LOOCVCV--9.2", "05-LOOCVCV--9.31", "05-LOOCVCV--9.32", "05-LOOCVCV--9.33", "05-LOOCVCV--9.34", "05-LOOCVCV--9.35",
                            "05-LOOCVCV--9.36", "05-LOOCVCV--9.37", "05-LOOCVCV--9.38", "05-LOOCVCV--9.39", "05-LOOCVCV--9.3", "06-LOOCVCV--9.3", "05-LOOCVCV--9.41", "05-LOOCVCV--9.42", "05-LOOCVCV--9.43", 
                            "05-LOOCVCV--9.44", "05-LOOCVCV--9.45", "05-LOOCVCV--9.46", "05-LOOCVCV--9.47", "05-LOOCVCV--9.48", "05-LOOCVCV--9.49", "05-LOOCVCV--9.4", "06-LOOCVCV--9.4", "05-LOOCVCV--9.51", 
                            "05-LOOCVCV--9.52", "05-LOOCVCV--9.53", "05-LOOCVCV--9.54", "05-LOOCVCV--9.55", "05-LOOCVCV--9.56", "05-LOOCVCV--9.57", "05-LOOCVCV--9.58", "05-LOOCVCV--9.59", "05-LOOCVCV--9.5", 
                            "06-LOOCVCV--9.5", "05-LOOCVCV--9.61", "05-LOOCVCV--9.62", "05-LOOCVCV--9.63", "05-LOOCVCV--9.64", "05-LOOCVCV--9.65", "05-LOOCVCV--9.66", "05-LOOCVCV--9.67", "05-LOOCVCV--9.68",
                            "05-LOOCVCV--9.69", "05-LOOCVCV--9.6", "06-LOOCVCV--9.6", "05-LOOCVCV--9.71", "05-LOOCVCV--9.72", "05-LOOCVCV--9.73", "05-LOOCVCV--9.74", "05-LOOCVCV--9.75", "05-LOOCVCV--9.76", 
                            "05-LOOCVCV--9.77", "05-LOOCVCV--9.78", "05-LOOCVCV--9.79", "05-LOOCVCV--9.7", "06-LOOCVCV--9.7", "05-LOOCVCV--9.81", "05-LOOCVCV--9.82", "05-LOOCVCV--9.83", "05-LOOCVCV--9.84",
                            "05-LOOCVCV--9.85", "05-LOOCVCV--9.86", "05-LOOCVCV--9.87", "05-LOOCVCV--9.88", "05-LOOCVCV--9.89", "05-LOOCVCV--9.8", "06-LOOCVCV--9.8", "05-LOOCVCV--9.91", "05-LOOCVCV--9.92", 
                            "05-LOOCVCV--9.93", "05-LOOCVCV--9.94", "05-LOOCVCV--9.95", "05-LOOCVCV--9.96", "05-LOOCVCV--9.97", "05-LOOCVCV--9.98", "05-LOOCVCV--9.99", "05-LOOCVCV--9.9", "06-LOOCVCV--9.9", 
                            "04-LOOCVCV--9", "05-LOOCVCV--9", "06-LOOCVCV--9", "07-LOOCVCV--9")

stackfitted = stack(fittedValues)
str(stackfitted)
head(stackfitted)

stackfitted$ind <- factor(stackfitted$ind, c("0.05-LOOCV", "0.0499-LOOCV", "0.0498-LOOCV", "0.0497-LOOCV", "0.0496-LOOCV", "0.0495-LOOCV", "0.0494-LOOCV", "0.0493-LOOCV", "0.0492-LOOCV", "0.0491-LOOCV", "0.049-LOOCV", 
            "0.0489-LOOCV", "0.0488-LOOCV", "0.0487-LOOCV", "0.0486-LOOCV", "0.0485-LOOCV", "0.0484-LOOCV", "0.0483-LOOCV", "0.0482-LOOCV", "0.0481-LOOCV", "0.048-LOOCV", "0.0479-LOOCV",
            "0.0478-LOOCV", "0.0477-LOOCV", "0.0476-LOOCV", "0.0475-LOOCV", "0.0474-LOOCV", "0.0473-LOOCV", "0.0472-LOOCV", "0.0471-LOOCV", "0.047-LOOCV","0.0469-LOOCV", "0.0468-LOOCV",
            "0.0467-LOOCV", "0.0466-LOOCV", "0.0465-LOOCV", "0.0464-LOOCV", "0.0463-LOOCV", "0.0462-LOOCV", "0.0461-LOOCV", "0.046-LOOCV", "0.0459-LOOCV", "0.0458-LOOCV", "0.0457-LOOCV",
            "0.0456-LOOCV", "0.0455-LOOCV", "0.0454-LOOCV", "0.0453-LOOCV", "0.0452-LOOCV", "0.0451-LOOCV", "0.045-LOOCV", "0.0449-LOOCV", "0.0448-LOOCV", "0.0447-LOOCV", "0.0446-LOOCV",
            "0.0445-LOOCV", "0.0444-LOOCV", "0.0443-LOOCV", "0.0442-LOOCV", "0.0441-LOOCV", "0.044-LOOCV", "0.0439-LOOCV", "0.0438-LOOCV", "0.0437-LOOCV", "0.0436-LOOCV", "0.0435-LOOCV",
            "0.0434-LOOCV", "0.0433-LOOCV", "0.0432-LOOCV", "0.0431-LOOCV", "0.043-LOOCV", "0.0429-LOOCV", "0.0428-LOOCV", "0.0427-LOOCV", "0.0426-LOOCV", "0.0425-LOOCV", "0.0424-LOOCV",
            "0.0423-LOOCV", "0.0422-LOOCV", "0.0421-LOOCV", "0.042-LOOCV", "0.0419-LOOCV", "0.0418-LOOCV", "0.0417-LOOCV", "0.0416-LOOCV", "0.0415-LOOCV", "0.0414-LOOCV", "0.0413-LOOCV",
            "0.0412-LOOCV", "0.0411-LOOCV", "0.041-LOOCV", "0.0409-LOOCV", "0.0408-LOOCV", "0.0407-LOOCV", "0.0406-LOOCV", "0.0405-LOOCV", "0.0404-LOOCV", "0.0403-LOOCV", "0.0402-LOOCV",
            "0.0401-LOOCV", "0.04-LOOCV", "0.0399-LOOCV", "0.0398-LOOCV", "0.0397-LOOCV", "0.0396-LOOCV", "0.0395-LOOCV", "0.0394-LOOCV", "0.0393-LOOCV", "0.0392-LOOCV", "0.0391-LOOCV",
            "0.039-LOOCV", "0.0389-LOOCV", "0.0388-LOOCV", "0.0387-LOOCV", "0.0386-LOOCV", "0.0385-LOOCV", "0.0384-LOOCV", "0.0383-LOOCV", "0.0382-LOOCV", "0.0381-LOOCV", "0.038-LOOCV", 
            "0.0379-LOOCV", "0.0378-LOOCV", "0.0377-LOOCV", "0.0376-LOOCV", "0.0375-LOOCV", "0.0374-LOOCV", "0.0373-LOOCV", "0.0372-LOOCV", "0.0371-LOOCV", "0.037-LOOCV", "0.0369-LOOCV",
            "0.0368-LOOCV", "0.0367-LOOCV", "0.0366-LOOCV", "0.0365-LOOCV", "0.0364-LOOCV", "0.0363-LOOCV", "0.0362-LOOCV", "0.0361-LOOCV", "0.036-LOOCV", "0.0359-LOOCV", "0.0358-LOOCV",
            "0.0357-LOOCV", "0.0356-LOOCV", "0.0355-LOOCV", "0.0354-LOOCV", "0.0353-LOOCV", "0.0352-LOOCV", "0.0351-LOOCV", "0.035-LOOCV", "0.0349-LOOCV", "0.0348-LOOCV", "0.0347-LOOCV",
            "0.0346-LOOCV", "0.0345-LOOCV", "0.0344-LOOCV", "0.0343-LOOCV", "0.0342-LOOCV", "0.0341-LOOCV", "0.034-LOOCV", "0.0339-LOOCV", "0.0338-LOOCV", "0.0337-LOOCV", "0.0336-LOOCV",
            "0.0335-LOOCV", "0.0334-LOOCV", "0.0333-LOOCV", "0.0332-LOOCV", "0.0331-LOOCV", "0.033-LOOCV", "0.0329-LOOCV", "0.0328-LOOCV", "0.0327-LOOCV", "0.0326-LOOCV", "0.0325-LOOCV",
            "0.0324-LOOCV", "0.0323-LOOCV", "0.0322-LOOCV", "0.0321-LOOCV", "0.032-LOOCV", "0.0319-LOOCV", "0.0318-LOOCV", "0.0317-LOOCV", "0.0316-LOOCV", "0.0315-LOOCV", "0.0314-LOOCV",
            "0.0313-LOOCV", "0.0312-LOOCV", "0.0311-LOOCV", "0.031-LOOCV", "0.0309-LOOCV", "0.0308-LOOCV", "0.0307-LOOCV", "0.0306-LOOCV", "0.0305-LOOCV", "0.0304-LOOCV", "0.0303-LOOCV",
            "0.0302-LOOCV", "0.0301-LOOCV", "0.03-LOOCV", "0.0299-LOOCV", "0.0298-LOOCV", "0.0297-LOOCV", "0.0296-LOOCV", "0.0295-LOOCV", "0.0294-LOOCV", "0.0293-LOOCV", "0.0292-LOOCV",
            "0.0291-LOOCV", "0.029-LOOCV", "0.0289-LOOCV", "0.0288-LOOCV", "0.0287-LOOCV", "0.0286-LOOCV", "0.0285-LOOCV", "0.0284-LOOCV", "0.0283-LOOCV", "0.0282-LOOCV", "0.0281-LOOCV",
            "0.028-LOOCV", "0.0279-LOOCV", "0.0278-LOOCV", "0.0277-LOOCV", "0.0276-LOOCV", "0.0275-LOOCV", "0.0274-LOOCV", "0.0273-LOOCV", "0.0272-LOOCV", "0.0271-LOOCV", "0.027-LOOCV", 
            "0.0269-LOOCV", "0.0268-LOOCV", "0.0267-LOOCV", "0.0266-LOOCV", "0.0265-LOOCV", "0.0264-LOOCV", "0.0263-LOOCV", "0.0262-LOOCV", "0.0261-LOOCV", "0.026-LOOCV", "0.0259-LOOCV",
            "0.0258-LOOCV", "0.0257-LOOCV", "0.0256-LOOCV", "0.0255-LOOCV", "0.0254-LOOCV", "0.0253-LOOCV", "0.0252-LOOCV", "0.0251-LOOCV", "0.025-LOOCV", "0.0249-LOOCV", "0.0248-LOOCV",
            "0.0247-LOOCV", "0.0246-LOOCV", "0.0245-LOOCV", "0.0244-LOOCV", "0.0243-LOOCV", "0.0242-LOOCV", "0.0241-LOOCV", "0.024-LOOCV", "0.0239-LOOCV", "0.0238-LOOCV", "0.0237-LOOCV",
            "0.0236-LOOCV", "0.0235-LOOCV", "0.0234-LOOCV", "0.0233-LOOCV", "0.0232-LOOCV", "0.0231-LOOCV", "0.023-LOOCV", "0.0229-LOOCV", "0.0228-LOOCV", "0.0227-LOOCV", "0.0226-LOOCV",
            "0.0225-LOOCV", "0.0224-LOOCV", "0.0223-LOOCV", "0.0222-LOOCV", "0.0221-LOOCV", "0.022-LOOCV", "0.0219-LOOCV", "0.0218-LOOCV", "0.0217-LOOCV", "0.0216-LOOCV", "0.0215-LOOCV",
            "0.0214-LOOCV", "0.0213-LOOCV", "0.0212-LOOCV", "0.0211-LOOCV", "0.021-LOOCV", "0.0209-LOOCV", "0.0208-LOOCV", "0.0207-LOOCV", "0.0206-LOOCV", "0.0205-LOOCV", "0.0204-LOOCV",
            "0.0203-LOOCV", "0.0202-LOOCV", "0.0201-LOOCV", "0.02-LOOCV", "0.0199-LOOCV", "0.0198-LOOCV", "0.0197-LOOCV", "0.0196-LOOCV", "0.0195-LOOCV", "0.0194-LOOCV", "0.0193-LOOCV",
            "0.0192-LOOCV", "0.0191-LOOCV", "0.019-LOOCV", "0.0189-LOOCV", "0.0188-LOOCV", "0.0187-LOOCV", "0.0186-LOOCV", "0.0185-LOOCV", "0.0184-LOOCV", "0.0183-LOOCV", "0.0182-LOOCV",
            "0.0181-LOOCV", "0.018-LOOCV", "0.0179-LOOCV", "0.0178-LOOCV", "0.0177-LOOCV", "0.0176-LOOCV", "0.0175-LOOCV", "0.0174-LOOCV", "0.0173-LOOCV", "0.0172-LOOCV", "0.0171-LOOCV",
            "0.017-LOOCV", "0.0169-LOOCV", "0.0168-LOOCV", "0.0167-LOOCV", "0.0166-LOOCV", "0.0165-LOOCV", "0.0164-LOOCV", "0.0163-LOOCV", "0.0162-LOOCV", "0.0161-LOOCV", "0.016-LOOCV", 
            "0.0159-LOOCV", "0.0158-LOOCV", "0.0157-LOOCV", "0.0156-LOOCV", "0.0155-LOOCV", "0.0154-LOOCV", "0.0153-LOOCV", "0.0152-LOOCV", "0.0151-LOOCV", "0.015-LOOCV", "0.0149-LOOCV",
            "0.0148-LOOCV", "0.0147-LOOCV", "0.0146-LOOCV", "0.0145-LOOCV", "0.0144-LOOCV", "0.0143-LOOCV", "0.0142-LOOCV", "0.0141-LOOCV", "0.014-LOOCV", "0.0139-LOOCV", "0.0138-LOOCV",
            "0.0137-LOOCV", "0.0136-LOOCV", "0.0135-LOOCV", "0.0134-LOOCV", "0.0133-LOOCV", "0.0132-LOOCV", "0.0131-LOOCV", "0.013-LOOCV", "0.0129-LOOCV", "0.0128-LOOCV", "0.0127-LOOCV",
            "0.0126-LOOCV", "0.0125-LOOCV", "0.0124-LOOCV", "0.0123-LOOCV", "0.0122-LOOCV", "0.0121-LOOCV", "0.012-LOOCV", "0.0119-LOOCV", "0.0118-LOOCV", "0.0117-LOOCV", "0.0116-LOOCV",
            "0.0115-LOOCV", "0.0114-LOOCV", "0.0113-LOOCV", "0.0112-LOOCV", "0.0111-LOOCV", "0.011-LOOCV", "0.0109-LOOCV", "0.0108-LOOCV", "0.0107-LOOCV", "0.0106-LOOCV", "0.0105-LOOCV",
            "0.0104-LOOCV", "0.0103-LOOCV", "0.0102-LOOCV", "0.0101-LOOCV", "0.01-LOOCV", "0.0099-LOOCV", "0.0098-LOOCV", "0.0097-LOOCV", "0.0096-LOOCV", "0.0095-LOOCV", "0.0094-LOOCV",
            "0.0093-LOOCV", "0.0092-LOOCV", "0.0091-LOOCV", "0.009-LOOCV", "0.0089-LOOCV", "0.0088-LOOCV", "0.0087-LOOCV", "0.0086-LOOCV", "0.0085-LOOCV", "0.0084-LOOCV", "0.0083-LOOCV",
            "0.0082-LOOCV", "0.0081-LOOCV", "0.008-LOOCV", "0.0079-LOOCV", "0.0078-LOOCV", "0.0077-LOOCV", "0.0076-LOOCV", "0.0075-LOOCV", "0.0074-LOOCV", "0.0073-LOOCV", "0.0072-LOOCV",
            "0.0071-LOOCV", "0.007-LOOCV", "0.0069-LOOCV", "0.0068-LOOCV", "0.0067-LOOCV", "0.0066-LOOCV", "0.0065-LOOCV", "0.0064-LOOCV", "0.0063-LOOCV", "0.0062-LOOCV", "0.0061-LOOCV",
            "0.006-LOOCV", "0.0059-LOOCV", "0.0058-LOOCV", "0.0057-LOOCV", "0.0056-LOOCV", "0.0055-LOOCV", "0.0054-LOOCV", "0.0053-LOOCV", "0.0052-LOOCV", "0.0051-LOOCV", "0.005-LOOCV", 
            "0.0049-LOOCV", "0.0048-LOOCV", "0.0047-LOOCV", "0.0046-LOOCV", "0.0045-LOOCV", "0.0044-LOOCV", "0.0043-LOOCV", "0.0042-LOOCV", "0.0041-LOOCV", "0.004-LOOCV", "0.0039-LOOCV",
            "0.0038-LOOCV", "0.0037-LOOCV", "0.0036-LOOCV", "0.0035-LOOCV", "0.0034-LOOCV", "0.0033-LOOCV", "0.0032-LOOCV", "0.0031-LOOCV", "0.003-LOOCV", "0.0029-LOOCV", "0.0028-LOOCV",
            "0.0027-LOOCV", "0.0026-LOOCV", "0.0025-LOOCV", "0.0024-LOOCV", "0.0023-LOOCV", "0.0022-LOOCV", "0.0021-LOOCV", "0.002-LOOCV", "0.0019-LOOCV", "0.0018-LOOCV", "0.0017-LOOCV",
            "0.0016-LOOCV", "0.0015-LOOCV", "0.0014-LOOCV", "0.0013-LOOCV", "0.0012-LOOCV", "0.0011-LOOCV", "0.001-LOOCV",
            "04-LOOCVCV--1", "04-LOOCVCV--2", "04-LOOCVCV--3", "04-LOOCVCV--4", "04-LOOCVCV--5", "04-LOOCVCV--6", "04-LOOCVCV--7", 
            "04-LOOCVCV--8", "04-LOOCVCV--9", "05-LOOCVCV--1", "05-LOOCVCV--1.01", "05-LOOCVCV--1.02", "05-LOOCVCV--1.03", "05-LOOCVCV--1.04",
            "05-LOOCVCV--1.05", "05-LOOCVCV--1.06", "05-LOOCVCV--1.07", "05-LOOCVCV--1.08", "05-LOOCVCV--1.09", "05-LOOCVCV--1.1", "05-LOOCVCV--1.11",
            "05-LOOCVCV--1.12", "05-LOOCVCV--1.13", "05-LOOCVCV--1.14", "05-LOOCVCV--1.15", "05-LOOCVCV--1.16", "05-LOOCVCV--1.17", "05-LOOCVCV--1.18",
            "05-LOOCVCV--1.19", "05-LOOCVCV--1.2", "05-LOOCVCV--1.21", "05-LOOCVCV--1.22", "05-LOOCVCV--1.23", "05-LOOCVCV--1.24", "05-LOOCVCV--1.25",
            "05-LOOCVCV--1.26", "05-LOOCVCV--1.27", "05-LOOCVCV--1.28", "05-LOOCVCV--1.29", "05-LOOCVCV--1.3", "05-LOOCVCV--1.31", "05-LOOCVCV--1.32",
            "05-LOOCVCV--1.33", "05-LOOCVCV--1.34", "05-LOOCVCV--1.35", "05-LOOCVCV--1.36", "05-LOOCVCV--1.37", "05-LOOCVCV--1.38", "05-LOOCVCV--1.39",
            "05-LOOCVCV--1.4", "05-LOOCVCV--1.41", "05-LOOCVCV--1.42", "05-LOOCVCV--1.43", "05-LOOCVCV--1.44", "05-LOOCVCV--1.45", "05-LOOCVCV--1.46",
            "05-LOOCVCV--1.47", "05-LOOCVCV--1.48", "05-LOOCVCV--1.49", "05-LOOCVCV--1.5", "05-LOOCVCV--1.51", "05-LOOCVCV--1.52", "05-LOOCVCV--1.53",
            "05-LOOCVCV--1.54", "05-LOOCVCV--1.55", "05-LOOCVCV--1.56", "05-LOOCVCV--1.57", "05-LOOCVCV--1.58", "05-LOOCVCV--1.59", "05-LOOCVCV--1.6",
            "05-LOOCVCV--1.61", "05-LOOCVCV--1.62", "05-LOOCVCV--1.63", "05-LOOCVCV--1.64", "05-LOOCVCV--1.65", "05-LOOCVCV--1.66", "05-LOOCVCV--1.67",
            "05-LOOCVCV--1.68", "05-LOOCVCV--1.69", "05-LOOCVCV--1.7", "05-LOOCVCV--1.71", "05-LOOCVCV--1.72", "05-LOOCVCV--1.73", "05-LOOCVCV--1.74", 
            "05-LOOCVCV--1.75", "05-LOOCVCV--1.76", "05-LOOCVCV--1.77", "05-LOOCVCV--1.78", "05-LOOCVCV--1.79", "05-LOOCVCV--1.8", "05-LOOCVCV--1.81", 
            "05-LOOCVCV--1.82", "05-LOOCVCV--1.83", "05-LOOCVCV--1.84", "05-LOOCVCV--1.85", "05-LOOCVCV--1.86", "05-LOOCVCV--1.87", "05-LOOCVCV--1.88",
            "05-LOOCVCV--1.89", "05-LOOCVCV--1.9", "05-LOOCVCV--1.91", "05-LOOCVCV--1.92", "05-LOOCVCV--1.93", "05-LOOCVCV--1.94", "05-LOOCVCV--1.95", 
            "05-LOOCVCV--1.96", "05-LOOCVCV--1.97", "05-LOOCVCV--1.98", "05-LOOCVCV--1.99", "05-LOOCVCV--2", "05-LOOCVCV--2.01", "05-LOOCVCV--2.02", 
            "05-LOOCVCV--2.03", "05-LOOCVCV--2.04", "05-LOOCVCV--2.05", "05-LOOCVCV--2.06", "05-LOOCVCV--2.07", "05-LOOCVCV--2.08", "05-LOOCVCV--2.09",
            "05-LOOCVCV--2.1", "05-LOOCVCV--2.11", "05-LOOCVCV--2.12", "05-LOOCVCV--2.13", "05-LOOCVCV--2.14", "05-LOOCVCV--2.15", "05-LOOCVCV--2.16", 
            "05-LOOCVCV--2.17", "05-LOOCVCV--2.18", "05-LOOCVCV--2.19", "05-LOOCVCV--2.2", "05-LOOCVCV--2.21", "05-LOOCVCV--2.22", "05-LOOCVCV--2.23",
            "05-LOOCVCV--2.24", "05-LOOCVCV--2.25", "05-LOOCVCV--2.26", "05-LOOCVCV--2.27", "05-LOOCVCV--2.28", "05-LOOCVCV--2.29", "05-LOOCVCV--2.3",
            "05-LOOCVCV--2.31", "05-LOOCVCV--2.32", "05-LOOCVCV--2.33", "05-LOOCVCV--2.34", "05-LOOCVCV--2.35", "05-LOOCVCV--2.36", "05-LOOCVCV--2.37", 
            "05-LOOCVCV--2.38", "05-LOOCVCV--2.39", "05-LOOCVCV--2.4", "05-LOOCVCV--2.41", "05-LOOCVCV--2.42", "05-LOOCVCV--2.43", "05-LOOCVCV--2.44",
            "05-LOOCVCV--2.45", "05-LOOCVCV--2.46", "05-LOOCVCV--2.47", "05-LOOCVCV--2.48", "05-LOOCVCV--2.49", "05-LOOCVCV--2.5", "05-LOOCVCV--2.51", 
            "05-LOOCVCV--2.52", "05-LOOCVCV--2.53", "05-LOOCVCV--2.54", "05-LOOCVCV--2.55", "05-LOOCVCV--2.56", "05-LOOCVCV--2.57", "05-LOOCVCV--2.58",
            "05-LOOCVCV--2.59", "05-LOOCVCV--2.6", "05-LOOCVCV--2.61", "05-LOOCVCV--2.62", "05-LOOCVCV--2.63", "05-LOOCVCV--2.64", "05-LOOCVCV--2.65", 
            "05-LOOCVCV--2.66", "05-LOOCVCV--2.67", "05-LOOCVCV--2.68", "05-LOOCVCV--2.69", "05-LOOCVCV--2.7", "05-LOOCVCV--2.71", "05-LOOCVCV--2.72", 
            "05-LOOCVCV--2.73", "05-LOOCVCV--2.74", "05-LOOCVCV--2.75", "05-LOOCVCV--2.76", "05-LOOCVCV--2.77", "05-LOOCVCV--2.78", "05-LOOCVCV--2.79", 
            "05-LOOCVCV--2.8", "05-LOOCVCV--2.81", "05-LOOCVCV--2.82", "05-LOOCVCV--2.83", "05-LOOCVCV--2.84", "05-LOOCVCV--2.85", "05-LOOCVCV--2.86", 
            "05-LOOCVCV--2.87", "05-LOOCVCV--2.88", "05-LOOCVCV--2.89", "05-LOOCVCV--2.9", "05-LOOCVCV--2.91", "05-LOOCVCV--2.92", "05-LOOCVCV--2.93", 
            "05-LOOCVCV--2.94", "05-LOOCVCV--2.95", "05-LOOCVCV--2.96", "05-LOOCVCV--2.97", "05-LOOCVCV--2.98", "05-LOOCVCV--2.99", "05-LOOCVCV--3", 
            "05-LOOCVCV--3.01", "05-LOOCVCV--3.02", "05-LOOCVCV--3.03", "05-LOOCVCV--3.04", "05-LOOCVCV--3.05", "05-LOOCVCV--3.06", "05-LOOCVCV--3.07",
            "05-LOOCVCV--3.08", "05-LOOCVCV--3.09", "05-LOOCVCV--3.1", "05-LOOCVCV--3.11", "05-LOOCVCV--3.12", "05-LOOCVCV--3.13", "05-LOOCVCV--3.14",
            "05-LOOCVCV--3.15", "05-LOOCVCV--3.16", "05-LOOCVCV--3.17", "05-LOOCVCV--3.18", "05-LOOCVCV--3.19", "05-LOOCVCV--3.2", "05-LOOCVCV--3.21", 
            "05-LOOCVCV--3.22", "05-LOOCVCV--3.23", "05-LOOCVCV--3.24", "05-LOOCVCV--3.25", "05-LOOCVCV--3.26", "05-LOOCVCV--3.27", "05-LOOCVCV--3.28",
            "05-LOOCVCV--3.29", "05-LOOCVCV--3.3", "05-LOOCVCV--3.31", "05-LOOCVCV--3.32", "05-LOOCVCV--3.33", "05-LOOCVCV--3.34", "05-LOOCVCV--3.35",
            "05-LOOCVCV--3.36", "05-LOOCVCV--3.37", "05-LOOCVCV--3.38", "05-LOOCVCV--3.39", "05-LOOCVCV--3.4", "05-LOOCVCV--3.41", "05-LOOCVCV--3.42", 
            "05-LOOCVCV--3.43", "05-LOOCVCV--3.44", "05-LOOCVCV--3.45", "05-LOOCVCV--3.46", "05-LOOCVCV--3.47", "05-LOOCVCV--3.48", "05-LOOCVCV--3.49",
            "05-LOOCVCV--3.5", "05-LOOCVCV--3.51", "05-LOOCVCV--3.52", "05-LOOCVCV--3.53", "05-LOOCVCV--3.54", "05-LOOCVCV--3.55", "05-LOOCVCV--3.56", 
            "05-LOOCVCV--3.57", "05-LOOCVCV--3.58", "05-LOOCVCV--3.59", "05-LOOCVCV--3.6", "05-LOOCVCV--3.61", "05-LOOCVCV--3.62", "05-LOOCVCV--3.63", 
            "05-LOOCVCV--3.64", "05-LOOCVCV--3.65", "05-LOOCVCV--3.66", "05-LOOCVCV--3.67", "05-LOOCVCV--3.68", "05-LOOCVCV--3.69", "05-LOOCVCV--3.7", 
            "05-LOOCVCV--3.71", "05-LOOCVCV--3.72", "05-LOOCVCV--3.73", "05-LOOCVCV--3.74", "05-LOOCVCV--3.75", "05-LOOCVCV--3.76", "05-LOOCVCV--3.77", 
            "05-LOOCVCV--3.78", "05-LOOCVCV--3.79", "05-LOOCVCV--3.8", "05-LOOCVCV--3.81", "05-LOOCVCV--3.82", "05-LOOCVCV--3.83", "05-LOOCVCV--3.84", 
            "05-LOOCVCV--3.85", "05-LOOCVCV--3.86", "05-LOOCVCV--3.87", "05-LOOCVCV--3.88", "05-LOOCVCV--3.89", "05-LOOCVCV--3.9", "05-LOOCVCV--3.91", 
            "05-LOOCVCV--3.92", "05-LOOCVCV--3.93", "05-LOOCVCV--3.94", "05-LOOCVCV--3.95", "05-LOOCVCV--3.96", "05-LOOCVCV--3.97", "05-LOOCVCV--3.98", 
            "05-LOOCVCV--3.99", "05-LOOCVCV--4", "05-LOOCVCV--4.01", "05-LOOCVCV--4.02", "05-LOOCVCV--4.03", "05-LOOCVCV--4.04", "05-LOOCVCV--4.05", 
            "05-LOOCVCV--4.06", "05-LOOCVCV--4.07", "05-LOOCVCV--4.08", "05-LOOCVCV--4.09", "05-LOOCVCV--4.1", "05-LOOCVCV--4.11", "05-LOOCVCV--4.12", 
            "05-LOOCVCV--4.13", "05-LOOCVCV--4.14", "05-LOOCVCV--4.15", "05-LOOCVCV--4.16", "05-LOOCVCV--4.17", "05-LOOCVCV--4.18", "05-LOOCVCV--4.19",
            "05-LOOCVCV--4.2", "05-LOOCVCV--4.21", "05-LOOCVCV--4.22", "05-LOOCVCV--4.23", "05-LOOCVCV--4.24", "05-LOOCVCV--4.25", "05-LOOCVCV--4.26", 
            "05-LOOCVCV--4.27", "05-LOOCVCV--4.28", "05-LOOCVCV--4.29", "05-LOOCVCV--4.3", "05-LOOCVCV--4.31", "05-LOOCVCV--4.32", "05-LOOCVCV--4.33",
            "05-LOOCVCV--4.34", "05-LOOCVCV--4.35", "05-LOOCVCV--4.36", "05-LOOCVCV--4.37", "05-LOOCVCV--4.38", "05-LOOCVCV--4.39", "05-LOOCVCV--4.4",
            "05-LOOCVCV--4.41", "05-LOOCVCV--4.42", "05-LOOCVCV--4.43", "05-LOOCVCV--4.44", "05-LOOCVCV--4.45", "05-LOOCVCV--4.46", "05-LOOCVCV--4.47", 
            "05-LOOCVCV--4.48", "05-LOOCVCV--4.49", "05-LOOCVCV--4.5", "05-LOOCVCV--4.51", "05-LOOCVCV--4.52", "05-LOOCVCV--4.53", "05-LOOCVCV--4.54", 
            "05-LOOCVCV--4.55", "05-LOOCVCV--4.56", "05-LOOCVCV--4.57", "05-LOOCVCV--4.58", "05-LOOCVCV--4.59", "05-LOOCVCV--4.6", "05-LOOCVCV--4.61", 
            "05-LOOCVCV--4.62", "05-LOOCVCV--4.63", "05-LOOCVCV--4.64", "05-LOOCVCV--4.65", "05-LOOCVCV--4.66", "05-LOOCVCV--4.67", "05-LOOCVCV--4.68", 
            "05-LOOCVCV--4.69", "05-LOOCVCV--4.7", "05-LOOCVCV--4.71", "05-LOOCVCV--4.72", "05-LOOCVCV--4.73", "05-LOOCVCV--4.74", "05-LOOCVCV--4.75", 
            "05-LOOCVCV--4.76", "05-LOOCVCV--4.77", "05-LOOCVCV--4.78", "05-LOOCVCV--4.79", "05-LOOCVCV--4.8", "05-LOOCVCV--4.81", "05-LOOCVCV--4.82", 
            "05-LOOCVCV--4.83", "05-LOOCVCV--4.84", "05-LOOCVCV--4.85", "05-LOOCVCV--4.86", "05-LOOCVCV--4.87", "05-LOOCVCV--4.88", "05-LOOCVCV--4.89", 
            "05-LOOCVCV--4.9", "05-LOOCVCV--4.91", "05-LOOCVCV--4.92", "05-LOOCVCV--4.93", "05-LOOCVCV--4.94", "05-LOOCVCV--4.95", "05-LOOCVCV--4.96", 
            "05-LOOCVCV--4.97", "05-LOOCVCV--4.98", "05-LOOCVCV--4.99", "05-LOOCVCV--5", "05-LOOCVCV--5.01", "05-LOOCVCV--5.02", "05-LOOCVCV--5.03", 
            "05-LOOCVCV--5.04", "05-LOOCVCV--5.05", "05-LOOCVCV--5.06", "05-LOOCVCV--5.07", "05-LOOCVCV--5.08", "05-LOOCVCV--5.09", "05-LOOCVCV--5.1",
            "05-LOOCVCV--5.11", "05-LOOCVCV--5.12", "05-LOOCVCV--5.13", "05-LOOCVCV--5.14", "05-LOOCVCV--5.15", "05-LOOCVCV--5.16", "05-LOOCVCV--5.17",
            "05-LOOCVCV--5.18", "05-LOOCVCV--5.19", "05-LOOCVCV--5.2", "05-LOOCVCV--5.21", "05-LOOCVCV--5.22", "05-LOOCVCV--5.23", "05-LOOCVCV--5.24", 
            "05-LOOCVCV--5.25", "05-LOOCVCV--5.26", "05-LOOCVCV--5.27", "05-LOOCVCV--5.28", "05-LOOCVCV--5.29", "05-LOOCVCV--5.3", "05-LOOCVCV--5.31", 
            "05-LOOCVCV--5.32", "05-LOOCVCV--5.33", "05-LOOCVCV--5.34", "05-LOOCVCV--5.35", "05-LOOCVCV--5.36", "05-LOOCVCV--5.37", "05-LOOCVCV--5.38",
            "05-LOOCVCV--5.39", "05-LOOCVCV--5.4", "05-LOOCVCV--5.41", "05-LOOCVCV--5.42", "05-LOOCVCV--5.43", "05-LOOCVCV--5.44", "05-LOOCVCV--5.45", 
            "05-LOOCVCV--5.46", "05-LOOCVCV--5.47", "05-LOOCVCV--5.48", "05-LOOCVCV--5.49", "05-LOOCVCV--5.5", "05-LOOCVCV--5.51", "05-LOOCVCV--5.52", 
            "05-LOOCVCV--5.53", "05-LOOCVCV--5.54", "05-LOOCVCV--5.55", "05-LOOCVCV--5.56", "05-LOOCVCV--5.57", "05-LOOCVCV--5.58", "05-LOOCVCV--5.59", 
            "05-LOOCVCV--5.6", "05-LOOCVCV--5.61", "05-LOOCVCV--5.62", "05-LOOCVCV--5.63", "05-LOOCVCV--5.64", "05-LOOCVCV--5.65", "05-LOOCVCV--5.66", 
            "05-LOOCVCV--5.67", "05-LOOCVCV--5.68", "05-LOOCVCV--5.69", "05-LOOCVCV--5.7", "05-LOOCVCV--5.71", "05-LOOCVCV--5.72", "05-LOOCVCV--5.73", 
            "05-LOOCVCV--5.74", "05-LOOCVCV--5.75", "05-LOOCVCV--5.76", "05-LOOCVCV--5.77", "05-LOOCVCV--5.78", "05-LOOCVCV--5.79", "05-LOOCVCV--5.8", 
            "05-LOOCVCV--5.81", "05-LOOCVCV--5.82", "05-LOOCVCV--5.83", "05-LOOCVCV--5.84", "05-LOOCVCV--5.85", "05-LOOCVCV--5.86", "05-LOOCVCV--5.87", 
            "05-LOOCVCV--5.88", "05-LOOCVCV--5.89", "05-LOOCVCV--5.9", "05-LOOCVCV--5.91", "05-LOOCVCV--5.92", "05-LOOCVCV--5.93", "05-LOOCVCV--5.94", 
            "05-LOOCVCV--5.95", "05-LOOCVCV--5.96", "05-LOOCVCV--5.97", "05-LOOCVCV--5.98", "05-LOOCVCV--5.99", "05-LOOCVCV--6", "05-LOOCVCV--6.01", 
            "05-LOOCVCV--6.02", "05-LOOCVCV--6.03", "05-LOOCVCV--6.04", "05-LOOCVCV--6.05", "05-LOOCVCV--6.06", "05-LOOCVCV--6.07", "05-LOOCVCV--6.08",
            "05-LOOCVCV--6.09", "05-LOOCVCV--6.1", "05-LOOCVCV--6.11", "05-LOOCVCV--6.12", "05-LOOCVCV--6.13", "05-LOOCVCV--6.14", "05-LOOCVCV--6.15", 
            "05-LOOCVCV--6.16", "05-LOOCVCV--6.17", "05-LOOCVCV--6.18", "05-LOOCVCV--6.19", "05-LOOCVCV--6.2", "05-LOOCVCV--6.21", "05-LOOCVCV--6.22", 
            "05-LOOCVCV--6.23", "05-LOOCVCV--6.24", "05-LOOCVCV--6.25", "05-LOOCVCV--6.26", "05-LOOCVCV--6.27", "05-LOOCVCV--6.28", "05-LOOCVCV--6.29",
            "05-LOOCVCV--6.3", "05-LOOCVCV--6.31", "05-LOOCVCV--6.32", "05-LOOCVCV--6.33", "05-LOOCVCV--6.34", "05-LOOCVCV--6.35", "05-LOOCVCV--6.36", 
            "05-LOOCVCV--6.37", "05-LOOCVCV--6.38", "05-LOOCVCV--6.39", "05-LOOCVCV--6.4", "05-LOOCVCV--6.41", "05-LOOCVCV--6.42", "05-LOOCVCV--6.43",
            "05-LOOCVCV--6.44", "05-LOOCVCV--6.45", "05-LOOCVCV--6.46", "05-LOOCVCV--6.47", "05-LOOCVCV--6.48", "05-LOOCVCV--6.49", "05-LOOCVCV--6.5", 
            "05-LOOCVCV--6.51", "05-LOOCVCV--6.52", "05-LOOCVCV--6.53", "05-LOOCVCV--6.54", "05-LOOCVCV--6.55", "05-LOOCVCV--6.56", "05-LOOCVCV--6.57",
            "05-LOOCVCV--6.58", "05-LOOCVCV--6.59", "05-LOOCVCV--6.6", "05-LOOCVCV--6.61", "05-LOOCVCV--6.62", "05-LOOCVCV--6.63", "05-LOOCVCV--6.64", 
            "05-LOOCVCV--6.65", "05-LOOCVCV--6.66", "05-LOOCVCV--6.67", "05-LOOCVCV--6.68", "05-LOOCVCV--6.69", "05-LOOCVCV--6.7", "05-LOOCVCV--6.71",
            "05-LOOCVCV--6.72", "05-LOOCVCV--6.73", "05-LOOCVCV--6.74", "05-LOOCVCV--6.75", "05-LOOCVCV--6.76", "05-LOOCVCV--6.77", "05-LOOCVCV--6.78",
            "05-LOOCVCV--6.79", "05-LOOCVCV--6.8", "05-LOOCVCV--6.81", "05-LOOCVCV--6.82", "05-LOOCVCV--6.83", "05-LOOCVCV--6.84", "05-LOOCVCV--6.85", 
            "05-LOOCVCV--6.86", "05-LOOCVCV--6.87", "05-LOOCVCV--6.88", "05-LOOCVCV--6.89", "05-LOOCVCV--6.9", "05-LOOCVCV--6.91", "05-LOOCVCV--6.92", 
            "05-LOOCVCV--6.93", "05-LOOCVCV--6.94", "05-LOOCVCV--6.95", "05-LOOCVCV--6.96", "05-LOOCVCV--6.97", "05-LOOCVCV--6.98", "05-LOOCVCV--6.99", 
            "05-LOOCVCV--7", "05-LOOCVCV--7.01", "05-LOOCVCV--7.02", "05-LOOCVCV--7.03", "05-LOOCVCV--7.04", "05-LOOCVCV--7.05", "05-LOOCVCV--7.06",
            "05-LOOCVCV--7.07", "05-LOOCVCV--7.08", "05-LOOCVCV--7.09", "05-LOOCVCV--7.1", "05-LOOCVCV--7.11", "05-LOOCVCV--7.12", "05-LOOCVCV--7.13",
            "05-LOOCVCV--7.14", "05-LOOCVCV--7.15", "05-LOOCVCV--7.16", "05-LOOCVCV--7.17", "05-LOOCVCV--7.18", "05-LOOCVCV--7.19", "05-LOOCVCV--7.2", 
            "05-LOOCVCV--7.21", "05-LOOCVCV--7.22", "05-LOOCVCV--7.23", "05-LOOCVCV--7.24", "05-LOOCVCV--7.25", "05-LOOCVCV--7.26", "05-LOOCVCV--7.27",
            "05-LOOCVCV--7.28", "05-LOOCVCV--7.29", "05-LOOCVCV--7.3", "05-LOOCVCV--7.31", "05-LOOCVCV--7.32", "05-LOOCVCV--7.33", "05-LOOCVCV--7.34", 
            "05-LOOCVCV--7.35", "05-LOOCVCV--7.36", "05-LOOCVCV--7.37", "05-LOOCVCV--7.38", "05-LOOCVCV--7.39", "05-LOOCVCV--7.4", "05-LOOCVCV--7.41", 
            "05-LOOCVCV--7.42", "05-LOOCVCV--7.43", "05-LOOCVCV--7.44", "05-LOOCVCV--7.45", "05-LOOCVCV--7.46", "05-LOOCVCV--7.47", "05-LOOCVCV--7.48",
            "05-LOOCVCV--7.49", "05-LOOCVCV--7.5", "05-LOOCVCV--7.51", "05-LOOCVCV--7.52", "05-LOOCVCV--7.53", "05-LOOCVCV--7.54", "05-LOOCVCV--7.55", 
            "05-LOOCVCV--7.56", "05-LOOCVCV--7.57", "05-LOOCVCV--7.58", "05-LOOCVCV--7.59", "05-LOOCVCV--7.6", "05-LOOCVCV--7.61", "05-LOOCVCV--7.62", 
            "05-LOOCVCV--7.63", "05-LOOCVCV--7.64", "05-LOOCVCV--7.65", "05-LOOCVCV--7.66", "05-LOOCVCV--7.67", "05-LOOCVCV--7.68", "05-LOOCVCV--7.69",
            "05-LOOCVCV--7.7", "05-LOOCVCV--7.71", "05-LOOCVCV--7.72", "05-LOOCVCV--7.73", "05-LOOCVCV--7.74", "05-LOOCVCV--7.75", "05-LOOCVCV--7.76",
            "05-LOOCVCV--7.77", "05-LOOCVCV--7.78", "05-LOOCVCV--7.79", "05-LOOCVCV--7.8", "05-LOOCVCV--7.81", "05-LOOCVCV--7.82", "05-LOOCVCV--7.83", 
            "05-LOOCVCV--7.84", "05-LOOCVCV--7.85", "05-LOOCVCV--7.86", "05-LOOCVCV--7.87", "05-LOOCVCV--7.88", "05-LOOCVCV--7.89", "05-LOOCVCV--7.9", 
            "05-LOOCVCV--7.91", "05-LOOCVCV--8.01", "05-LOOCVCV--8.02", "05-LOOCVCV--8.03", "05-LOOCVCV--8.04", "05-LOOCVCV--8.05", "05-LOOCVCV--8.06", 
            "05-LOOCVCV--8.07", "05-LOOCVCV--8.08", "05-LOOCVCV--8.09", "05-LOOCVCV--8.1", "05-LOOCVCV--8.11", "05-LOOCVCV--8.12", "05-LOOCVCV--8.13", 
            "05-LOOCVCV--8.14", "05-LOOCVCV--8.15", "05-LOOCVCV--8.16", "05-LOOCVCV--8.17", "05-LOOCVCV--8.18", "05-LOOCVCV--8.19", "05-LOOCVCV--8.2", 
            "05-LOOCVCV--8.21", "05-LOOCVCV--8.22", "05-LOOCVCV--8.23", "05-LOOCVCV--8.24", "05-LOOCVCV--8.25", "05-LOOCVCV--8.26", "05-LOOCVCV--8.27",
            "05-LOOCVCV--8.28", "05-LOOCVCV--8.29", "05-LOOCVCV--8.3", "05-LOOCVCV--8.31", "05-LOOCVCV--8.32", "05-LOOCVCV--8.33", "05-LOOCVCV--8.34", 
            "05-LOOCVCV--8.35", "05-LOOCVCV--8.36", "05-LOOCVCV--8.37", "05-LOOCVCV--8.38", "05-LOOCVCV--8.39", "05-LOOCVCV--8.4", "05-LOOCVCV--8.41", 
            "05-LOOCVCV--8.42", "05-LOOCVCV--8.43", "05-LOOCVCV--8.44", "05-LOOCVCV--8.45", "05-LOOCVCV--8.46", "05-LOOCVCV--8.47", "05-LOOCVCV--8.48",
            "05-LOOCVCV--8.49", "05-LOOCVCV--8.5", "05-LOOCVCV--8.51", "05-LOOCVCV--8.52", "05-LOOCVCV--8.53", "05-LOOCVCV--8.54", "05-LOOCVCV--8.55", 
            "05-LOOCVCV--8.56", "05-LOOCVCV--8.57", "05-LOOCVCV--8.58", "05-LOOCVCV--8.59", "05-LOOCVCV--8.6", "05-LOOCVCV--8.61", "05-LOOCVCV--8.62", 
            "05-LOOCVCV--8.63", "05-LOOCVCV--8.64", "05-LOOCVCV--8.65", "05-LOOCVCV--8.66", "05-LOOCVCV--8.67", "05-LOOCVCV--8.68", "05-LOOCVCV--8.69",
            "05-LOOCVCV--8.7", "05-LOOCVCV--8.71", "05-LOOCVCV--8.72", "05-LOOCVCV--8.82", "05-LOOCVCV--8.83", "05-LOOCVCV--8.84", "05-LOOCVCV--8.85", 
            "05-LOOCVCV--8.86", "05-LOOCVCV--8.87", "05-LOOCVCV--8.88", "05-LOOCVCV--8.89", "05-LOOCVCV--8.9", "05-LOOCVCV--8.91", "05-LOOCVCV--8.92", 
            "05-LOOCVCV--8.93", "05-LOOCVCV--8.94", "05-LOOCVCV--8.95", "05-LOOCVCV--8.96", "05-LOOCVCV--8.97", "05-LOOCVCV--8.98", "05-LOOCVCV--8.99",
            "05-LOOCVCV--9", "05-LOOCVCV--9.01", "05-LOOCVCV--9.02", "05-LOOCVCV--9.03", "05-LOOCVCV--9.04", "05-LOOCVCV--9.05", "05-LOOCVCV--9.06", 
            "05-LOOCVCV--9.07", "05-LOOCVCV--9.08", "05-LOOCVCV--9.09", "05-LOOCVCV--9.1", "05-LOOCVCV--9.11", "05-LOOCVCV--9.12", "05-LOOCVCV--9.13", 
            "05-LOOCVCV--9.14", "05-LOOCVCV--9.15", "05-LOOCVCV--9.16", "05-LOOCVCV--9.17", "05-LOOCVCV--9.18", "05-LOOCVCV--9.19", "05-LOOCVCV--9.2",
            "05-LOOCVCV--9.21", "05-LOOCVCV--9.22", "05-LOOCVCV--9.23", "05-LOOCVCV--9.24", "05-LOOCVCV--9.25", "05-LOOCVCV--9.26", "05-LOOCVCV--9.27",
            "05-LOOCVCV--9.28", "05-LOOCVCV--9.29", "05-LOOCVCV--9.3", "05-LOOCVCV--9.31", "05-LOOCVCV--9.32", "05-LOOCVCV--9.33", "05-LOOCVCV--9.34", 
            "05-LOOCVCV--9.35", "05-LOOCVCV--9.36", "05-LOOCVCV--9.37", "05-LOOCVCV--9.38", "05-LOOCVCV--9.39", "05-LOOCVCV--9.4", "05-LOOCVCV--9.41", 
            "05-LOOCVCV--9.42", "05-LOOCVCV--9.43", "05-LOOCVCV--9.44", "05-LOOCVCV--9.45", "05-LOOCVCV--9.46", "05-LOOCVCV--9.47", "05-LOOCVCV--9.48",
            "05-LOOCVCV--9.49", "05-LOOCVCV--9.5", "05-LOOCVCV--9.51", "05-LOOCVCV--9.52", "05-LOOCVCV--9.53", "05-LOOCVCV--9.54", "05-LOOCVCV--9.55", 
            "05-LOOCVCV--9.56", "05-LOOCVCV--9.57", "05-LOOCVCV--9.58", "05-LOOCVCV--9.59", "05-LOOCVCV--9.6", "05-LOOCVCV--9.61", "05-LOOCVCV--9.62", 
            "05-LOOCVCV--9.63", "05-LOOCVCV--9.64", "05-LOOCVCV--9.65", "05-LOOCVCV--9.66", "05-LOOCVCV--9.67", "05-LOOCVCV--9.68", "05-LOOCVCV--9.69",
            "05-LOOCVCV--9.7", "05-LOOCVCV--9.71", "05-LOOCVCV--9.72", "05-LOOCVCV--9.73", "05-LOOCVCV--9.74", "05-LOOCVCV--9.75", "05-LOOCVCV--9.76",
            "05-LOOCVCV--9.77", "05-LOOCVCV--9.78", "05-LOOCVCV--9.79", "05-LOOCVCV--9.8", "05-LOOCVCV--9.81", "05-LOOCVCV--9.82", "05-LOOCVCV--9.83", 
            "05-LOOCVCV--9.84", "05-LOOCVCV--9.85", "05-LOOCVCV--9.86", "05-LOOCVCV--9.87", "05-LOOCVCV--9.88", "05-LOOCVCV--9.89", "05-LOOCVCV--9.9", 
            "05-LOOCVCV--9.91", "05-LOOCVCV--9.92", "05-LOOCVCV--9.93", "05-LOOCVCV--9.94", "05-LOOCVCV--9.95", "05-LOOCVCV--9.96", "05-LOOCVCV--9.97", 
            "05-LOOCVCV--9.98", "05-LOOCVCV--9.99", "06-LOOCVCV--1", "06-LOOCVCV--1.1", "06-LOOCVCV--1.2", "06-LOOCVCV--1.3", "06-LOOCVCV--1.4",
            "06-LOOCVCV--1.5", "06-LOOCVCV--1.6", "06-LOOCVCV--1.7", "06-LOOCVCV--1.8", "06-LOOCVCV--1.9", "06-LOOCVCV--2", "06-LOOCVCV--2.1", "06-LOOCVCV--2.2",
            "06-LOOCVCV--2.3", "06-LOOCVCV--2.4", "06-LOOCVCV--2.5", "06-LOOCVCV--2.6", "06-LOOCVCV--2.7", "06-LOOCVCV--2.8", "06-LOOCVCV--2.9", "06-LOOCVCV--3", 
            "06-LOOCVCV--3.1", "06-LOOCVCV--3.2", "06-LOOCVCV--3.3", "06-LOOCVCV--3.4", "06-LOOCVCV--3.5", "06-LOOCVCV--3.6", "06-LOOCVCV--3.7", "06-LOOCVCV--3.8",
            "06-LOOCVCV--3.9", "06-LOOCVCV--4", "06-LOOCVCV--4.1", "06-LOOCVCV--4.2", "06-LOOCVCV--4.3", "06-LOOCVCV--4.4", "06-LOOCVCV--4.5", "06-LOOCVCV--4.6", 
            "06-LOOCVCV--4.7", "06-LOOCVCV--4.8", "06-LOOCVCV--4.9", "06-LOOCVCV--5", "06-LOOCVCV--5.1", "06-LOOCVCV--5.2", "06-LOOCVCV--5.3", "06-LOOCVCV--5.4", 
            "06-LOOCVCV--5.5", "06-LOOCVCV--5.6", "06-LOOCVCV--5.7", "06-LOOCVCV--5.8", "06-LOOCVCV--5.9", "06-LOOCVCV--6", "06-LOOCVCV--6.1", "06-LOOCVCV--6.2", 
            "06-LOOCVCV--6.3", "06-LOOCVCV--6.4", "06-LOOCVCV--6.5", "06-LOOCVCV--6.6", "06-LOOCVCV--6.7", "06-LOOCVCV--6.8", "06-LOOCVCV--6.9", "06-LOOCVCV--7", 
            "06-LOOCVCV--7.1", "06-LOOCVCV--7.2", "06-LOOCVCV--7.3", "06-LOOCVCV--7.4", "06-LOOCVCV--7.5", "06-LOOCVCV--7.6", "06-LOOCVCV--7.7", "06-LOOCVCV--7.8",
            "06-LOOCVCV--7.9", "06-LOOCVCV--8", "06-LOOCVCV--8.1", "06-LOOCVCV--8.2", "06-LOOCVCV--8.3", "06-LOOCVCV--8.4", "06-LOOCVCV--8.5", "06-LOOCVCV--8.6", 
            "06-LOOCVCV--8.7", "06-LOOCVCV--8.8", "06-LOOCVCV--8.9", "06-LOOCVCV--9", "06-LOOCVCV--9.1", "06-LOOCVCV--9.2", "06-LOOCVCV--9.3", "06-LOOCVCV--9.4", 
            "06-LOOCVCV--9.5", "06-LOOCVCV--9.6", "06-LOOCVCV--9.7", "06-LOOCVCV--9.8", "06-LOOCVCV--9.9", "07-LOOCVCV--1.9", "07-LOOCVCV--1.91", "07-LOOCVCV--1.92",
            "07-LOOCVCV--1.93", "07-LOOCVCV--1.94", "07-LOOCVCV--1.95", "07-LOOCVCV--1.96", "07-LOOCVCV--1.97", "07-LOOCVCV--1.98", "07-LOOCVCV--1.99", "07-LOOCVCV--2",
            "07-LOOCVCV--2.01", "07-LOOCVCV--2.02", "07-LOOCVCV--2.03", "07-LOOCVCV--2.04", "07-LOOCVCV--2.05", "07-LOOCVCV--2.06", "07-LOOCVCV--2.07", "07-LOOCVCV--2.08",
            "07-LOOCVCV--2.09", "07-LOOCVCV--2.1", "07-LOOCVCV--2.11", "07-LOOCVCV--2.12", "07-LOOCVCV--2.13", "07-LOOCVCV--2.14", "07-LOOCVCV--2.15", "07-LOOCVCV--2.16", 
            "07-LOOCVCV--2.17", "07-LOOCVCV--2.18", "07-LOOCVCV--2.19", "07-LOOCVCV--2.2", "07-LOOCVCV--2.21", "07-LOOCVCV--2.22", "07-LOOCVCV--2.23", "07-LOOCVCV--2.24",
            "07-LOOCVCV--2.25", "07-LOOCVCV--2.26", "07-LOOCVCV--2.27", "07-LOOCVCV--2.28", "07-LOOCVCV--2.29", "07-LOOCVCV--2.3", "07-LOOCVCV--2.31", "07-LOOCVCV--2.32",
            "07-LOOCVCV--2.33", "07-LOOCVCV--2.34", "07-LOOCVCV--2.35", "07-LOOCVCV--2.36", "07-LOOCVCV--2.37", "07-LOOCVCV--2.38", "07-LOOCVCV--2.39", "07-LOOCVCV--2.4",
            "07-LOOCVCV--2.41", "07-LOOCVCV--2.42", "07-LOOCVCV--2.43", "07-LOOCVCV--2.44", "07-LOOCVCV--2.45", "07-LOOCVCV--2.46", "07-LOOCVCV--2.47", "07-LOOCVCV--2.48",
            "07-LOOCVCV--2.49", "07-LOOCVCV--2.5", "07-LOOCVCV--2.51", "07-LOOCVCV--2.52", "07-LOOCVCV--2.53", "07-LOOCVCV--2.54", "07-LOOCVCV--2.55", "07-LOOCVCV--2.56",
            "07-LOOCVCV--2.57", "07-LOOCVCV--2.58", "07-LOOCVCV--2.59", "07-LOOCVCV--2.6", "07-LOOCVCV--2.61", "07-LOOCVCV--2.62", "07-LOOCVCV--2.63", "07-LOOCVCV--2.64",
            "07-LOOCVCV--2.65", "07-LOOCVCV--2.66", "07-LOOCVCV--2.67", "07-LOOCVCV--2.68", "07-LOOCVCV--2.69", "07-LOOCVCV--2.7", "07-LOOCVCV--2.71", "07-LOOCVCV--2.72",
            "07-LOOCVCV--2.73", "07-LOOCVCV--2.74", "07-LOOCVCV--2.75", "07-LOOCVCV--2.76", "07-LOOCVCV--2.77", "07-LOOCVCV--2.78", "07-LOOCVCV--2.79", "07-LOOCVCV--2.8",
            "07-LOOCVCV--2.81", "07-LOOCVCV--2.82", "07-LOOCVCV--2.83", "07-LOOCVCV--2.84", "07-LOOCVCV--2.85", "07-LOOCVCV--2.86", "07-LOOCVCV--2.87", "07-LOOCVCV--2.88",
            "07-LOOCVCV--2.89", "07-LOOCVCV--2.9", "07-LOOCVCV--2.91", "07-LOOCVCV--2.92", "07-LOOCVCV--2.93", "07-LOOCVCV--2.94", "07-LOOCVCV--2.95", "07-LOOCVCV--2.96", 
            "07-LOOCVCV--2.97", "07-LOOCVCV--2.98", "07-LOOCVCV--2.99", "07-LOOCVCV--3", "07-LOOCVCV--4", "07-LOOCVCV--5", "07-LOOCVCV--6", "07-LOOCVCV--7", "07-LOOCVCV--8", "07-LOOCVCV--9"))


# head(vector2)
# vector2.sort = sort(vector2)
# head(vector2.sort)
# tail(vector2.sort)
# vector2.sort
# 
# write.csv(vector2.sort, file = "vector2.sort.csv")


#--------------- Load Labels ---------------
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1iter/full_fmat_untresholded___N125_80perc_all")
testLabels <- read.csv("test_labels.csv", header=FALSE)
testLabels <- as.numeric(testLabels$V1)
labels = do.call("cbind", replicate(1598, testLabels, simplify = FALSE))
stackLabels = stack(as.data.frame(labels))
str(stackLabels)

#--------------- Create Plot ---------------
df = data.frame(fitted=stackfitted$values, pvalue = as.factor(stackfitted$ind), labels = stackLabels$values)
head(df)
#write.csv(df, file="pvalueSweep_forPlot.csv")
#df = read.csv("pvalueSweep_forPlot_subset.csv", header=TRUE)
#str(df); head(df)

library(viridis)
pdf("OutputROC/ROC_SVM_term2_N100_80perc_all_CV--3e-07-LOOCV-126_train_fittedValues_1598pvalues.pdf")
ROCViri <- ggplot(df, aes(d = df$labels, m = df$fitted, colour=df$pvalue)) + 
  geom_roc(n.cuts=0, lwd =2) + theme_classic() + theme(legend.position="none") + scale_colour_viridis_d(option = "plasma", direction =1) +
  labs(x = "False Positive Rate", y = "True Positive Rate", fill = "" ) +
  theme(axis.title.x = element_text(size=20, vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=20, vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=20, vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=20, vjust=1,colour="black",family="Arial")) +
  theme(axis.line = element_line(colour = "black", size = 1)) +
  theme(axis.ticks.y = element_line(colour = "black", size=1), axis.ticks.length = unit(.2, "cm"),
        axis.ticks.x = element_line(colour = "black", size=1))+
  geom_abline(color="black", linetype="dashed", size=1)
ROCViri
dev.off()


#setwd("/Users/ss2569/Desktop/Desktop_folders/old_iterations_single/")
png("OutputROC/ROC_SVM_term2_N100_80perc_all_CV--3e-07-LOOCV-126_train_fittedValues_1598pvalues.png", width = 6, height = 5, units = 'in', res = 300)
ROCViri
dev.off()

setwd("/Users/ss2569/Desktop/Desktop_folders/old_iterations_single/")
ROCViri



#---------------------------------------------------------------
#------------ Multiple ROC Curves with CI Interval -------------
#--------------------------------------------------------------- 
library(pROC) # install with install.packages("pROC")
library(rattle)
library(ggplot2)  
library(extrafont)
library(ROCR)

## Train Data
#---------------------------------------------------------------  
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/trainFitted")
setwd("/Users/ss2569/Desktop/bold7_movie2DM_concatenatedRest/725F_trainFitted")
#setwd("/Users/ss2569/Desktop/bold6_movie1TP_concatenatedRest/250F_trainFitted")
#setwd("/Users/ss2569/Desktop/bold7_movie2DM/750F_trainFitted")
#setwd("/Users/ss2569/Desktop/bold6_movie1TP/250F_trainFitted")


#file_list1 <- list.files(getwd())
file_list1 <- list.files(getwd(), pattern="train_fittedValues")
length(file_list1)
file_list = file_list1[1:500]
#file_list = file_list1 # unselected if you want all data
length(file_list)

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
    fittedValues<-cbind(fittedValues, temp_dataset)
    rm(temp_dataset)
  }
  
}

# Fitted Values
dim(fittedValues)
svm.predictions = NULL
for (i in 1:length(fittedValues) ) {svm.predictions[[i]] = fittedValues[,i]}

# Labels
# IMPORTANT!!! Make sure you set this folder correctly! This is where csv/png files are stored
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter")
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis_review2/PRIMENET_NI_n84_movie1TP")
#setwd("/Users/ss2569/Desktop/bold6_movie1TP_concatenatedRest")
setwd("/Users/ss2569/Desktop/bold7_movie2DM_concatenatedRest")

trainLabels <- read.csv("trainLabels_binary.csv", header=FALSE)
labels = do.call("cbind", replicate(441, trainLabels, simplify = FALSE))
svm.labels = NULL
for (i in 1:length(labels) ) {svm.labels[[i]] = labels[,i]} # 1 = rest, 0 = movie

# set up data with the structure expected by the ROCR package
pp <- svm.predictions
ll <- svm.labels
#pred.svm <- prediction(pp, ll, label.ordering = NULL)
#perf.svm <- performance(pred.svm, 'tpr', 'fpr')
pred<- prediction(pp, ll, label.ordering = NULL)
perf <- performance(pred, "tpr", "fpr")


roc.perf = performance(pred, measure = "tpr", x.measure = "fpr")
plot(roc.perf)

# plot ROC curves from each CV run in grey, with average curve overlaid in red
pdf('ROC_curves/ROC__bold7-725F_Rest1+2_iter525_term2_N62_80perc_all_CV--1.9e-07-LOOCV-84-LOOCV_train_fittedValues.pdf')
plot(perf, lty=1, col="black", main="SVMs Separating Rest and Movie1 \n (Train Dataset (bold7, 725F, Rest1+2) \n n=78, 500 Prime-Net iter)", cex.lab=1.5, font=8)
plot(perf, avg="vertical", lwd=9, col="#52CCE6", plotCI.lwd=2, add=TRUE)
abline(0,1, lty=2, lwd=2)
dev.off()

#--------------------- Plot with AUC ---------------------------
#  Note, there is no “one” cutoff for AUC, as it measures the performance over all cutoffs.
auc.perf = performance(pred, measure = "auc")
auc=unlist(auc.perf@y.values)
auc <- data.frame(auc)
auc_mean=mean(as.matrix(auc)) 
# bold6-75F:0.9068455, bol6-100F:0.9665723, bold6-125F:0.9664651, bold6-150F:0.9698174, bold6-175F:0.9747128, bold6-200F: 0.9670708, bold6-225F:0.9659495, bold6-250F: 0.9656051
# bold7-75F:0.8182718, bold7-100F:0.9738569, bold7-125F:0.9497794, bold7-150F:0.9694827, bold7-175F:0.9624703, bold7-200F:0.9665675, bold7-225F:0.9590295, bold7-250:0.8998331
# bold7-275F:0.659471, bold7-300F:0.7330481, bold7-325F:0.6431727, bold7-350F:0.6211816, bold7-375F:0.8205523, bold7-400F:0.8194005, bold7-425F:0.8245473, bold7-450F:0.8655619
# bold7-475F:0.885487, bold-500F:0.8920754, bold7-525F:0.9029032, bold7-550F:0.8896327, bold7-575F:0.9029547, bold7-600F:0.8978345, bold7-625F:0.8783184, bold7-650F:0.8820515
# bold7-675F:0.8931529, bold7-700F:0.8860994, bold7-725F:0.8847461, bold7-750F:0.9074625
# Rest1+2Concatenated, bold6: # bold6-75F:0.8317774, bold6-100F:0.9574422, bold6-125F:0.9535635, bold6-150F:0.9649631, bold6-175F:0.9661629, bold6-200F:0.9573824, bold6:-225F:0.954898, bold6-250F:0.9578507
# Rest1+2Concatenated, bold7: bold7-750F:0.9091488, bold7-725F: 0.899615, bold7-700F:0.8968486, bold7-675F:0.8921678, bold7-650F:0.8973262, bold7-625F:0.8767725, bold7-600F:0.9050438,
# bold7-575F:0.9007447, bold7-550F:0.8910237, bold7-525F:0.8937932, bold7-500F:0.8697757, bold7-475F:0.8604452, bold7-450F:0.8103656, bold7-425F:0.7570983, bold7-400F:0.7605239, bold7-375F:0.7772329,
# bold7-350F:0.585809, bold7-325F:0.6089227, bold7-300F:0.6729776, bold7-275F:0.5995682, bold7-250F:0.8675421, bold7-225F:0.9303438, bold7-200F:0.9480687, bold7-175F:0.9565463,
# bold7-150F:0.959975, bold7-125F:0.9206639, bold7-100F:0.956222

auc$prediction <- rep_len("bold7vsRest1+2", length.out=441)
auc$frames <- rep_len(725, length.out=441)
auc$dataset<- rep_len("train", length.out=441)
write.csv(auc, file="AUC/bold7_AUC_725F_trainData.csv",row.names=FALSE)


 a <- ggplot(auc, aes(x=auc)) 
 AUC = a + geom_histogram(aes(y=..density../0.03), col="black", alpha=.8, binwidth = 0.02, fill="#52CCE6") +
  # geom_density(aes(y=..density../1.5), size = 1, alpha = 0.5) +
   theme_classic() + theme(legend.position="none") +
   labs(x = "AUC", y = "", fill = "" ) +
   theme(axis.title.x = element_text(size=35, face="bold", vjust=-0.45,colour="black",family="Arial")) +
   theme(axis.text.x = element_text(size=35, face="bold", vjust=1,colour="black", family="Arial")) +
   theme(axis.title.y = element_text(size=35, face="bold", vjust=.45,family="Arial")) +
   theme(axis.text.y = element_text(size=35,face="bold", vjust=1,colour="black",family="Arial")) +
   scale_x_continuous(limits = c(0,1),breaks=scales::pretty_breaks(n=2)) + scale_y_continuous(breaks=scales::pretty_breaks(n=2)) +
   geom_vline(data=auc, aes(xintercept=auc_mean), linetype="dashed", size=1, colour="black", lwd=2) 
 # scale_fill_gradient("Count", low = "black", high = "red")
 AUC


# Gradient plot
# a <- ggplot(auc, aes(x=auc)) 
# AUC = a + geom_histogram(aes(y=..density../1.5, fill = ..count..), col="black", alpha=.8, binwidth = 0.01) +
#  # geom_density(aes(y=..density../1.5), size = 1, alpha = 0.5) +
#   theme_classic() + theme(legend.position="none") +
#   labs(x = "", y = "", fill = "" ) +
#   theme(axis.title.x = element_text(size=35, face="bold", vjust=-0.45,colour="black",family="Arial")) +
#   theme(axis.text.x = element_text(size=35, face="bold", vjust=1,colour="black", family="Arial")) +
#   theme(axis.title.y = element_text(size=35, face="bold", vjust=.45,family="Arial")) +
#   theme(axis.text.y = element_text(size=35,face="bold", vjust=1,colour="black",family="Arial")) +
#   scale_x_continuous(limits = c(.75,1),breaks=scales::pretty_breaks(n=2)) + scale_y_continuous(breaks=scales::pretty_breaks(n=2)) +
#   geom_vline(data=auc, aes(xintercept=auc_mean), linetype="dashed", size=1, colour="black", lwd=2) 
# # scale_fill_gradient("Count", low = "black", high = "red")
# AUC

# pdf('OutputROC/AUC_SVM_term2_N125_80perc_all_CV--3e-07-LOOCV-157_train_fittedValues_58iter.pdf')
# AUC
# dev.off()

png("ROC_curves/AUC__bold7-725F-Rest1+2__iter500__term2_N62_80perc_all_CV--1.9e-07-LOOCV-84-LOOCV_train_fittedValues.png", width = 6, height = 4, units = 'in', res = 800)
AUC
dev.off()


# to check the counts
a <- ggplot(auc, aes(x=auc))
AUC_test = a + geom_histogram(aes(y=..count..),position = "identity", alpha = 0.5)  + scale_x_continuous(limits = c(0,1))
AUC_test

#--------------------- Plot with ACC ---------------------------
# it may be skewed if there are more negatives than positives
acc.perf = performance(pred, measure = "acc")
str(acc.perf)

mean.acc = mapply(function(x, y){
  ind = which.max( y )
  acc = y[ind]
  cutoff = x[ind]
  return(c(accuracy= acc, cutoff = cutoff))
}, slot(acc.perf, "x.values"), slot(acc.perf, "y.values"))


mean.acc = as.data.frame(t(mean.acc))
acc = as.data.frame(mean.acc$accuracy)
names(acc)<- c("accuracy")
acc_mean=mean(as.matrix(acc)) 
# bold6-75F:0.8819194, bold6-100F:0.9504194, bold6-125F:0.9475806, bold6-150F:0.9457258, bold6-175F:0.9528548, bold6-200F: 0.9463387, bold6-225F:0.9494839, bold6-250F:0.9489839
# bold7-75F: 0.7906266, bold7-100F: 0.9457903, bold7-125F:0.9205, bold7-150F:0.9454756, bold7-175F:0.9340484, bold7-200F:0.940143, bold7-225:0.9272538, bold7-250F:0.8503057
# bold7-275F 0.6537178, bold7-300F:0.7079005, bold7-325F:0.6454677, bold7-350F:0.6315863, bold7-375F:0.778902, bold7-400F:0.7803274, bold7-425F:0.783, bold7-450F:0.8178226
# bold7-475F:0.8418226, bold7-500F:0.8481129, bold7-525F:0.8608226, bold7-550F:0.8465968, bold7-575F:0.8616935, bold7-600F:0.8558065, bold7-625F:0.8340645, bold7-650F:0.84
# bold7-675F:0.8522808, bold7-700F:0.8450153, bold7-725F:0.8424194, bold7-750F:0.8653548
# Rest1+2 concatenated, bold6: bold6-75F: 0.8083686, bold6-100F:0.9315161, bold6-125F:0.9235645, bold6-150F:0.9323065, bold6-175F:0.9350323, bold6-200F:0.9309194, bold6-225F:0.9344194, bold6-250F:0.9380645
# Rest1+2 concatenated, bold7: bold7-750F: 0.8644839, bold7-725F:0.8521323, bold7-700F:0.8500818, bold7-675F:0.8453725, bold7-650F:0.8495172 bp;d6-625F:0.8272963, bold7-600F:0.8593009,
# bold7-575F:0.8539331, bold7-550F:0.8544589, bold7-525F:0.8448636, bold7-500F:0.8194444,  bold7-475F:0.8109386, bold7-450F:0.7650538, bold7-425F:0.7253548, bold7-400F:0.7326396, bold7-375F:0.7433895
# bold7-350F:0.6166201, bold7-325F:0.6292135, bold7-300F:0.6690806, bold7-275F:0.6180806, bold7-250F:0.8215806, bold7-225F:0.8737527, bold7-200F:0.8919839, bold7-175F:0.9017903
# bold7-150F:0.9217419, bold7-125F:0.8702258, bold7-100F:0.9070102

acc$prediction <- rep_len("bold7vsRest1+2", length.out=441)
acc$frames <- rep_len(725, length.out=441)
acc$dataset<- rep_len("train", length.out=441)
write.csv(acc, file="Accuracy/bold7_ACC_725F_trainData.csv",row.names=FALSE)

acc.cutoff = as.data.frame(mean.acc$cutoff)
names(acc.cutoff)<- c("mean")
acc.cutoff_mean=mean(as.matrix(acc.cutoff)) # -0.09227187

# plot ACC distributions
a <- ggplot(acc, aes(x=accuracy)) 
ACC = a + geom_histogram(aes(y=..density../0.03), col="black", alpha=.8, binwidth = 0.02, fill="#52CCE6") +
  #geom_density(aes(y=..density../1), size = 1, alpha = 0.5) +
  theme_classic() + theme(legend.position="none") +
  labs(x = "Accuracy", y = "", fill = "" ) +
  theme(axis.title.x = element_text(size=35, face="bold", vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=35, face="bold", vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=35, face="bold", vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=35, face="bold", vjust=1,colour="black",family="Arial")) +
  scale_x_continuous(limits = c(0,1),breaks=scales::pretty_breaks(n=2)) + scale_y_continuous(breaks=scales::pretty_breaks(n=2)) +
  geom_vline(data=acc, aes(xintercept=acc_mean), linetype="dashed", size=1, colour="black", lwd=2) 
# scale_fill_gradient("Count", low = "black", high = "red")
ACC

# pdf('ROC_curves/ACC__FD0.20__iter1_term2_N100_80perc_all_CV--1.9e-07-LOOCV-126_train_fittedValues.pdf', width=6, height=4)
# ACC
# dev.off()

png("ROC_curves/ACC_bold7-725F-Rest1+2_trainData__iter500__term2_N62_80perc_all_CV--1.9e-07-LOOCV-84-LOOCV_train_fittedValues.png", width = 6, height = 4, units = 'in', res = 800)
ACC
dev.off()

library(ggplot2)
a <- ggplot(acc, aes(x=accuracy))
ACC_test = a + geom_histogram(aes(y=..count..),position = "identity", alpha = 0.5) + scale_x_continuous(limits = c(0,1))
ACC_test


#--------------------- Calculate Sensitivity & Specificity ---------------------------
# Determine the optimal cutoff: the point that is the closest to the TPR of (1) and FPR of (0)
# perf <- performance(pred, measure = "tpr", x.measure = "fpr")
# plot(perf)
# abline(a=0, b= 1)


opt.cut = function(perf, pred){
  cut.ind = mapply(FUN=function(x, y, p){
    d = (x - 0)^2 + (y-1)^2
    ind = which(d == min(d))
    c(sensitivity = y[ind], specificity = 1-x[ind], 
      cutoff = p[ind])
  }, perf@x.values, perf@y.values, pred@cutoffs)
}
print(opt.cut(perf, pred))
spec_sens = opt.cut(perf , pred)

sens_all = sapply(spec_sens, `[[`, 1)
spec_all = sapply(spec_sens, `[[`, 2)
cutoff_all = sapply(spec_sens, `[[`, 3)


sensitivity <- data.frame(sens_all)
sens_mean=mean(as.matrix(sensitivity)) # bold6-250F:0.9720968

specificity <- data.frame(spec_all)
spec_mean=mean(as.matrix(specificity)) # bold6-250F:0.9237742
spec_sd=sd(as.matrix(specificity)) # 0.017031; only Cortex: 0.01688461

cutoff <- data.frame(cutoff_all)
cutoff_mean=mean(as.matrix(cutoff)) # -0.06772573

#----------------------------- plot sensitivity and specificity
#ss@alpha.values[[1]][which.max(ss@x.values[[1]]+ss@y.values[[1]])]
# [1] -0.1591426 # cutoff that optimizes the hightest sensitivity + specificity is achieved when you predict the positve outcome when the predictive probability exceeds  -0.16
#max(ss@x.values[[1]]+ss@y.values[[1]])
# [1] 1.736 # sensitivty plus specificity value


#---------------------------------------------------------------  
## Test Data
#---------------------------------------------------------------  
library(pROC) # install with install.packages("pROC")
library(rattle)
library(ggplot2)  
library(extrafont)
library(ROCR)

#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/testFitted")
setwd("/Users/ss2569/Desktop/bold7_movie2DM_concatenatedRest/700F_testFitted")
#setwd("/Users/ss2569/Desktop/bold6_movie1TP_concatenatedRest/250F_testFitted")
#setwd("/Users/ss2569/Desktop/bold7_movie2DM/750F_testFitted")
#setwd("/Users/ss2569/Desktop/bold6_movie1TP/250F_testFitted")

file_list1 <- list.files(getwd(), pattern="test_fittedValues")
length(file_list1)
file_list = file_list1[1:500]
#file_list = file_list1
length(file_list)


#fittedValues = NULL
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
    fittedValues<-cbind(fittedValues, temp_dataset)
    rm(temp_dataset)
  }
  
}


# Fitted Values
dim(fittedValues)
svm.predictions = NULL
for (i in 1:length(fittedValues) ) {svm.predictions[[i]] = fittedValues[,i]}

# Labels
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter")
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis_review2/PRIMENET_NI_n84_movie1TP")
#setwd("/Users/ss2569/Desktop/bold6_movie1TP_concatenatedRest")
setwd("/Users/ss2569/Desktop/bold7_movie2DM_concatenatedRest")
#setwd("/Users/ss2569/Desktop/bold6_movie1TP")

testLabels <- read.csv("testLabels.csv", header=FALSE)
labels = do.call("cbind", replicate(434, testLabels, simplify = FALSE))
svm.labels = NULL
for (i in 1:length(labels) ) {svm.labels[[i]] = labels[,i]}

# set up data with the structure expected by the ROCR package
pp <- svm.predictions 
ll <- svm.labels
#pred.svm <- prediction(pp, ll, label.ordering = NULL)
#perf.svm <- performance(pred.svm, 'tpr', 'fpr')
pred<- prediction(pp, ll, label.ordering = NULL)
perf <- performance(pred, "tpr", "fpr")

roc.perf = performance(pred, measure = "tpr", x.measure = "fpr")
plot(roc.perf)

# plot ROC curves from each CV run in grey, with average curve overlaid in red
pdf('ROC_curves/ROC__bold7-700F_TestData__iter500_term2_N16_80perc_all_CV--1.9e-07-LOOCV-84_testDM_fittedValues.pdf')
plot(perf, lty=1, col="black", main="SVMs Separating Rest and Movie \n (Test Dataset (bold7-700F) \n n=16, 500 PRIMENET iter)", cex.lab=1.5, font=8)
plot(perf, avg="vertical", lwd=9, col="#5D847A", plotCI.lwd=2, add=TRUE)
abline(0,1, lty=2, lwd=2)
dev.off()

#--------------------- Plot with AUC ---------------------------
auc.perf = performance(pred, measure = "auc")
auc=unlist(auc.perf@y.values)
auc <- data.frame(auc)
auc_mean=mean(as.matrix(auc)) 
# bold6-75F:0.8941016, bold6-100F:0.9635938, bold6-125F:0.9656797, bold6-150F:0.9733437, bold6-175F:0.9716797, bold6-200F:0.9664844, bold6-225F:0.9652031, bold6-250F:0.9656484

# bold7-75F: 0.7930294, bold7-100F: 0.9708203, bold7-125F:0.9538047, bold7-150F:0.9777734, bold7-175F:0.9756484, bold7-200F:0.9711791, bold7-225F:0.9581301, bold7-250F:0.8921228
# bold7-275F:0.6709899, bold7-300F:0.7446455, bold7-325F:0.6249375, bold7-350F:0.5989696, bold7-375FL0.8270736, bold7-400F:0.8279347, bold7-425F:0.837375, bold7:450F:0.8762656
# bold7-475FL0.894375, bold7-500F:0.9046328, bold7-525F:0.9134375, bold7-550F:0.9023594, bold7-575F:0.9170011, bold7-600F:0.9056953, bold7-625F:0.8905937, bold7-650F:0.8864969
# bold7-650:0.8864969, bold7-675F: 0.896493, bold7-700F:0.8975234, bold7-725F:0.8972734, bold7-750F:0.9087812

# Concatenated Rest1+2, bold6: bold6-250F:0.9517578

# Concatenated Rest1+2, bold7: bold7-750F:0.9131797, bold7-725F:0.9074281, bold7-700:0.8990135, bold7-675F:0.8933408, bold7-650F:0.9008291, bold7-625F:0.8756952, bold7-600F:0.904674,
# bold7-575F:0.9067096, bold7-550F:0.9045295, bold7-525F:0.8985774, bold7-500F:0.8716976, bold7-475F:0.8610858, bold7-450F:0.8064546, bold7-425F:0.7589844, bold7-400F:0.7601731, bold7-375F:0.7757223,
# b0ld7-350F:0.5383192, bold7-325F:0.5565046, bold7-300F:0.6547188, bold7-275F:0.5760078, bold6-250F:0.8616094, bold7-225F:0.9323524, bold7-200F:0.9494687, bold7-175F:0.9622344,
# bold7-150F: 0.9686719, bold7-125F:0.9236016, bold7-100F:0.9530289


auc$prediction <- rep_len("bold7vsRest1+2", length.out=434)
auc$frames <- rep_len(700, length.out=434)
auc$dataset<- rep_len("test", length.out=434)
write.csv(auc, file="AUC/bold7_AUC_700F_testData.csv",row.names=FALSE)

a <- ggplot(auc, aes(x=auc)) 
AUC = a + geom_histogram(aes(y=..density../0.03), col="black", binwidth = 0.02, alpha=.8, fill="#5D847A") +
  theme_classic() + theme(legend.position="none") +
  labs(x = "AUC", y = "", fill = "" ) +
  theme(axis.title.x = element_text(size=35, face="bold", vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=35, face="bold", vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=35, face="bold", vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=35,face="bold", vjust=1,colour="black",family="Arial")) +
  scale_x_continuous(limits = c(0,1),breaks=scales::pretty_breaks(n=2)) + scale_y_continuous(breaks=scales::pretty_breaks(n=2)) +
  geom_vline(data=auc, aes(xintercept=auc_mean), linetype="dashed", size=1, colour="black", lwd=2) 
AUC

png("ROC_Curves/AUC__bold7_700F_testData__iter500_term2_N16_80perc_all_CV--1.9e-07-LOOCV-138_test_fittedValues.png", width = 6, height = 4, units = 'in', res = 800)
AUC
dev.off()

# to check the counts
a <- ggplot(auc, aes(x=auc))
AUC_test = a + geom_histogram(aes(y=..count..),position = "identity", alpha = 0.5) + scale_x_continuous(limits = c(0,1))
AUC_test

#--------------------- Plot with ACC ---------------------------
acc.perf = performance(pred, measure = "acc")
mean.acc = mapply(function(x, y){
  ind = which.max( y )
  acc = y[ind]
  cutoff = x[ind]
  return(c(accuracy= acc, cutoff = cutoff))
}, slot(acc.perf, "x.values"), slot(acc.perf, "y.values"))

mean.acc = as.data.frame(t(mean.acc))
acc = as.data.frame(mean.acc$accuracy)
names(acc)<- c("accuracy")
acc_mean=mean(as.matrix(acc)) 
# bold6-75F:0.8853125, bold6-100F:0.9513125, bold6-125F:0.9475, bold6-150F:0.957625, bold6-175F:0.957875, bold6-200F:0.95175, bold6-225F:0.9505625, bold6-250F:0.9504375

# bold7-75F: 0.7916436, bold7-100F: 0.943, bold7-125F: 0.9314375, bold7-150F:0.9544375, bold7-175F:0.948375, bold7-200F:0.9513524, bold7-225F:0.9338424, bold7-250F:0.8570942
# bold7-275F:0.6913807, bold7-300F:0.7407971, bold7-325F:0.6653125, bold7-350F:0.6473021, bold7-375F:0.8081004, bold7-400F:0.8074682, bold7-425F:0.8125, bold7-450F:0.842125
# bold7-475F:0.862375, bold7-500F:0.8349185, bold7-525F:0.878125, bold7-550F:0.8716875, bold7-575F:0.8823125, bold7-600F:0.872375, bold7-625F:0.858125, bold7-650F:0.8560957
# bold7-700F:0.866, bold7-725F:0.8644375, bold7-750F:  0.8799375, 

# Concatenated Rest1+2, bold6: bold6-75F:0.8043033, bold6-100F:0.9296875, bold6-125F:0.92875, bold5-150F:0.9424375, bold7-175F:0.9421875, bold6-200F:0.9353125, bold6-225F:0.9345, bold6-250F:0.9329375

# Concatenated Rest1+2, bold7: bold7-750F:0.8753125, bold7-725F:0.8684807, bold7-700F:0.8631192, bold7-675F:0.8570685, bold7-650F:0.8623866, bold7-625F:0.838012, bold7-600F:0.8661744,
# bold7-575F:0.8655644, bold7-550F:0.853963, bold7-525F:0.8575241, bold7-500F:0.8385417, bold7-475F:0.8277828, bold7-450F:0.7841518, bold7-425F:0.7505625, bold7-400F:0.7564516, bold7-375F:0.7675577,
# bold7-350F:0.6156184, bold7-325F:0.6266854, bold7-300F:0.68525, bold7-275F:0.6349375, bold7-250F:0.835, bold7-225F:0.8881091, bold7-200F:0.904375, bold7-175F:0.91975,
# bold-150F:0.9366875, bold125F:0.88575, bold7-100F:0.9155353

acc$prediction <- rep_len("bold7vsRest1+2", length.out=434)
acc$frames <- rep_len(700, length.out=434)
acc$dataset<- rep_len("test", length.out=434)
write.csv(acc, file="Accuracy/bold7_ACC_700F_testData.csv",row.names=FALSE)


# plot ACC distribution
a <- ggplot(acc, aes(x=accuracy))
ACC = a + geom_histogram(aes(y=..density../0.03), col="black", alpha=.8, binwidth = 0.02, fill="#5D847A") +
  theme_classic() + theme(legend.position="none") +
  labs(x = "Accuracy", y = "", fill = "" ) +
  theme(axis.title.x = element_text(size=35, face="bold", vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=35, face="bold", vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=35, face="bold", vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=35, face="bold", vjust=1,colour="black",family="Arial")) +
  scale_x_continuous(limits = c(0,1),breaks=scales::pretty_breaks(n=2)) #+ scale_y_continuous(limits = c(0,450), breaks=scales::pretty_breaks(n=2)) +
  geom_vline(data=auc, aes(xintercept=acc_mean), linetype="dashed", size=1, colour="black", lwd=2) 
ACC


# Non-gradient plot
# a <- ggplot(acc, aes(x=mean)) 
# ACC = a + geom_histogram(aes(y=..density../5.4), position = "identity", alpha = 0.5) + 
#   geom_density(aes(y=..density../5.4), size = 1, alpha = 0.5) + 
#   scale_fill_manual(values=c("purple")) + theme_classic() + theme(legend.position="none") +
#   labs(x = "AUC", y = "Count", fill = "" ) +
#   theme(axis.title.x = element_text(size=30, face="bold", vjust=-0.45,colour="black",family="Arial")) +
#   theme(axis.text.x = element_text(size=25, face="bold", vjust=1,colour="black", family="Arial")) +
#   theme(axis.title.y = element_text(size=20, face="bold", vjust=.45,family="Arial")) +
#   theme(axis.text.y = element_text(size=25,face="bold", vjust=1,colour="black",family="Arial")) +
#   scale_x_continuous(limits = c(.55,1),breaks=scales::pretty_breaks(n=2)) + scale_y_continuous(breaks=scales::pretty_breaks(n=2)) +
#   geom_vline(data=auc, aes(xintercept=acc_mean), linetype="dashed", size=1, colour="red", lwd=2) 
# ACC

# pdf('OutputROC/ACC_SVM_term2_N125_80perc_all_CV--3e-07-LOOCV-157_test_fittedValues_58iter.pdf')
# AUC
# dev.off()

png("ROC_Curves/ACC__bold7-700F_TestData__iter500_n16_term2_80perc_all_CV--1.9e-07-LOOCV-84_test_fittedValues.png", width = 6, height = 4, units = 'in', res = 800)
ACC
dev.off()

ACC_test = a + geom_histogram(aes(y=..count..),position = "identity", alpha = 0.5) +  scale_x_continuous(limits = c(0,1))
ACC_test



#--------------------- Calculate Sensitivity & Specificity ---------------------------
# Determine the optimal cutoff: the point that is the closest to the TPR of (1) and FPR of (0)
perf <- performance(pred, measure = "tpr", x.measure = "fpr")
# plot(perf)
# abline(a=0, b= 1)


opt.cut = function(perf, pred){
  cut.ind = mapply(FUN=function(x, y, p){
    d = (x - 0)^2 + (y-1)^2
    ind = which(d == min(d))
    c(sensitivity = y[ind], specificity = 1-x[ind], 
      cutoff = p[ind])
  }, perf@x.values, perf@y.values, pred@cutoffs)
}
#print(opt.cut(perf , pred))
spec_sens = opt.cut(perf , pred)

sens_all = sapply(spec_sens, `[[`, 1)
spec_all = sapply(spec_sens, `[[`, 2)
cutoff_all = sapply(spec_sens, `[[`, 3)

sensitivity <- data.frame(sens_all)
sens_mean=mean(as.matrix(sensitivity)) # bold6-250F:0.965125

specificity <- data.frame(spec_all)
spec_mean=mean(as.matrix(specificity)) # 0.8897569; onlyCortex: 0.8913057
spec_sd=sd(as.matrix(specificity)) # 0.0460634; onlyCortex: 0.04637442

cutoff <- data.frame(cutoff_all)
cutoff_mean=mean(as.matrix(cutoff)) # 0.03553143



#---------------------------------------------------------------  
## Test 2 Data
#---------------------------------------------------------------  

library(pROC) # install with install.packages("pROC")
library(rattle)
library(ggplot2)  
library(extrafont)
library(ROCR)

#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/testFitted")
setwd("/Users/ss2569/Desktop/PRIMENET_NI_N78_movie1TP/testFitted2")
#setwd("/Users/ss2569/Desktop/PRIMENET_NI_N84_movie2DM/testFitted_differentMovie")
#setwd("/Users/ss2569/Desktop/PRIMENET_NI_n84_movie1TP/testFitted_differentMovie")


file_list1 <- list.files(getwd())
length(file_list1)
file_list = file_list1[1:500]
#file_list = file_list1
length(file_list)

#fittedValues = NULL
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
    fittedValues<-cbind(fittedValues, temp_dataset)
    rm(temp_dataset)
  }
  
}


# Fitted Values
dim(fittedValues)
svm.predictions = NULL
for (i in 1:length(fittedValues) ) {svm.predictions[[i]] = fittedValues[,i]}

# Labels
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter")
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis_review2/PRIMENET_NI_n84_movie1TP")
setwd("/Users/ss2569/Desktop/bold7_movie2DM")


testLabels <- read.csv("testLabels.csv", header=FALSE)
labels = do.call("cbind", replicate(500, testLabels, simplify = FALSE))
svm.labels = NULL
for (i in 1:length(labels) ) {svm.labels[[i]] = labels[,i]}

# set up data with the structure expected by the ROCR package
pp <- svm.predictions 
ll <- svm.labels
#pred.svm <- prediction(pp, ll, label.ordering = NULL)
#perf.svm <- performance(pred.svm, 'tpr', 'fpr')
pred<- prediction(pp, ll, label.ordering = NULL)
perf <- performance(pred, "tpr", "fpr")

roc.perf = performance(pred, measure = "tpr", x.measure = "fpr")
plot(roc.perf)

# plot ROC curves from each CV run in grey, with average curve overlaid in red
pdf('ROC_curves/ROC-SVM_Test2_bold7-750F_DifferentMovie_Results_iter500_model2_term2_N17_80perc_all_CV--1.9e-07-LOOCV-84_fittedValues.pdf')
plot(perf, lty=1, col="black", main="SVMs Separating Movie and Rest \n (Test2 Dataset, bold7-750F, 500 PRIMENET iter)", cex.lab=1.5, font=8)
plot(perf, avg="vertical", lwd=9, col="#5D847A", plotCI.lwd=2, add=TRUE)
abline(0,1, lty=2, lwd=2)
dev.off()

#--------------------- Plot with AUC ---------------------------
auc.perf = performance(pred, measure = "auc")
auc=unlist(auc.perf@y.values)
auc <- data.frame(auc)
auc_mean=mean(as.matrix(auc)) # movie DM: 0.9305937

a <- ggplot(auc, aes(x=auc)) 
AUC = a + geom_histogram(aes(y=..density../0.03), col="black", binwidth = 0.02, alpha=.8, fill="#5D847A") +
  theme_classic() + theme(legend.position="none") +
  labs(x = "AUC", y = "", fill = "" ) +
  theme(axis.title.x = element_text(size=35, face="bold", vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=35, face="bold", vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=35, face="bold", vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=35,face="bold", vjust=1,colour="black",family="Arial")) +
  scale_x_continuous(limits = c(0,1),breaks=scales::pretty_breaks(n=2)) + scale_y_continuous(breaks=scales::pretty_breaks(n=2)) +
  geom_vline(data=auc, aes(xintercept=auc_mean), linetype="dashed", size=1, colour="black", lwd=2) 
AUC

# pdf('OutputROC/AUC_SVM_term2_N125_80perc_all_CV--3e-07-LOOCV-157_test_fittedValues_58iter.pdf')
# AUC
# dev.off()
png("ROC_curves/AUC_SVM_testData2_DifferentMovie_term2_iter963_N17_trained-MovieDM_80perc_all_CV--3e-07-LOOCV-84_test_fittedValues.png", width = 6, height = 4, units = 'in', res = 800)
AUC
dev.off()

# to check the counts
a <- ggplot(auc, aes(x=auc))
AUC_test = a + geom_histogram(aes(y=..count..),position = "identity", alpha = 0.5) + scale_x_continuous(limits = c(0,1))
AUC_test

#--------------------- Plot with ACC ---------------------------
acc.perf = performance(pred, measure = "acc")
mean.acc = mapply(function(x, y){
  ind = which.max( y )
  acc = y[ind]
  cutoff = x[ind]
  return(c(accuracy= acc, cutoff = cutoff))
}, slot(acc.perf, "x.values"), slot(acc.perf, "y.values"))

mean.acc = as.data.frame(t(mean.acc))
acc = as.data.frame(mean.acc$accuracy)
names(acc)<- c("mean")
acc_mean=mean(as.matrix(acc)) # movie DM: 0.8954375

# plot ACC distribution
a <- ggplot(acc, aes(x=mean))
ACC = a + geom_histogram(aes(y=..density../0.03), col="black", alpha=.8, binwidth = 0.02, fill="#5D847A") +
  theme_classic() + theme(legend.position="none") +
  labs(x = "Accuracy", y = "", fill = "" ) +
  theme(axis.title.x = element_text(size=35, face="bold", vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=35, face="bold", vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=35, face="bold", vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=35, face="bold", vjust=1,colour="black",family="Arial")) +
  scale_x_continuous(limits = c(0,1),breaks=scales::pretty_breaks(n=2)) + scale_y_continuous(breaks=scales::pretty_breaks(n=2)) +
  geom_vline(data=auc, aes(xintercept=acc_mean), linetype="dashed", size=1, colour="black", lwd=2) 
ACC



# Non-gradient plot
# a <- ggplot(acc, aes(x=mean)) 
# ACC = a + geom_histogram(aes(y=..density../5.4), position = "identity", alpha = 0.5) + 
#   geom_density(aes(y=..density../5.4), size = 1, alpha = 0.5) + 
#   scale_fill_manual(values=c("purple")) + theme_classic() + theme(legend.position="none") +
#   labs(x = "AUC", y = "Count", fill = "" ) +
#   theme(axis.title.x = element_text(size=30, face="bold", vjust=-0.45,colour="black",family="Arial")) +
#   theme(axis.text.x = element_text(size=25, face="bold", vjust=1,colour="black", family="Arial")) +
#   theme(axis.title.y = element_text(size=20, face="bold", vjust=.45,family="Arial")) +
#   theme(axis.text.y = element_text(size=25,face="bold", vjust=1,colour="black",family="Arial")) +
#   scale_x_continuous(limits = c(.55,1),breaks=scales::pretty_breaks(n=2)) + scale_y_continuous(breaks=scales::pretty_breaks(n=2)) +
#   geom_vline(data=auc, aes(xintercept=acc_mean), linetype="dashed", size=1, colour="red", lwd=2) 
# ACC

# pdf('OutputROC/ACC_SVM_term2_N125_80perc_all_CV--3e-07-LOOCV-157_test_fittedValues_58iter.pdf')
# AUC
# dev.off()

png("ROC_curves/ACC_SVM_DifferentMovie-TestData2_term2_N17_80perc_all_CV--3e-07-LOOCV-84_test_fittedValues.png", width = 6, height = 4, units = 'in', res = 800)
ACC
dev.off()

a <- ggplot(acc, aes(x=mean))
ACC_test = a + geom_histogram(aes(y=..count..),position = "identity", alpha = 0.5) +  scale_x_continuous(limits = c(0,1))
ACC_test



#--------------------- Calculate Sensitivity & Specificity ---------------------------
# Determine the optimal cutoff: the point that is the closest to the TPR of (1) and FPR of (0)
perf <- performance(pred, measure = "tpr", x.measure = "fpr")
# plot(perf)
# abline(a=0, b= 1)


opt.cut = function(perf, pred){
  cut.ind = mapply(FUN=function(x, y, p){
    d = (x - 0)^2 + (y-1)^2
    ind = which(d == min(d))
    c(sensitivity = y[ind], specificity = 1-x[ind], 
      cutoff = p[ind])
  }, perf@x.values, perf@y.values, pred@cutoffs)
}
#print(opt.cut(perf , pred))
spec_sens = opt.cut(perf , pred)

sens_all = sapply(spec_sens, `[[`, 1)
spec_all = sapply(spec_sens, `[[`, 2)
cutoff_all = sapply(spec_sens, `[[`, 3)


sensitivity <- data.frame(sens_all)
sens_mean=mean(as.matrix(sensitivity)) #  0.8860453

specificity <- data.frame(spec_all)
spec_mean=mean(as.matrix(specificity)) # 0.8897569
spec_sd=sd(as.matrix(specificity)) # 0.0460634


cutoff <- data.frame(cutoff_all)
cutoff_mean=mean(as.matrix(cutoff)) # 0.03553143



#---------------------------------------------------------------
#------ Single Iteration - SVM Performance - BC pvalue ---------
#--------------------------------------------------------------- 
library(pROC) # install with install.packages("pROC")
library(rattle)
library(ggplot2)  
library(extrafont)
library(ROCR)

## Train Data
#---------------------------------------------------------------  
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1iter/full_fmat_untresholded___N125_80perc_all/pvalueSweep_FINAL")
svm.predictions <- read.csv("iter1__term2_N125_80perc_all_CV--1.9e-07-LOOCV-157__train_fittedValues.csv", header=TRUE)
# Predictions
pp = svm.predictions$x

# Labels
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter")
ll <- read.csv("trainLabels.csv", header=FALSE)

# set up data with the structure expected by the ROCR package
pred<- prediction(pp, ll, label.ordering = NULL)
perf <- performance(pred, "tpr", "fpr")

# plot ROC curves from each CV run in grey, with average curve overlaid in red
#pdf('outputROC/ROC_SVM_term2_N125_80perc_all_CV--3e-07-LOOCV-157_train_fittedValues_1045iter.pdf')
plot(perf, lty=1, col="black", main="SVMs Separating Movie and Rest \n (Train Dataset n=125, 1045 PRIMENET iter)", cex.lab=1.5, font=8)
#plot(perf, avg="vertical", lwd=9, col="#52CCE6", plotCI.lwd=2, add=TRUE)
abline(0,1, lty=2, lwd=2)
#dev.off()

#--------------------- Calculate AUC ---------------------------
#  Note, there is no “one” cutoff for AUC, as it measures the performance over all cutoffs.
auc.perf = performance(pred, measure = "auc")
auc.perf@y.values
# 0.906624

#--------------------- Calculate ACC ---------------------------
acc.perf = performance(pred, measure = "acc")
plot(acc.perf)

ind = which.max( slot(acc.perf, "y.values")[[1]] )
acc = slot(acc.perf, "y.values")[[1]][ind]
cutoff = slot(acc.perf, "x.values")[[1]][ind]
print(c(accuracy= acc, cutoff = cutoff))

# 0.87200000 -0.05089722 

#--------------------- Calculate Sensitivity & Specificity ---------------------------
# Determine the optimal cutoff: the point that is the closest to the TPR of (1) and FPR of (0)
opt.cut = function(perf, pred){
  cut.ind = mapply(FUN=function(x, y, p){
    d = (x - 0)^2 + (y-1)^2
    ind = which(d == min(d))
    c(sensitivity = y[[ind]], specificity = 1-x[[ind]], 
      cutoff = p[[ind]])
  }, perf@x.values, perf@y.values, pred@cutoffs)
}
spec_sens = opt.cut(perf , pred)

# sensitivity  0.88000000
# specificity  0.86400000
# cutoff      -0.05089722




# -------- OLDER CODE --------

# #---------------------------------------------------------------
# #---------- Rainbow Plot with Multiple ROC Curves --------------
# #---------------------------------------------------------------
# # We are using the train results becuase the test dataset is only 20% of the sample
# setwd("/Users/ss2569/Desktop/Desktop_folders/old_iterations_single/full_fmat_untresholded___N125_80perc_all/pvalueSweep")
# file_names = NULL
# file_names = list.files(getwd())
# file_names = file_names[grepl("train_fittedValues",file_names)]
# file_names = file_names[grepl("term2",file_names)]
# file_names
# length(file_names)
# 
# 
# for (file in file_names){
#   
#   # if the merged dataset doesn't exist, create it
#   if (!exists("fittedValues")){
#     fittedValues <- read.csv(file, header=TRUE)
#     fittedValues <- fittedValues[ -c(1) ]
#   }
#   
#   # if the merged dataset does exist, append to it
#   else {
#     temp_dataset <-read.csv(file, header=TRUE)
#     temp_dataset <- temp_dataset[ -c(1) ]
#     fittedValues<-cbind(fittedValues, temp_dataset)
#     rm(temp_dataset)
#   }
#   
# }
# 
# dim(fittedValues)
# colnames(fittedValues) <- c("CV0.0001003", "CV0.0001503", "CV0.0002003", "CV0.0002503", "CV0.0003003", "CV0.0003503", "CV0.0004003", "CV0.0004503", 
#                             "CV0.0005003", "CV0.0005503", "CV0.0006003", "CV0.0006503", "CV0.0007003", "CV0.0007503", "CV0.0008003", "CV0.0008503", 
#                             "CV0.0009003", "CV0.0009503", "CV0.001", "CV0.002", "CV0.003", "CV0.004", "CV0.005", "CV0.006", "CV0.007", "CV0.008", 
#                             "CV0.009", "CV0.01", "CV0.011", "CV0.012", "CV0.013", "CV0.014", "CV0.015", "CV0.016", "CV0.017", "CV0.018", "CV0.019", 
#                             "CV0.02", "CV0.021", "CV0.022", "CV0.023", "CV0.024", "CV0.025", "CV0.026", "CV0.027", "CV0.028", "CV0.029", "CV0.03", 
#                             "CV0.031", "CV0.032", "CV0.033", "CV0.034", "CV0.035", "CV0.036", "CV0.037", "CV0.038", "CV0.039", "CV0.04-", "CV0.041", 
#                             "CV0.042", "CV0.043", "CV0.044", "CV0.045", "CV0.046", "CV0.047", "CV0.048", "CV0.049", "CV0.05-", "CV3e-07", "CV3e-08",
#                             "CV3e-09", "CV5.03e" )
# 
# head(fittedValues)
# setwd("/Users/ss2569/Desktop/Desktop_folders/old_iterations_single/full_fmat_untresholded___N125_80perc_all")
# testLabels <- read.csv("test_labels.csv", header=FALSE)
# testLabels <- as.numeric(testLabels$V1)
# colours_for_ROC_curves<-rainbow(n=70)
# 
# library("pROC")
# par(pty = "s")
# roc_both <- plot(roc(predictor=fittedValues[,1],response = testLabels), col = colours_for_ROC_curves[1], legacy.axes=TRUE,lwd=1) # 0.0001003 
# 
# for(i in 2:ncol(fittedValues)){
#   roc_both <- plot(roc(predictor=fittedValues[,i],response = testLabels), col = colours_for_ROC_curves[i], add=TRUE,lwd=1)
# }
# par(pty = "s")
# 
# # seq(from = 0.0000003, to = 0.001,  by =0.00005) 
# # [1] 0.0000003 0.0000503 0.0001003 0.0001503 0.0002003 0.0002503 0.0003003
# # [8] 0.0003503 0.0004003 0.0004503 0.0005003 0.0005503 0.0006003 0.0006503
# # [15] 0.0007003 0.0007503 0.0008003 0.0008503 0.0009003 0.0009503
# # seq(from = 0.001, to = 0.05,  by =0.001) 
# # [1] 0.001 0.002 0.003 0.004 0.005 0.006 0.007 0.008 0.009 0.010 0.011 0.012
# # [13] 0.013 0.014 0.015 0.016 0.017 0.018 0.019 0.020 0.021 0.022 0.023 0.024
# # [25] 0.025 0.026 0.027 0.028 0.029 0.030 0.031 0.032 0.033 0.034 0.035 0.036
# # [37] 0.037 0.038 0.039 0.040 0.041 0.042 0.043 0.044 0.045 0.046 0.047 0.048
# # [49] 0.049 0.050
# 
# 
# par(pty = "s")
# pdf('plot_pvalueSweep_iter1__term2_N125_80perc_all_CV--LOOCV-157__train_fittedValues.csv.pdf')
# roc_both <- plot(roc(predictor=fittedValues[,69],response = testLabels), col = colours_for_ROC_curves[1], legacy.axes=TRUE,lwd=2)  #3e-07
# roc_both <- plot(roc(predictor=fittedValues[,70],response = testLabels), col = colours_for_ROC_curves[1], add=TRUE,lwd=2)  #3e-08
# roc_both <- plot(roc(predictor=fittedValues[,71],response = testLabels), col = colours_for_ROC_curves[2], add=TRUE,lwd=2)  #3e-09
# roc_both <- plot(roc(predictor=fittedValues[,72],response = testLabels), col = colours_for_ROC_curves[2], add=TRUE,lwd=2)  #5.03e-05
# roc_both <- plot(roc(predictor=fittedValues[,1],response = testLabels), col = colours_for_ROC_curves[3], add=TRUE,lwd=2) #0.0001003 
# roc_both <- plot(roc(predictor=fittedValues[,2],response = testLabels), col = colours_for_ROC_curves[3], add=TRUE,lwd=2)  #0.0001503
# roc_both <- plot(roc(predictor=fittedValues[,3],response = testLabels), col = colours_for_ROC_curves[4], add=TRUE,lwd=2)  #0.0002003
# roc_both <- plot(roc(predictor=fittedValues[,4],response = testLabels), col = colours_for_ROC_curves[4], add=TRUE,lwd=2)  #0.0002503
# roc_both <- plot(roc(predictor=fittedValues[,5],response = testLabels), col = colours_for_ROC_curves[5], add=TRUE,lwd=2)  #0.0003003
# roc_both <- plot(roc(predictor=fittedValues[,6],response = testLabels), col = colours_for_ROC_curves[6], add=TRUE,lwd=2)  #0.0003503
# roc_both <- plot(roc(predictor=fittedValues[,7],response = testLabels), col = colours_for_ROC_curves[7], add=TRUE,lwd=2)  #0.0004003
# roc_both <- plot(roc(predictor=fittedValues[,8],response = testLabels), col = colours_for_ROC_curves[8], add=TRUE,lwd=2)  #0.0004503
# roc_both <- plot(roc(predictor=fittedValues[,9],response = testLabels), col = colours_for_ROC_curves[9], add=TRUE,lwd=2)  #0.0005003
# roc_both <- plot(roc(predictor=fittedValues[,10],response = testLabels), col = colours_for_ROC_curves[10], add=TRUE,lwd=2) #0.0005503
# roc_both <- plot(roc(predictor=fittedValues[,11],response = testLabels), col = colours_for_ROC_curves[11], add=TRUE,lwd=2) #0.0006003
# roc_both <- plot(roc(predictor=fittedValues[,12],response = testLabels), col = colours_for_ROC_curves[12], add=TRUE,lwd=2) #0.0006503
# roc_both <- plot(roc(predictor=fittedValues[,13],response = testLabels), col = colours_for_ROC_curves[13], add=TRUE,lwd=2) #0.0007003
# roc_both <- plot(roc(predictor=fittedValues[,14],response = testLabels), col = colours_for_ROC_curves[14], add=TRUE,lwd=2) #0.0007503
# roc_both <- plot(roc(predictor=fittedValues[,15],response = testLabels), col = colours_for_ROC_curves[15], add=TRUE,lwd=2) #0.0008003
# roc_both <- plot(roc(predictor=fittedValues[,16],response = testLabels), col = colours_for_ROC_curves[16], add=TRUE,lwd=2) #0.0008503
# roc_both <- plot(roc(predictor=fittedValues[,17],response = testLabels), col = colours_for_ROC_curves[17], add=TRUE,lwd=2) #0.0009003
# roc_both <- plot(roc(predictor=fittedValues[,18],response = testLabels), col = colours_for_ROC_curves[18], add=TRUE,lwd=2) # 0.0009503 #
# roc_both <- plot(roc(predictor=fittedValues[,19],response = testLabels), col = colours_for_ROC_curves[19], add=TRUE,lwd=2)  #0.001
# roc_both <- plot(roc(predictor=fittedValues[,20],response = testLabels), col = colours_for_ROC_curves[20], add=TRUE,lwd=2)  #0.002
# roc_both <- plot(roc(predictor=fittedValues[,21],response = testLabels), col = colours_for_ROC_curves[21], add=TRUE,lwd=2)  #0.003
# roc_both <- plot(roc(predictor=fittedValues[,22],response = testLabels), col = colours_for_ROC_curves[22], add=TRUE,lwd=2)  #0.004
# roc_both <- plot(roc(predictor=fittedValues[,23],response = testLabels), col = colours_for_ROC_curves[23], add=TRUE,lwd=2)  #0.005
# roc_both <- plot(roc(predictor=fittedValues[,24],response = testLabels), col = colours_for_ROC_curves[24], add=TRUE,lwd=2)  #0.006
# roc_both <- plot(roc(predictor=fittedValues[,25],response = testLabels), col = colours_for_ROC_curves[25], add=TRUE,lwd=2)  #0.007
# roc_both <- plot(roc(predictor=fittedValues[,26],response = testLabels), col = colours_for_ROC_curves[26], add=TRUE,lwd=2)  #0.008
# roc_both <- plot(roc(predictor=fittedValues[,27],response = testLabels), col = colours_for_ROC_curves[27], add=TRUE,lwd=2)  #0.009
# roc_both <- plot(roc(predictor=fittedValues[,28],response = testLabels), col = colours_for_ROC_curves[28], add=TRUE,lwd=2)  #0.01-
# roc_both <- plot(roc(predictor=fittedValues[,29],response = testLabels), col = colours_for_ROC_curves[29], add=TRUE,lwd=2)  #0.011
# roc_both <- plot(roc(predictor=fittedValues[,30],response = testLabels), col = colours_for_ROC_curves[30], add=TRUE,lwd=2)  #0.012
# roc_both <- plot(roc(predictor=fittedValues[,31],response = testLabels), col = colours_for_ROC_curves[31], add=TRUE,lwd=2)  #0.013
# roc_both <- plot(roc(predictor=fittedValues[,32],response = testLabels), col = colours_for_ROC_curves[32], add=TRUE,lwd=2)  #0.014
# roc_both <- plot(roc(predictor=fittedValues[,33],response = testLabels), col = colours_for_ROC_curves[33], add=TRUE,lwd=2)  #0.015
# roc_both <- plot(roc(predictor=fittedValues[,34],response = testLabels), col = colours_for_ROC_curves[34], add=TRUE,lwd=2)  #0.016
# roc_both <- plot(roc(predictor=fittedValues[,35],response = testLabels), col = colours_for_ROC_curves[35], add=TRUE,lwd=2)  #0.017
# roc_both <- plot(roc(predictor=fittedValues[,36],response = testLabels), col = colours_for_ROC_curves[36], add=TRUE,lwd=2)  #0.018
# roc_both <- plot(roc(predictor=fittedValues[,37],response = testLabels), col = colours_for_ROC_curves[37], add=TRUE,lwd=2)  #0.019
# roc_both <- plot(roc(predictor=fittedValues[,38],response = testLabels), col = colours_for_ROC_curves[38], add=TRUE,lwd=2)  #0.02-
# roc_both <- plot(roc(predictor=fittedValues[,39],response = testLabels), col = colours_for_ROC_curves[39], add=TRUE,lwd=2)  #0.021
# roc_both <- plot(roc(predictor=fittedValues[,40],response = testLabels), col = colours_for_ROC_curves[40], add=TRUE,lwd=2)  #0.022
# roc_both <- plot(roc(predictor=fittedValues[,41],response = testLabels), col = colours_for_ROC_curves[41], add=TRUE,lwd=2)  #0.023
# roc_both <- plot(roc(predictor=fittedValues[,42],response = testLabels), col = colours_for_ROC_curves[42], add=TRUE,lwd=2)  #0.024
# roc_both <- plot(roc(predictor=fittedValues[,43],response = testLabels), col = colours_for_ROC_curves[43], add=TRUE,lwd=2)  #0.025
# roc_both <- plot(roc(predictor=fittedValues[,44],response = testLabels), col = colours_for_ROC_curves[44], add=TRUE,lwd=2)  #0.026
# roc_both <- plot(roc(predictor=fittedValues[,45],response = testLabels), col = colours_for_ROC_curves[45], add=TRUE,lwd=2)  #0.027
# roc_both <- plot(roc(predictor=fittedValues[,46],response = testLabels), col = colours_for_ROC_curves[46], add=TRUE,lwd=2)  #0.028
# roc_both <- plot(roc(predictor=fittedValues[,47],response = testLabels), col = colours_for_ROC_curves[47], add=TRUE,lwd=2)  #0.029
# roc_both <- plot(roc(predictor=fittedValues[,48],response = testLabels), col = colours_for_ROC_curves[48], add=TRUE,lwd=2)  #0.03-
# roc_both <- plot(roc(predictor=fittedValues[,49],response = testLabels), col = colours_for_ROC_curves[49], add=TRUE,lwd=2)  #0.031
# roc_both <- plot(roc(predictor=fittedValues[,50],response = testLabels), col = colours_for_ROC_curves[50], add=TRUE,lwd=2)  #0.032
# roc_both <- plot(roc(predictor=fittedValues[,51],response = testLabels), col = colours_for_ROC_curves[51], add=TRUE,lwd=2)  #0.033
# roc_both <- plot(roc(predictor=fittedValues[,52],response = testLabels), col = colours_for_ROC_curves[52], add=TRUE,lwd=2)  #0.034
# roc_both <- plot(roc(predictor=fittedValues[,53],response = testLabels), col = colours_for_ROC_curves[53], add=TRUE,lwd=2)  #0.035
# roc_both <- plot(roc(predictor=fittedValues[,54],response = testLabels), col = colours_for_ROC_curves[54], add=TRUE,lwd=2)  #0.036
# roc_both <- plot(roc(predictor=fittedValues[,55],response = testLabels), col = colours_for_ROC_curves[55], add=TRUE,lwd=2)  #0.037
# roc_both <- plot(roc(predictor=fittedValues[,56],response = testLabels), col = colours_for_ROC_curves[56], add=TRUE,lwd=2)  #0.038
# roc_both <- plot(roc(predictor=fittedValues[,57],response = testLabels), col = colours_for_ROC_curves[57], add=TRUE,lwd=2)  #0.039
# roc_both <- plot(roc(predictor=fittedValues[,58],response = testLabels), col = colours_for_ROC_curves[58], add=TRUE,lwd=2)  #0.04-
# roc_both <- plot(roc(predictor=fittedValues[,59],response = testLabels), col = colours_for_ROC_curves[59], add=TRUE,lwd=2)  #0.041
# roc_both <- plot(roc(predictor=fittedValues[,60],response = testLabels), col = colours_for_ROC_curves[60], add=TRUE,lwd=2)  #0.042
# roc_both <- plot(roc(predictor=fittedValues[,61],response = testLabels), col = colours_for_ROC_curves[61], add=TRUE,lwd=2)  #0.043
# roc_both <- plot(roc(predictor=fittedValues[,62],response = testLabels), col = colours_for_ROC_curves[62], add=TRUE,lwd=2)  #0.044
# roc_both <- plot(roc(predictor=fittedValues[,63],response = testLabels), col = colours_for_ROC_curves[63], add=TRUE,lwd=2)  #0.045
# roc_both <- plot(roc(predictor=fittedValues[,64],response = testLabels), col = colours_for_ROC_curves[64], add=TRUE,lwd=2)  #0.046
# roc_both <- plot(roc(predictor=fittedValues[,65],response = testLabels), col = colours_for_ROC_curves[65], add=TRUE,lwd=2)  #0.047
# roc_both <- plot(roc(predictor=fittedValues[,66],response = testLabels), col = colours_for_ROC_curves[66], add=TRUE,lwd=2)  #0.048
# roc_both <- plot(roc(predictor=fittedValues[,67],response = testLabels), col = colours_for_ROC_curves[67], add=TRUE,lwd=2)  #0.049
# roc_both <- plot(roc(predictor=fittedValues[,68],response = testLabels), col = colours_for_ROC_curves[68], add=TRUE,lwd=2)  #0.05-
# dev.off()
# par(pty = "s")
# 


#---------------------------------

