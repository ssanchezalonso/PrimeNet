# ---- This code will consider iterations as random effects
setwd("/Users/ss2569/Desktop/modelsComparison")
model1 <- read.csv("bold6_ACC_movie1TP_rest1_250F_testData.csv", header=TRUE)
model2 <- read.csv("bold6_ACC_movie1TP_Rest1+2_250F_testData.csv", header=TRUE)
model3 <- read.csv("bold7_ACC_movie1DM_Rest1_750F_testData.csv", header=TRUE)
model4 <- read.csv("bold7_ACC_movie1DM_Rest1+2_750F_testData.csv", header=TRUE)

head(model1)
nrow(model1)
model1$iteration <- c(1:500)
model1$movie<- rep("movie1TP", each = 500)
model1$rest<- rep("rest1", each = 500)

head(model2)
nrow(model2)
model2$iteration <- c(1:500)
model2$movie<- rep("movie1TP", each = 500)
model2$rest<- rep("rest1+2", each = 500)


head(model3)
nrow(model3)
model3$iteration <- c(1:500)
model3$movie<- rep("movie2DM", each = 500)
model3$rest<- rep("rest1", each = 500)


head(model4)
nrow(model4)
model4$iteration <- c(1:500)
model4$movie<- rep("movie2DM", each = 500)
model4$rest<- rep("rest1+2", each = 500)


df <- rbind(model1, model2, model3, model4)
df$iteration <- as.factor(df$iteration)
df$movie <- as.factor(df$movie)
df$rest <- as.factor(df$rest)
write.table(df, paste0("modelComparison_table", ".csv"), row.names=FALSE, col.names=TRUE, sep=",")



setwd("/Users/ss2569/Desktop/modelsComparison")
df <- read.csv("modelComparison_table.csv", header=TRUE)
head(df)
tail(df)
sapply(df, class)

library(nlme)
fit <- lme(accuracy~movie*rest, random=~1|iteration, data=df, control=(msMaxIter=1000))
anova(fit)
# numDF denDF  F-value p-value
# (Intercept)     1  1497 896527.8  <.0001
# movie           1  1497   1172.9  <.0001
# rest            1  1497     35.0  <.0001
# movie:rest      1  1497     11.8   6e-04

levels(df$movie)
df.movieTP <- df[ which(df$movie=='movie1TP'),]
df.movieDM <- df[ which(df$movie=='movie2DM'),]

fit.movieTP <- lme(accuracy~rest, random=~1|iteration, data=df.movieTP, control=(msMaxIter=1000))
anova(fit.movieTP)
#                numDF denDF  F-value p-value
# (Intercept)     1   499 613948.4  <.0001
# rest            1   499     54.8  <.0001

fit.movieDM <- lme(accuracy~rest, random=~1|iteration, data=df.movieDM, control=(msMaxIter=1000))
anova(fit.movieDM)
# numDF denDF  F-value p-value
# (Intercept)     1   499 359768.7  <.0001
# rest            1   499      2.5  0.1122

# -- Visualizations and summary stats

library("ggpubr")
ggboxplot(df, x = "prediction", y = "accuracy", color = "prediction",
          palette = c("#85C1E9", "#2874A6", "#73C6B6", "#117A65"))

# Box plot with two factor variables
levels(df$prediction)
levels(df$prediction) <- c("MovieTP_Rest1","MovieTP_Rest1+2","MovieDM_Rest1", "MovieDM_Rest1+2")

p <- boxplot(accuracy ~ prediction, data=df, frame = FALSE, 
        col = c("#FF525C", "#CA1B23", "#ADCDF9", "#3C83CC"), ylab="Accuracy")

library(psych)
describeBy(df,df$prediction) 


# ---- The code below is to take into account subjects as random effects
# ---------------------------------------------------------------
# --------- Testing Data: Merge behavior & predictions ----------
 #--------------------------------------------------------------
 # In SVM: rest = 1, movie = 2
 #setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+predictions_training")
 #setwd("/Users/ss2569/Desktop/PRIMENET_NeuroImage_onlyCortex/train_data+pred")
 setwd("/Users/ss2569/Desktop/movie-rest_modelsComparison/movie1TP_Rest1/data+pred")
 
 file_list <- list.files(getwd(),  pattern="test_predictions")
 head(file_list)
 length(file_list)
 
 iter.names = c("0027625870", "0941927761", "0178715962", "0192161157", "0203906585", "0212623575", "0218206001", "0306904831", "0308736149", "0317003575",
                "0318695761", "0321373669", "0369466129", "0417504078", "0421412647", "0448495327", "0463845546", "0465028522", "0596309511", "0596777564",
                "0659954470", "0677236497", "0904506675", "0016962716", "0046958394", "0078890697", "0079357865", "0163743707", "0169620490", "0171040439",
                "0185088104", "0188882234", "0201876297", "0201988577", "0204462322", "0204532389", "0238723152", "0294126099", "0300497748", "0300626009",
                "0300904853", "0300947656", "0301075654", "0305502946", "0318355571", "0320008383", "0322592612", "0326532199", "0334366973", "0334775469",
                "0350493570", "0351048533", "0370913702", "0373227078", "0377157777", "0383434601", "0384287943", "0392779481", "0394269058", "0401887234",
                "0406119867", "0407532907", "0408941138", "0411509570", "0422985820", "0424901264", "0427153176", "0538780361", "0640216636", "0654661141",
                "0669673985", "0678475370", "0683327385", "0688059254", "0691037201", "0694035670", "0727690191", "0733000000", "0734489325", "0742198136",
                "0742746365", "0763633811", "0771614049", "0791631308", "0802707410", "0864001075", "0866492189", "0867161040", "0887362232", "0895817300",
                "0935350386", "0950140444", "0993128879", "0080390382", "0081915484", "0159334620", "0280453858", "0284973110", "0289370219", "0303968355",
                "0308182239", "0312207978", "0320286451", "0328117729", "0329040709", "0337111604", "0347132822", "0349044821", "0358103659", "0358538012",
                "0367307153", "0370577440", "0371402426", "0372194910", "0379975297", "0404381826", "0405091617", "0407964721", "0430093901", "0451246490",
                "0467423809", "0468958096", "0470809559", "0472186662", "0474316459", "0479610924", "0482779412", "0484217763", "0484365464", "0485561334",
                "0485993676", "0486417764", "0487124956", "0490098223", "0490461186", "0495906538", "0496726166", "0496959211", "0497208747", "0498269507",
                "0498670215", "0500697839", "0507126005", "0508012295", "0509492544", "0509514498", "0514013962", "0515991345", "0519495493", "0524058830",
                "0559469228", "0560917875", "0563825025", "0579902645", "0603639415", "0606431732", "0606607534", "0621829280", "0624505952", "0681712659",
                "0682804037", "0682848258", "0684031119", "0684362579", "0684866296", "0717797260", "0781492936", "0784055558", "0869888513", "0929776278",
                "0940910687", "0023497544", "0087550240", "0177615152", "0184254000", "0200731599", "0299355415", "0301727958", "0423169783", "0924173127",
                "0947615263", "0961392905", "0963218057", "0539381339", "0237724516", "0244530445", "0245321525", "0260744954", "0265278251", "0315153501",
                "0380346890", "0395098938", "0400189062", "0413461302", "0421321278", "0425857234", "0425889358", "0434937000", "0436360095", "0438094368",
                "0438630596", "0444643849", "0446027021", "0453218428", "0468042233", "0476941223", "0479314377", "0497858530", "0521337680", "0544110426",
                "0006055251", "0006651925", "0071734500", "0563592435", "0655780576", "0711239038", "0714904982", "0726804128", "0736349186", "0754047659",
                "0754498472", "0786339896", "0786886949", "0792789748", "0794537722", "0795813279", "0797418346", "0811964368", "0816601544", "0831676103",
                "0838132457", "0972720275", "0973125461", "0980099201", "0123960503", "0248862979", "0314864274", "0315941897", "0316868864", "0317141825",
                "0331129097", "0340550116", "0373738462", "0380331196", "0389524180", "0494828309", "0507442148", "0513397896", "0082226929", "0082346135",
                "0160000457", "0188597997", "0219829996", "0221085569", "0227409473", "0395788931", "0408299574", "0447479192", "0460829796", "0461803184",
                "0527327859", "0536549253", "0616763616", "0621498693", "0611439193", "0617770982", "0722477691", "0734908887", "0744938566", "0754362922",
                "0007516568", "0065000733", "0093422742", "0118053483", "0119802553", "0137137265", "0142548954", "0149734523", "0152584778", "0152633011",
                "0242820506", "0253279089", "0309927505", "0313318252", "0313338870", "0324881170", "0336679907", "0338440703", "0339202395", "0343863605",
                "0345356689", "0349756843", "0350796495", "0381599201", "0382881002", "0384755987", "0386264702", "0400793978", "0410346546", "0414029284",
                "0422814845", "0430716473", "0449593888", "0472973653", "0494806158", "0511991641", "0537315817", "0588257531", "0600398867", "0620002564",
                "0652392611", "0746418484", "0751702853", "0790347748", "0790387088", "0813181583", "0920863204", "0960464555", "0983165564", "0993995611",
                "0994762048", "0068415095", "0209760888", "0430002864", "0498970377", "0601855573", "0216597894", "0217033014", "0387385278", "0389981292",
                "0939433045", "0504215702", "0127974114", "0046417303", "0066819016", "0315160038", "0317597338", "0319560845", "0366041695", "0367355146",
                "0368767777", "0509299344", "0771071971", "0269259106", "0707569844", "0710928991", "0720055056", "0694186901", "0834384971", "0911317471",
                "0912085682", "0019326099", "0029173431", "0034885920", "0081570943", "0094901731", "0108032620", "0117335825", "0118521050", "0119150007",
                "0123671550", "0130808780", "0144420433", "0157189726", "0168719607", "0183162190", "0184034637", "0184138538", "0196535036", "0249520480",
                "0270295003", "0302452345", "0320640976", "0340801826", "0396164947", "0398811033", "0425576620", "0430925346", "0452515779", "0478615253", 
                "0522689932", "0533472069", "0535232440", "0544025569", "0556502098", "0572443761", "0573111415", "0606475300", "0632401026", "0635898016",
                "0639518334", "0641972011", "0653248231", "0669129952", "0684412851", "0744796835", "0752396001", "0762906672", "0766158590", "0767933323",
                "0780340089", "0781480807", "0820224476", "0820914949", "0820924764", "0820987645", "0829288225", "0840088340", "0878525507", "0880649647",
                "0897696516", "0903602515", "0913527027", "0936218655", "0943604157", "0947866668", "0970826988", "0989262339", "0354631532", "0385883196",
                "0386043360", "0391625953", "0393203054", "0394424745", "0400343021", "0412586600", "0454110826", "0463420744", "0464273370", "0478692646",
                "0485306343", "0615509788", "0616112067", "0632719084", "0822275103", "0848016999", "0901609127", "0000585349", "0034481175", "0054687104",
                "0154740337", "0162495428", "0162507958", "0200342474", "0203933877", "0218557127", "0230520038", "0231082711", "0236478529", "0238948841",
                "0242343297", "0243529782", "0272577927", "0335911423", "0453773295", "0495893177", "0555894516", "0950568313", "0958529171", "0961953696",
                "0963785203", "0988701174", "0988737857", "0989327860", "0992087925", "0019005333", "0023464205", "0029145117", "0805924850", "0816509635",
                "0831419235", "0832488220", "0852510428", "0899026404", "0902882786", "0201892139", "0289664388", "0447243522", "0144453930", "0204903629",
                "0263119442", "0369433463", "0875291954", "0909031746", "0918742021", "0939246785", "0976104088", "0027235212", "0111002371", "0610023140",
                "0696710038", "0717933059", "0781651088", "0789004840", "0939216998", "0727035108", "0811554705", "0916985390", "0961066160", "0293776264",
                "0296317146", "0306790917", "0340480124", "0343499657", "0359441977", "0456649760", "0467679014", "0521649238", "0691407412", "0788373464",
                "0833044364", "0469231177", "0475257930", "0486744319", "0553347475", "0956612056", "0062708098", "0971841694", "0981227531", "0177818731",
                "0791707945", "0825010626", "0890446166", "0058729436", "0140576232", "0141307993", "0272302420", "0042622740", "0899598876", "0929434618",
                "0945847769", "0956456970", "0249682750", "0033027775", "0058248502", "0096998928", "0119240068", "0145988457", "0229713467", "0230523874",
                "0283438881", "0777334708", "0028191352", "0096627293", "0194484843", "0462666967", "0116710263", "0813725073", "0482146719", "0493662141",
                "0501839827", "0547407312", "0101603240", "0925785329", "0073662223", "0081097642", "0133411800", "0012231303", "0024232846", "0397220741",
                "0397622764", "0567241386", "0675361072", "0052287288", "0255791944")
 
 pb <- txtProgressBar(0, length(iter.names), style = 3) 
 for (name in iter.names){
   setTxtProgressBar(pb, length(names))
   filenames <- list.files("/Users/ss2569/Desktop/movie-rest_modelsComparison/movie1TP_Rest1/data+pred",
                           pattern=name, full.names=FALSE); pred = filenames[2]; beh = filenames[1]
   train_predictions <- read.csv(pred, header=TRUE, sep=",")
   behavior <- read.csv(beh, header=FALSE, sep=",")
   training_data = cbind(train_predictions$x, behavior)
   colnames(training_data) <- c("prediction", "FC", "behavior", "subject")
   write.table(training_data, paste0("training_predictions__", name, ".csv"), row.names=FALSE, col.names=TRUE, sep=",")
 }
 close(pb)
 
 
 # ---- Upload all files with predictions
 setwd("/Users/ss2569/Desktop/movie-rest_modelsComparison/movie1TP_Rest1/data+pred")
 files = NULL; filesList = NULL
 files = intersect(list.files(pattern = "training_predictions__"), list.files(pattern = ".csv"))
 filesList <- lapply(files,function(i){
   read.csv(i, header=TRUE, sep = ",")
 })
 
 length(filesList)
 beh_predictions = rbindlist(filesList)
 
 # Create new column with age group
 model <- rep("movie1TP_Rest1", each = 565*32) 
 iteration.number <- rep(1:565, each = 32) 
 beh_predictions$model <- model
 beh_predictions$iteration <- iteration.number
 beh_predictions$accuracy[beh_predictions$prediction==1 & beh_predictions$behavior=="rest"]<-1
 beh_predictions$accuracy[beh_predictions$prediction==2 & beh_predictions$behavior=="movie"]<-1
 beh_predictions$accuracy[beh_predictions$prediction==2 & beh_predictions$behavior=="rest"]<-0
 beh_predictions$accuracy[beh_predictions$prediction==1 & beh_predictions$behavior=="movie"]<-0
 beh_predictions
 
 write.table(beh_predictions, paste0("testing_predictions_iter565", ".csv"), row.names=FALSE, col.names=TRUE, sep=",")
 
 
 
 #---------------------------------------------------------------
 #--------- Testing Data: Plot models & predictions ----------
 #---------------------------------------------------------------
 # -- Prepare prediction datasets for all four models: movie1TP_Rest1, movie1TP1_Rest1+2, movie2DM1_Rest1, movie2DM1_Rest1+2
 setwd("/Users/ss2569/Desktop/movie-rest_modelsComparison/movie1TP_Rest1/data+pred")
 
 testing_pred <- read.csv("testing_predictions_iter565.csv", header=TRUE)
 head(testing_pred)
 sapply(testing_pred, class)
 str(testing_pred)
 
 testing_pred$prediction = factor(testing_pred$prediction, levels=c("1", "2"), labels=c("rest", "movie"))
 levels(testing_pred$prediction)
 
 testing_pred$subject = factor(testing_pred$subject)
 levels(testing_pred$subject)
 
 testing_pred$model = factor(testing_pred$model)
 levels(testing_pred$model)
 
 testing_pred$iteration = factor(testing_pred$iteration)
 levels(testing_pred$iteration)

 head(testing_pred)
 
 
 # ----------------------- TRAINING PREDICTIONS FOR REST SCANS --------------
#install.packages("dplyr") ## install
library(dplyr)
library(ggplot2)
library(extrafont)

## SUBSET of rest scans by ageGroup
testing_model1 = subset(testing_pred, model == "movie1TP_Rest1")

std.error <- function(x, na.rm = T) {
  sqrt(var(x, na.rm = na.rm)/length(x[complete.cases(x)]))
}

#-- Model: movie1TP_Rest1
model1 <- testing_model1 %>% group_by(iteration)
head(model1)
result1 <- as.data.frame(summarise(model1, 
                                       model = first(model),
                                       pct.acc = mean(accuracy),
                                       se.acc=std.error(accuracy)))
head(result1)
str(result1)

model1 <- testing_model1 %>% group_by(subject)
result1 <- as.data.frame(summarise(model1, 
                                   model = first(model),
                                   pct.acc = mean(accuracy)))
head(result1)
str(result1)


# -- Calculate mean and standard error of binary category (standard error of proportions)
#result1 <- as.data.frame(summarise(pct.byIter1, pct.acc = mean(pct.acc),
#                                   stderr = sqrt((pct.acc*(1-pct.acc))/length(model))))
#result1
#result1$model<- c("movie1TP_Rest1")
##pct.byIter6$ageGroup <- 6
#head(pct.byIter6)
 

 # Data frame with % mean accuracy across models
 testing_models_table <- rbind(result1)
 write.csv(testing_models_table, file="testing_models_table.csv", row.names=FALSE)
 
#  # Data frame with % mean accuracy across age and iterations
#  training_rest_percentIter <- rbind(pct.byIter6, pct.byIter7, pct.byIter8, pct.byIter9, pct.byIter10, pct.byIter11, pct.byIter12, pct.byIter13, pct.byIter14, pct.byIter15, pct.byIter16, pct.byIter17)
#  head(training_rest_percentIter)
#  write.csv(training_rest_percentIter, file="training_rest_percentIter.csv", row.names=FALSE)
 

 ##########  STEP 3: GENERATE THE PLOT ##########  
 library(ggplot2)
 library(ggsignif)
setwd("/Users/ss2569/Desktop/movie-rest_modelsComparison/movie1TP_Rest1/data+pred")
testing_pred <- read.csv("testing_models_table.csv", header=TRUE)
 
 str(testing_pred)
 head(testing_pred)
 testing_pred$pct.acc= testing_pred$pct.acc*100
 testing_pred$stderr= testing_pred$stderr*100
 head(testing_pred)
 
 #training_pred <- training_pred[ which(training_pred$prediction=='rest'),]
 sapply(testing_pred, class)
 testing_pred$model = factor(testing_pred$model)
 levels(testing_pred$model)
 
 sapply(testing_pred, class)
 # get the limits for the error bars
 limits <- aes(ymax = testing_pred$pct.acc+ testing_pred$stderr, ymin = testing_pred$pct.acc - testing_pred$stderr)
 head(limits)
 
 # create the graph itself
 library(viridis)
 p <- ggplot(testing_pred, aes(model, pct.acc, fill=model)) 
 
 p
 dodge <- position_dodge(width=0.9)
 p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge") 
 p = p + geom_bar(position=dodge, stat="identity") + 
   geom_errorbar(limits, position=dodge, width=0, size=1) + theme_classic()+
   labs(x = "", y = "", fill = "") + coord_cartesian(ylim=c(0,100)) +
   theme(axis.title.x = element_text(size=15, face="bold", vjust=-0.45,family="Arial")) +
   theme(axis.text.x = element_text(size=15,vjust=1,colour="black", family="Arial")) +
   theme(axis.title.y = element_text(size=15, vjust=.45,family="Arial")) +
   theme(axis.text.y = element_text(size=15,vjust=1,family="Arial")) +
   theme(legend.text = element_text(size=15,vjust=1,family="Arial")) +
   theme(legend.title = element_text(size=15, face="bold", vjust=1,family="Arial"))+ 
   scale_y_continuous(breaks = c(0, 25,50, 75, 100)) 
  # scale_fill_manual(values = c("#C8DCDE")) 

   #scale_fill_manual(values = c("#C8DCDE", "#BAD6DC", "#AFD2DA", "#A4CDD8", "#96C7D5", "#87C1D3", "#7ABCD1", "#6CB7CF", "#62B3CE",
   #                             "#58AFCD", "#4FAACC", "#4AA7CB")) 
 
 p
 
 
 png("training_predictions_rest_onlyCortex.png", width = 8, height = 4, units = 'in', res = 800)
 p # Make plot
 dev.off()
 
