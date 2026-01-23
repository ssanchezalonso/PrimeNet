# -- This script creates barplots showing mean predictions for movie/rest across age
# -- It also creates ROC curves showing model performance by age group

#---------------------------------------------------------------
#------------------------ Load Packages ------------------------
#---------------------------------------------------------------
library(data.table)
library(ggpubr)
library(dplyr)
library(plyr)


#---------------------------------------------------------------
#---------- Testing Data: ANOVA  -------------------------------
#---------------------------------------------------------------
# -- rest = 1, movie = 0
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+predictions_test")
mean_acc <- read.csv("predictions_test_brainState_subjectMeans.csv", header=TRUE)

head(mean_acc)
colnames(mean_acc)
sapply(mean_acc, class)
mean_acc$subject = as.factor(mean_acc$subject)
mean_acc$ageGroup = as.factor(mean_acc$ageGroup)

# --- Visualize your data
library("ggpubr")
ggboxplot(mean_acc, x = "ageGroup", y = "accuracy", color = "state",
          palette = c("#00AFBB", "#E7B800"))


library("ggpubr")
ggline(mean_acc, x = "ageGroup", y = "accuracy", color = "state",
       add = c("mean_se", "dotplot"),
       palette = c("#00AFBB", "#E7B800"))


# --- Prediction accuracy across age
library(nlme)
model <- lme(accuracy~state*ageGroup, random=~1+state|subject, na.action=na.omit, data=mean_acc)
anova(model)

#                   numDF denDF   F-value p-value
# (Intercept)        1   154 2509.2313  <.0001
# state              1   154    2.1540  0.1442
# ageGroup           2   154    2.2369  0.1102
# state:ageGroup     2   154    2.7804  0.0651

head(mean_acc)
group1 <- mean_acc[ which(mean_acc$ageGroup=='1'), ]
group2 <- mean_acc[ which(mean_acc$ageGroup=='2'), ]
group3 <- mean_acc[ which(mean_acc$ageGroup=='3'), ]

model1 <- lme(accuracy~state, random=~1+state|subject, na.action=na.omit, data=group1)
anova(model1)
# numDF denDF   F-value p-value
# (Intercept)     1    66 1101.7959  <.0001
# state           1    66    5.7256  0.0196

model2 <- lme(accuracy~state, random=~1+state|subject, na.action=na.omit, data=group2)
anova(model2)
# numDF denDF   F-value p-value
# (Intercept)     1    73 1117.8322  <.0001
# state           1    73    0.0681  0.7949

model3 <- lme(accuracy~state, random=~1+state|subject, na.action=na.omit, data=group3)
anova(model3)
# numDF denDF  F-value p-value
# (Intercept)     1    15 11921710  <.0001
# state           1    15        2  0.2345


head(mean_acc)

std.error <- function(x, na.rm = T) {
  sqrt(var(x, na.rm = na.rm)/length(x[complete.cases(x)]))
}
# use ddply() to calculate FC means for each subject, averaging over Networks for both rest and movie
mean.by.ageGroup<- ddply(mean_acc, .(state,ageGroup), summarise,
                     "MeanACC" = mean(accuracy),
                     "se"=std.error(accuracy))
head(mean.by.ageGroup)
levels(mean.by.ageGroup$ageGroup)
# state ageGroup  MeanACC         se
# 1 movie        1 91.26084 3.41316926
# 2 movie        2 85.93275 3.98102535
# 3 movie        3 94.51716 4.40044994
# 4  rest        1 75.20633 5.17894184
# 5  rest        2 87.32309 3.47203081
# 6  rest        3 99.97093 0.02906977
levels(mean.by.ageGroup$ageGroup) <- c("6-9","10-15","16-20")


# get the limits for the error bars
limits <- aes(ymax = mean.by.ageGroup$MeanACC+ mean.by.ageGroup$se, ymin = mean.by.ageGroup$MeanACC - mean.by.ageGroup$se)
head(limits)

# create the graph itself
library(viridis)
#library(sf)
#library(ggsn)
p <- ggplot(mean.by.ageGroup, aes(ageGroup, MeanACC, fill=state)) 

p
dodge <- position_dodge(width=0.9)
p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge") 
p = p + geom_bar(position=dodge, stat="identity") + 
  geom_errorbar(limits, position=dodge, width=0, size=1) + theme_classic()+
  labs(x = "", y = "Accuracy", fill = "") + # coord_cartesian(ylim=c(50,100)) +
  theme(axis.title.x = element_text(size=15, face="bold", vjust=-0.45,family="Arial")) +
  theme(axis.text.x = element_text(size=15,vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=15, vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=15,vjust=1,family="Arial")) +
  theme(legend.text = element_text(size=15,vjust=1,family="Arial")) +
  theme(legend.title = element_text(size=15, face="bold", vjust=1,family="Arial")) +
  coord_cartesian(ylim=c(50, 100)) +
  scale_y_continuous(breaks=scales::pretty_breaks(n=3))  + scale_fill_manual(values = c("#606060", "#D3D3D3"))

# scale_fill_grey()

p +  theme(legend.position="none")
p

png("barplot_predictions_test_brainState_subjectMeans.png", width = 5, height = 3, units = 'in', res = 800)
p
dev.off()


#---------------------------------------------------------------
#--------- Training Data: Merge behavior & predictions ---------
#---------------------------------------------------------------
# In SVM: rest = 1, movie = 2
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+predictions_training")
#setwd("/Users/ss2569/Desktop/PRIMENET_NeuroImage_onlyCortex/train_data+pred")
#iter.names = c("0053334204")
iter.names = c("0053334204", "0154618127", "0318902978", "0380208018", "0427744164", "0463507329", "0484523452", "0485360435", "0486777338", "0539128390", "0059395620", 
               "0173589794", "0264304179", "0320022089", "0362030707", "0382560372", "0382579046", "0384948992", "0387045920", "0407090699", "0407108472", "0504587204", 
               "0551119274", "0882210460", "0232688233", "0234317952", "0237577048", "0237817168", "0238660009", "0241513728", "0242753512", "0244376097", "0244662287",
               "0246326917", "0246340624", "0247560265", "0247596581", "0247624809", "0247660322", "0248767289", "0248800057", "0258422928", "0258679186", "0270479039", 
               "0270658785", "0480925733", "0765353246", "0766933124", "0781035658", "0781638339", "0791654228", "0811618048", "0811673769", "0813185300", "0813653455", 
               "0813692092", "0814931232", "0815026554", "0815268513", "0815566562", "0816162687", "0817040539", "0817064278", "0823717723", "0824097256", "0824586862", 
               "0824640737", "0827501672", "0827504223", "0830208272", "0830208319", "0857531322", "0876699730", "0878978526", "0091831923", "0091890552", "0093017529", 
               "0100468404", "0105625740", "0157972092", "0163445296", "0164261907", "0182788974", "0200081538", "0200618828", "0210822039", "0214519995", "0219263132", 
               "0232189273", "0232228846", "0235372381", "0237112845", "0241478668", "0243740619", "0245915793", "0247313870", "0248045049", "0254069275", "0269145676", 
               "0269996404", "0270032997", "0270053565", "0273914243", "0275114332", "0275413707", "0280671402", "0285853229", "0286722840", "0291541646", "0292016063", 
               "0299327646", "0301464171", "0304933084", "0312141636", "0312869832", "0341931838", "0342138652", "0371431523", "0371615031", "0374828981", "0391242073", 
               "0417776720", "0419141386", "0997262563", "0059643650", "0082009280", "0085678436", "0179714768", "0180462762", "0181295002", "0188109706", "0191096531", 
               "0194596182", "0198463235", "0198583293", "0199199095", "0199309015", "0199353502", "0199543522", "0199879888", "0202267466", "0210739032", "0219783301", 
               "0223201173", "0223282092", "0226626695", "0231729443", "0231759144", "0234021747", "0238188518", "0249744209", "0251509648", "0254474748", "0259858584", 
               "0288174888", "0289069782", "0295816385", "0303993278", "0338647795", "0362200578", "0368806353", "0377837341", "0414325501", "0718508213", "0719931717", 
               "0731815155", "0733744384", "0735443173", "0737401460", "0737771611", "0757726460", "0770654049", "0797245797", "0807876150", "0068034159", "0104894062", 
               "0128175825", "0372472680", "0375948829", "0386191094", "0389551784", "0405754189", "0432668652", "0436425535", "0437793663", "0444785033", "0448348033", 
               "0455119101", "0456373211", "0458109910", "0460787934", "0470005134", "0470318624", "0470597763", "0470680933", "0473299739", "0474724891", "0478054302", 
               "0481246044", "0482907334", "0484138098", "0489158123", "0496815134", "0500235339", "0501636285", "0507190679", "0511861927", "0513819106", "0523015471", 
               "0527468151", "0529463800", "0530449762", "0534706071", "0534937049", "0537971995", "0564722986", "0575719496", "0580150619", "0580744224", "0587994489", 
               "0588667594", "0591909886", "0616455215", "0880643090", "0040161071", "0043744980", "0110225425", "0153209707", "0164724829", "0191377075", "0204610246", 
               "0210664188", "0212164124", "0212766563", "0292744892", "0292780541", "0295442640", "0309126381", "0341838041", "0376695282", "0482034492", "0485167919", 
               "0488085221", "0494995227", "0495016538", "0501391478", "0502916252", "0519252153", "0529416364", "0551956170", "0552263572", "0559129972", "0560361522", 
               "0561186384", "0562246369", "0563082575", "0565915394", "0570073373", "0580580279", "0584241062", "0586861904", "0605832136", "0613773791", "0620123505", 
               "0641076953", "0647138687", "0659979928", "0664945318", "0786172397", "0847240085", "0911854437", "0948676186", "0987184388", "0989679159", "0554588846", 
               "0743883522", "0748683387", "0749027605", "0750210281", "0753759267", "0755197726", "0758249937", "0759147095", "0765907716", "0765931196", "0770578606", 
               "0772082962", "0779314922", "0796971188", "0810201590", "0813493457", "0813936126", "0817873415", "0826379149", "0828473870", "0828510753", "0829311168", 
               "0831180435", "0831657645", "0833296812", "0833425892", "0837027849", "0838136061", "0854599380", "0874366680", "0876824939", "0879545396", "0921583895", 
               "0922419267", "0924986165", "0925182374", "0927039676", "0927643779", "0927962338", "0929463109", "0930368575", "0934450616", "0934732669", "0935440048", 
               "0936198872", "0974918152", "0977309511", "0985661445", "0985862284", "0052626218", "0073017333", "0130817058", "0150018994", "0171172820", "0198188135", 
               "0228213524", "0228231591", "0339511430", "0339989166", "0356607214", "0356735030", "0367297437", "0370516811", "0375400749", "0381797251", "0426971314", 
               "0484889116", "0525266389", "0603372810", "0621259380", "0622196947", "0622239081", "0677499740", "0679042063", "0688387478", "0689062314", "0695354685", 
               "0695382410", "0695829722", "0722592818", "0734215348", "0739025986", "0739234676", "0747231396", "0754022085", "0754210495", "0770499480", "0774723418", 
               "0870539227", "0961549425", "0963293239", "0994325813", "0078106924", "0610966551", "0624954287", "0644192298", "0653050026", "0667906148", "0688114524", 
               "0015959991", "0020452132", "0029720035", "0030471148", "0058487347", "0059772098", "0063917455", "0120847287", "0155980698", "0179838112", "0188327889", 
               "0190410595", "0192892328", "0196179451", "0234959939", "0234991147", "0250233478", "0254664184", "0255756634", "0261412898", "0266768755", "0270298520", 
               "0271298488", "0275501070", "0276901448", "0283065410", "0297717376", "0297726516", "0311213582", "0313632419", "0316616534", "0322256760", "0322682274",
               "0323330941", "0323852731", "0324435556", "0324614594", "0325020955", "0325519415", "0336241970", "0362344516", "0365176075", "0365686980", "0379718233", 
               "0379720182", "0739081023", "0898042991", "0929725960", "0940629622", "0999314476", "0827533576", "0005592616", "0007677584", "0009371511", "0012447709", 
               "0027588371", "0030635400", "0035052275", "0041377754", "0044101034", "0051268082", "0064317409", "0094679918", "0218078352", "0257881458", "0271496745", 
               "0294762820", "0507856313", "0514386996", "0514529559", "0540298506", "0545162787", "0571633840", "0574256230", "0575458714", "0588465946", "0633066265", 
               "0680528291", "0694844239", "0703131012", "0707520372", "0710352715", "0713391941", "0835168921", "0842857863", "0854442700", "0855981282", "0904595715", 
               "0905019028", "0909459704", "0910717602", "0922736235", "0931068954", "0946840238", "0951990209", "0966518402", "0976429680", "0976947346", "0977665921", 
               "0987183453", "0043746083", "0045171380", "0045707669", "0115049732", "0139615024", "0140055111", "0174866274", "0179977676", "0216181498", "0217267068", 
               "0221539606", "0273851184", "0323976552", "0325496658", "0326864191", "0376961542", "0389293346", "0413842531", "0414718021", "0967143196", "0989843486", 
               "0124448377", "0414607109", "0717772551", "0892387710", "0267065526", "0585394338", "0569519314", "0572067217", "0590011828", "0741234179", "0775467522", 
               "0953998736", "0509380826", "0518128111", "0518282047", "0518816821", "0519094156", "0519187162", "0519188070", "0519203123", "0519361225", "0519914230", 
               "0520391334", "0520726274", "0522042364", "0528241830", "0535041346", "0541132839", "0542238236", "0545870438", "0546542262", "0549324903", "0550091547", 
               "0557021427", "0557079006", "0583204389", "0589078919", "0591972631", "0598467771", "0602060729", "0622022673", "0622028867", "0622447462", "0803722432", 
               "0833560049", "0842729176", "0843928737", "0040815909", "0598706256", "0599155774", "0599484754", "0641605961", "0642619927", "0209561566", "0266915391", 
               "0266918698", "0848887711", "0848920659", "0849226023", "0850254442", "0850265146", "0850487484", "0851085122", "0851107734", "0851121952", "0851189313", 
               "0851247650", "0859107024", "0867633597", "0874630221", "0874755499", "0880498594", "0003215540", "0008249400", "0023581611", "0075353448", "0077801765", 
               "0973863290", "0976446156", "0976459755", "0978254817", "0982535940", "0988902862", "0003135662", "0017126959", "0021372924", "0024188283", "0024639286", 
               "0026648585", "0033999740", "0035079655", "0062988686", "0088474210", "0151788695", "0167829061", "0175685686", "0194863497", "0258714129", "0293421589", 
               "0326718657", "0372723309", "0376743860", "0380141226", "0381567048", "0404443559", "0480403738", "0513050412", "0525041547", "0547953639", "0553683751", 
               "0596828389", "0609848521", "0628219639", "0631634648", "0639275863", "0713923874", "0716688597", "0727646945", "0765702589", "0771887719", "0773608854", 
               "0774011842", "0775041590", "0848601534", "0851529369", "0873147675", "0910633153", "0918898768", "0924569646", "0931954234", "0932599338", "0995199173", 
               "0999439413", "0001060147", "0002154229", "0010344278", "0015753285", "0015800378", "0029436073", "0049965531", "0052522784", "0068111258", "0084670960", 
               "0096459586", "0102644595", "0126886705", "0159250290", "0162500500", "0164207899", "0171287516", "0176655249", "0178738968", "0183686058", "0184521961", 
               "0185234545", "0185458249", "0186682288", "0187441053", "0187795114", "0188775186", "0192522864", "0193661461", "0196213373", "0198404448", "0199889584", 
               "0204720356", "0216926627", "0233155475", "0244821603", "0272226950", "0274241259", "0282237518", "0287840253", "0323279722", "0409633410", "0413467418", 
               "0487928056", "0490571282", "0497280557", "0501829089", "0511005583", "0524640720", "0994860682", "0006413916", "0033626941", "0051768197", "0074310500", 
               "0079881642", "0091267132", "0109911939", "0122235762", "0126452729", "0152274088", "0156004404", "0156539792", "0157382372", "0162318577", "0165488785", 
               "0170563887", "0194347989", "0226993935", "0254056121", "0254884940", "0256630036", "0276720988", "0319857260", "0375311877", "0393517537", "0397749612", 
               "0404595312", "0425056170", "0436425749", "0450787715", "0493595733", "0514149302", "0555434258", "0608541517", "0641719155", "0693999766", "0701485508", 
               "0717488371", "0736950034", "0749484396", "0787475659", "0793987949", "0866746512", "0866756449", "0878038596", "0878083840", "0945801563", "0949609069", 
               "0955045352", "0963877379", "0007027992", "0024442356", "0027766639", "0033604578", "0040161222", "0072974446", "0090442145", "0115963080", "0157985208", 
               "0159699256", "0168171507", "0222159318", "0250640354", "0251924676", "0265140872", "0278126684", "0296294023", "0322364883", "0367910131", "0460453478", 
               "0517711008", "0531222452", "0540267889", "0542805573", "0603035803", "0603966624", "0629811575", "0632414894", "0683848520", "0688303167", "0695512907", 
               "0695536702", "0705342903", "0735832774", "0751982001", "0772987017", "0834528150", "0901704856", "0903299830", "0923229004", "0940510172", "0943236704", 
               "0956643917", "0963797055", "0980177110", "0981890128", "0989303066", "0992742472", "0993579726", "0997222167", "0000986323", "0010710731", "0025698150", 
               "0039132847", "0046051738", "0072701730", "0074698826", "0109107738", "0115711696", "0133978867", "0144371734", "0208039514", "0212221651", "0212845674", 
               "0262107799", "0313203488", "0368295568", "0373702483", "0424019800", "0432153487", "0459939959", "0474983263", "0494756567", "0498657131", "0502666677", 
               "0513363667", "0522961638", "0560535951", "0561602318", "0588492384", "0594894990", "0595567621", "0598757256", "0601084715", "0607027445", "0615581105", 
               "0645129156", "0653579357", "0686359943", "0690229234", "0751173364", "0778577999", "0783145589", "0789660768", "0801115448", "0834734094", "0854651934", 
               "0913025602", "0923815133", "0965697238", "0464542648", "0476229006", "0556713638", "0560971908", "0566441821", "0566703362", "0567658812", "0568897683", 
               "0583417549", "0584088016", "0585781664", "0585820564", "0586822091", "0587047224", "0587558773", "0590046671", "0594317933", "0605336831", "0606588891", 
               "0613727127", "0638795138", "0655747262", "0674741933", "0675425609", "0680783353", "0700328023", "0713693781", "0718378894", "0718820446", "0719237352", 
               "0719692772", "0719699058", "0722651687", "0731318716", "0733499522", "0733759887", "0738084930", "0751735088", "0793132273", "0370423516", "0370957585", 
               "0373973520", "0374089728", "0374307269", "0374587163", "0379123413", "0396627561", "0411388154", "0422669827", "0435546827", "0440488388", "0454130178", 
               "0460559668", "0462356312", "0466873883", "0467118139", "0515164096", "0517692879", "0517781420", "0518701402", "0518961122", "0529468073", "0530502407", 
               "0548080783", "0548762348", "0549211733", "0549257362", "0565346892", "0567530405", "0571573098", "0573149827", "0610036026", "0615009137", "0625717012", 
               "0627458864", "0634846583", "0661296012", "0669573037", "0669801188", "0672391263", "0673240580", "0676299158", "0127706652", "0129345602", "0130951589", 
               "0139424395", "0145997913", "0154722987", "0189460966", "0200494599", "0232776824", "0400568747", "0400868886", "0502895294", "0039203811", "0721086696", 
               "0917151369", "0919188072", "0928642529", "0935486809", "0936823573", "0937397199", "0949555973", "0956789706", "0004937969", "0999957274", "0243468433", 
               "0243740835", "0243779964", "0243803780", "0245095968", "0248614759", "0249601266", "0253121958", "0253720853", "0255203822", "0263551625", "0268937988", 
               "0274600332", "0276260954", "0278242117", "0286364132", "0294105522", "0305541275", "0306593420", "0308150191", "0311145761", "0328017669", "0032734284", 
               "0090878501", "0097207014", "0102235179", "0118025323", "0206147506", "0216829826", "0421267217", "0422241449", "0439568213", "0442664172", "0443422003", 
               "0443646038", "0444756413", "0444793796", "0451081547", "0468730203", "0484026156", "0484780721", "0499296780", "0507281374", "0526055655", "0535686058", 
               "0536142690", "0536162835", "0542841033", "0562397925", "0593311571", "0609819746", "0610701883", "0696865570", "0699851696", "0700232533", "0702200829", 
               "0702624673", "0712781740", "0755865616", "0765840068", "0774473352", "0775350055", "0775529337", "0775956052", "0776245423", "0781211182", "0788949807", 
               "0788952563", "0830495545", "0913683459", "0941653922", "0989167109", "0804276186", "0807614938", "0826583948", "0963459911")


pb <- txtProgressBar(0, length(iter.names), style = 3) 
for (name in iter.names){
  setTxtProgressBar(pb, length(names))
  filenames <- list.files("/Users/ss2569/Desktop/PRIMENET_NeuroImage_onlyCortex/train_data+pred",
                          pattern=name, full.names=FALSE); pred = filenames[2]; beh = filenames[1]
  train_predictions <- read.csv(pred, header=TRUE, sep=",")
  behavior <- read.csv(beh, header=TRUE, sep=",")
  training_data = cbind(train_predictions$x, behavior)
  colnames(training_data) <- c("prediction", "FC", "behavior", "subject")
  write.table(training_data, paste0("training_predictions__", name, ".csv"), row.names=FALSE, col.names=TRUE, sep=",")
  }
close(pb)

# Upload all files with predictions
setwd("/Users/ss2569/Desktop/PRIMENET_NeuroImage_onlyCortex/train_data+pred")
files = NULL; filesList = NULL
files = intersect(list.files(pattern = "training_predictions__"), list.files(pattern = ".csv"))
filesList <- lapply(files,function(i){
  read.csv(i, header=TRUE, sep = ",")
})

length(filesList)
beh_predictions = rbindlist(filesList)


# Create new column with age group
subjects6 <- c(1, 9, 41,  63, 66,  115,  122, 135, 149)
subjects7 <- c(15, 21, 25, 29, 32, 43, 44, 47, 53, 58, 62, 123, 124, 126, 140, 142, 106)
subjects8 <- c(4, 6, 7, 8, 27, 46, 50, 56, 59, 76, 80, 81, 84, 85, 102, 107, 112, 117, 128, 132, 136, 137, 144, 148, 153)
subjects9 <- c(13, 18, 22, 33, 38, 42, 51, 57, 65, 77, 92, 93, 104, 110, 130, 156)
subjects10 <- c(2, 12, 23, 24, 35, 54, 67, 75, 90, 91, 98, 105, 131, 139, 155, 157)
subjects11 <- c(3, 11, 19, 28, 36, 40, 49, 61, 72, 74, 82, 86, 96, 99, 101, 109, 116, 145, 146, 151)
subjects12 <- c(5, 10, 14, 26, 34, 94, 103, 120, 141)
subjects13 <- c(16, 20, 45, 55, 60, 70, 95, 100, 119, 129, 138, 152, 87)
subjects14 <- c(39, 48, 68, 79, 88, 89, 111, 150)
subjects15 <- c(17, 30, 52, 69, 73, 121, 147, 154)
subjects16 <- c(31, 71, 108, 113, 133, 134)
subjects17 <- c(37, 64, 78, 83, 97, 114, 118, 125, 127, 143)
subjects = c(subjects6, subjects7, subjects8, subjects9, subjects10, subjects11, subjects12, subjects13, subjects14, subjects15, subjects16, subjects17 )


group6 <- rep(6, length(subjects6))
group7 <- rep(7, length(subjects7))
group8 <- rep(8, length(subjects8))
group9 <- rep(9, length(subjects9))
group10 <- rep(10, length(subjects10))
group11 <- rep(11, length(subjects11))
group12 <- rep(12, length(subjects12))
group13 <- rep(13, length(subjects13))
group14 <- rep(14, length(subjects14))
group15 <- rep(15, length(subjects15))
group16 <- rep(16, length(subjects16))
group17 <- rep(17, length(subjects17))
group = c(group6, group7, group8, group9, group10, group11, group12, group13, group14, group15, group16, group17)



beh_predictions$ageGroup <- group[match(beh_predictions$subject, subjects)]
beh_predictions

#write.table(beh_predictions, paste0("training_predictions_iter1045", ".csv"), row.names=FALSE, col.names=TRUE, sep=",")

#setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+predictions_training")
#training_pred <- read.csv("training_predictions_iter1045.csv", header=TRUE)
iteration.number <- rep(1:1010, each = 250) 
beh_predictions$iteration <- iteration.number
write.table(beh_predictions, paste0("training_predictions_iter1010", ".csv"), row.names=FALSE, col.names=TRUE, sep=",")

#---------------------------------------------------------------
#--------- Training Data: Plot behavior & predictions ----------
#---------------------------------------------------------------

# -- Prepare prediction datasets for both movie and rest
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+predictions_training")
#setwd("/Users/ss2569/Desktop/PRIMENET_NeuroImage_onlyCortex/train_data+pred")

training_pred <- read.csv("training_predictions_iter1045_withIter.csv", header=TRUE)
head(training_pred)
sapply(training_pred, class)
str(training_pred)

training_pred$prediction = factor(training_pred$prediction, levels=c("1", "2"), labels=c("rest", "movie"))
levels(training_pred$prediction)

training_pred$subject = factor(training_pred$subject)
levels(training_pred$subject)

training_pred$ageGroup = factor(training_pred$ageGroup)
levels(training_pred$ageGroup)

training_pred$iteration = factor(training_pred$iteration)
levels(training_pred$iteration)

head(training_pred)
## SUBSET of rest scans
training_rest = subset(training_pred, behavior == "rest")
head(training_rest)

## SUBSET of movie scans
training_movie = subset(training_pred, behavior == "movie")
tail(training_movie)
# 
# # Plots only counts
# library(ggplot2)
# trRest = ggplot(training_rest, aes(ageGroup, ..count..)) + geom_bar(aes(fill = prediction), position = "dodge")
# trMovie = ggplot(training_movie, aes(ageGroup, ..count..)) + geom_bar(aes(fill = prediction), position = "dodge")
# 
# trRest_test = subset(training_rest, ageGroup == "14")
# sixteen_pred_test = subset(trRest_test, prediction == "movie")
# 
# 
# png("training_preds_restCounts.png", width = 8, height = 3, units = 'in', res = 800)
# trRest # Make plot
# dev.off()
# 
# png("training_pred_movieCounts.png", width = 8, height = 3, units = 'in', res = 800)
# trMovie # Make plot
# dev.off()


# ----------------------- TRAINING PREDICTIONS FOR REST SCANS --------------
#install.packages("dplyr") ## install
library(dplyr)
library(ggplot2)
library(extrafont)

training_rest$FC <- NULL
## SUBSET of rest scans by ageGroup
training_rest_6 = subset(training_rest, ageGroup == "6")
training_rest_7 = subset(training_rest, ageGroup == "7")
training_rest_8 = subset(training_rest, ageGroup == "8")
training_rest_9 = subset(training_rest, ageGroup == "9")
training_rest_10 = subset(training_rest, ageGroup == "10")
training_rest_11 = subset(training_rest, ageGroup == "11")
training_rest_12 = subset(training_rest, ageGroup == "12")
training_rest_13 = subset(training_rest, ageGroup == "13")
training_rest_14 = subset(training_rest, ageGroup == "14")
training_rest_15 = subset(training_rest, ageGroup == "15")
training_rest_16 = subset(training_rest, ageGroup == "16")
training_rest_17 = subset(training_rest, ageGroup == "17")


#-- 6 year olds
group6 <- training_rest_6 %>% group_by(iteration)
head(group6)
pct.byIter6 <- as.data.frame(summarise(group6, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter6)
str(pct.byIter6)

# -- Calculate mean and standard error of binary category (standard error of proportions)
result6 <- as.data.frame(summarise(pct.byIter6, pct.rest = mean(pct.rest),
                                  stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result6

pct.byIter6$ageGroup <- 6
head(pct.byIter6)

#-- 7 year olds
group7 <- training_rest_7 %>% group_by(iteration)
head(group7)
pct.byIter7 <- as.data.frame(summarise(group7, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter7)
str(pct.byIter7)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result7 <- as.data.frame(summarise(pct.byIter7, pct.rest = mean(pct.rest),
                                   stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result7

pct.byIter7$ageGroup <- 7
head(pct.byIter7)


#-- 8 year olds
group8 <- training_rest_8 %>% group_by(iteration)
head(group8)
pct.byIter8 <- as.data.frame(summarise(group8, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter8)
str(pct.byIter8)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result8 <- as.data.frame(summarise(pct.byIter8, pct.rest = mean(pct.rest),
                                   stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result8

pct.byIter8$ageGroup <- 8
head(pct.byIter8)


#-- 9 year olds
group9 <- training_rest_9 %>% group_by(iteration)
head(group9)
pct.byIter9 <- as.data.frame(summarise(group9, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter9)
str(pct.byIter9)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result9 <- as.data.frame(summarise(pct.byIter9, pct.rest = mean(pct.rest),
                                   stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result9

pct.byIter9$ageGroup <- 9
head(pct.byIter9)


#-- 10 year olds
group10 <- training_rest_10 %>% group_by(iteration)
head(group10)
pct.byIter10 <- as.data.frame(summarise(group10, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter10)
str(pct.byIter10)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result10 <- as.data.frame(summarise(pct.byIter10, pct.rest = mean(pct.rest),
                                   stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result10
pct.byIter10$ageGroup <- 10
head(pct.byIter10)


#-- 11 year olds
group11 <- training_rest_11 %>% group_by(iteration)
head(group11)
pct.byIter11 <- as.data.frame(summarise(group11, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter11)
str(pct.byIter11)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result11 <- as.data.frame(summarise(pct.byIter11, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result11
pct.byIter11$ageGroup <- 11
head(pct.byIter11)



#-- 12 year olds
group12 <- training_rest_12 %>% group_by(iteration)
head(group12)
pct.byIter12 <- as.data.frame(summarise(group12, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter12)
str(pct.byIter12)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result12 <- as.data.frame(summarise(pct.byIter12, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result12
pct.byIter12$ageGroup <- 12
head(pct.byIter12)

#-- 13 year olds
group13 <- training_rest_13 %>% group_by(iteration)
head(group13)
pct.byIter13 <- as.data.frame(summarise(group13, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter13)
str(pct.byIter13)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result13 <- as.data.frame(summarise(pct.byIter13, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result13
pct.byIter13$ageGroup <- 13
head(pct.byIter13)


#-- 14 year olds
group14 <- training_rest_14 %>% group_by(iteration)
head(group14)
pct.byIter14 <- as.data.frame(summarise(group14, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter14)
str(pct.byIter14)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result14 <- as.data.frame(summarise(pct.byIter14, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result14
pct.byIter14$ageGroup <- 14
head(pct.byIter14)

#-- 15 year olds
group15 <- training_rest_15 %>% group_by(iteration)
head(group15)
pct.byIter15 <- as.data.frame(summarise(group15, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter15)
str(pct.byIter15)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result15 <- as.data.frame(summarise(pct.byIter15, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result15
pct.byIter15$ageGroup <- 15
head(pct.byIter15)



#-- 16 year olds
group16 <- training_rest_16 %>% group_by(iteration)
head(group16)
pct.byIter16 <- as.data.frame(summarise(group16, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter16)
str(pct.byIter16)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result16 <- as.data.frame(summarise(pct.byIter16, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result16
pct.byIter16$ageGroup <- 16
head(pct.byIter16)


#-- 17 year olds
group17 <- training_rest_17 %>% group_by(iteration)
head(group17)
pct.byIter17 <- as.data.frame(summarise(group17, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter17)
str(pct.byIter17)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result17 <- as.data.frame(summarise(pct.byIter17, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result17
pct.byIter17$ageGroup <- 17
head(pct.byIter17)


pct.byIter6$pct.rest
pct.byIter6$pct.rest*(1-pct.byIter6$pct.rest)


# Create final data frames

# Data frame with % mean accuracy across age
training_rest_table <- rbind(result6, result7, result8, result9, result10, result11, result12, result13, result14, result15, result16, result17)
age <- c(6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17)
training_rest_table$age <- age
prediction <- rep("rest", 12)
training_rest_table$prediction <- prediction
write.csv(training_rest_table, file="training_rest_table.csv", row.names=FALSE)

# Data frame with % mean accuracy across age and iterations
training_rest_percentIter <- rbind(pct.byIter6, pct.byIter7, pct.byIter8, pct.byIter9, pct.byIter10, pct.byIter11, pct.byIter12, pct.byIter13, pct.byIter14, pct.byIter15, pct.byIter16, pct.byIter17)
head(training_rest_percentIter)
write.csv(training_rest_percentIter, file="training_rest_percentIter.csv", row.names=FALSE)

# p.est <- mean(binary)
# variance <- (p.est*(1-p.est))/nrow(binary)
# std.dev <- sqrt(variance)
# SE <- sqrt(prop*(1-prop)/nrow(group$prediction))

#write.csv(result,"prediction_training-rest.csv")
# Manually edit this file to include the following columns: ageGroup, pct.rest, stderr, prediction.
# Name this file training_predictions_rest.csv

##########  STEP 3: GENERATE THE PLOT ##########  
library(ggplot2)
library(ggsignif)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+predictions_training")
training_pred <- read.csv("training_rest_table.csv", header=TRUE)

str(training_pred)
head(training_pred)
training_pred$pct.rest= training_pred$pct.rest*100
training_pred$stderr= training_pred$stderr*100
head(training_pred)

#training_pred <- training_pred[ which(training_pred$prediction=='rest'),]
sapply(training_pred, class)
training_pred$age = factor(training_pred$age)
levels(training_pred$age)

sapply(training_pred, class)
# get the limits for the error bars
limits <- aes(ymax = training_pred$pct.rest+ training_pred$stderr, ymin = training_pred$pct.rest - training_pred$stderr)
head(limits)

# create the graph itself
library(viridis)
p <- ggplot(training_pred, aes(prediction, pct.rest, fill=age)) 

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
   scale_y_continuous(breaks = c(0, 25,50, 75, 100)) +
  scale_fill_manual(values = c("#C8DCDE", "#BAD6DC", "#AFD2DA", "#A4CDD8", "#96C7D5", "#87C1D3", "#7ABCD1", "#6CB7CF", "#62B3CE",
                               "#58AFCD", "#4FAACC", "#4AA7CB")) 

p


png("training_predictions_rest_onlyCortex.png", width = 8, height = 4, units = 'in', res = 800)
p # Make plot
dev.off()

# Display palettes if necessary
# library("RColorBrewer")
# display.brewer.all()
# display.brewer.pal(n = 8, name = 'RdBu')
# 
# (palette(gray(seq(0,.9,len=25)))) # gray scales; print old palette
# matplot(outer(1:100,1:30), type='l', lty=1,lwd=2, col=1:30,
#         main = "Gray Scales Palette",
#         sub = "palette(gray(seq(0,.9,len=25)))")


# ----- PLOT BY SUBJECT ------
library(ggplot2)
library(ggsignif)
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+predictions_training")
training_pred <- read.csv("training_predictions_rest_bySubject.csv", header=TRUE)

str(training_pred)
head(training_pred)
training_pred$pct.rest= training_pred$pct.rest*100
training_pred$stderr= training_pred$stderr*100
head(training_pred)

#training_pred <- training_pred[ which(training_pred$prediction=='rest'),]
sapply(training_pred, class)
training_pred$subject = factor(training_pred$subject)
levels(training_pred$subject)

sapply(training_pred, class)
# get the limits for the error bars
limits <- aes(ymax = training_pred$pct.rest+ training_pred$stderr, ymin = training_pred$pct.rest - training_pred$stderr)
head(limits)

# create the graph itself
library(viridis)
p <- ggplot(training_pred, aes(prediction, pct.rest, fill=subject)) 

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
  scale_y_continuous(breaks = c(0, 25, 50, 75, 100)) 
# +
#   scale_fill_manual(values = c("#C8DCDE", "#BAD6DC", "#AFD2DA", "#A4CDD8", "#96C7D5", "#87C1D3", "#7ABCD1", "#6CB7CF", "#62B3CE",
#                                "#58AFCD", "#4FAACC", "#4AA7CB")) 

p +  theme(legend.position="none")
p


ggplot(training_pred, aes(subject, pct.rest)) + 
  geom_bar(stat = "identity", width=0.2) 


png("training_predictions_rest.png", width = 8, height = 4, units = 'in', res = 800)
p # Make plot
dev.off()


# ----------------------- TRAINING PREDICTIONS FOR MOVIE SCANS --------------
#install.packages("dplyr") ## install
library(dplyr)
library(ggplot2)
library(extrafont)

training_movie$FC <- NULL
## SUBSET of movie scans by ageGroup
training_movie_6 = subset(training_movie, ageGroup == "6")
training_movie_7 = subset(training_movie, ageGroup == "7")
training_movie_8 = subset(training_movie, ageGroup == "8")
training_movie_9 = subset(training_movie, ageGroup == "9")
training_movie_10 = subset(training_movie, ageGroup == "10")
training_movie_11 = subset(training_movie, ageGroup == "11")
training_movie_12 = subset(training_movie, ageGroup == "12")
training_movie_13 = subset(training_movie, ageGroup == "13")
training_movie_14 = subset(training_movie, ageGroup == "14")
training_movie_15 = subset(training_movie, ageGroup == "15")
training_movie_16 = subset(training_movie, ageGroup == "16")
training_movie_17 = subset(training_movie, ageGroup == "17")


#-- 6 year olds
group6 <- training_movie_6 %>% group_by(iteration)
head(group6)
pct.byIter6 <- as.data.frame(summarise(group6, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter6)
str(pct.byIter6)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result6 <- as.data.frame(summarise(pct.byIter6, pct.movie = mean(pct.movie),
                                   stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result6
pct.byIter6$ageGroup <- 6
head(pct.byIter6)



#-- 7 year olds
group7 <- training_movie_7 %>% group_by(iteration)
head(group7)
pct.byIter7 <- as.data.frame(summarise(group7, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter7)
str(pct.byIter7)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result7 <- as.data.frame(summarise(pct.byIter7, pct.movie = mean(pct.movie),
                                   stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result7
pct.byIter7$ageGroup <- 7
head(pct.byIter7)

#-- 8 year olds
group8 <- training_movie_8 %>% group_by(iteration)
head(group8)
pct.byIter8 <- as.data.frame(summarise(group8, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter8)
str(pct.byIter8)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result8 <- as.data.frame(summarise(pct.byIter8, pct.movie = mean(pct.movie),
                                   stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result8
pct.byIter8$ageGroup <- 8
head(pct.byIter8)


#-- 9 year olds
group9 <- training_movie_9 %>% group_by(iteration)
head(group9)
pct.byIter9 <- as.data.frame(summarise(group9, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter9)
str(pct.byIter9)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result9 <- as.data.frame(summarise(pct.byIter9, pct.movie = mean(pct.movie),
                                   stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result9
pct.byIter9$ageGroup <- 9
head(pct.byIter9)

#-- 10 year olds
group10 <- training_movie_10 %>% group_by(iteration)
head(group10)
pct.byIter10 <- as.data.frame(summarise(group10, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter10)
str(pct.byIter10)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result10 <- as.data.frame(summarise(pct.byIter10, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result10
pct.byIter10$ageGroup <- 10
head(pct.byIter10)


#-- 11 year olds
group11 <- training_movie_11 %>% group_by(iteration)
head(group11)
pct.byIter11 <- as.data.frame(summarise(group11, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter11)
str(pct.byIter11)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result11 <- as.data.frame(summarise(pct.byIter11, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result11
pct.byIter11$ageGroup <- 11
head(pct.byIter11)


#-- 12 year olds
group12 <- training_movie_12 %>% group_by(iteration)
head(group12)
pct.byIter12 <- as.data.frame(summarise(group12, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter12)
str(pct.byIter12)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result12 <- as.data.frame(summarise(pct.byIter12, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result12
pct.byIter12$ageGroup <- 12
head(pct.byIter12)


#-- 13 year olds
group13 <- training_movie_13 %>% group_by(iteration)
head(group13)
pct.byIter13 <- as.data.frame(summarise(group13, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter13)
str(pct.byIter13)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result13 <- as.data.frame(summarise(pct.byIter13, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result13
pct.byIter13$ageGroup <- 13
head(pct.byIter13)



#-- 14 year olds
group14 <- training_movie_14 %>% group_by(iteration)
head(group14)
pct.byIter14 <- as.data.frame(summarise(group14, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter14)
str(pct.byIter14)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result14 <- as.data.frame(summarise(pct.byIter14, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result14
pct.byIter14$ageGroup <- 14
head(pct.byIter14)

#-- 15 year olds
group15 <- training_movie_15 %>% group_by(iteration)
head(group15)
pct.byIter15 <- as.data.frame(summarise(group15, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter15)
str(pct.byIter15)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result15 <- as.data.frame(summarise(pct.byIter15, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result15
pct.byIter15$ageGroup <- 15
head(pct.byIter15)



#-- 16 year olds
group16 <- training_movie_16 %>% group_by(iteration)
head(group16)
pct.byIter16 <- as.data.frame(summarise(group16, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter16)
str(pct.byIter16)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result16 <- as.data.frame(summarise(pct.byIter16, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result16
pct.byIter16$ageGroup <- 16
head(pct.byIter16)

#-- 17 year olds
group17 <- training_movie_17 %>% group_by(iteration)
head(group17)
pct.byIter17 <- as.data.frame(summarise(group17, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter17)
str(pct.byIter17)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result17 <- as.data.frame(summarise(pct.byIter17, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result17
pct.byIter17$ageGroup <- 17
head(pct.byIter17)

# Create final data frame

training_movie_table <- rbind(result6, result7, result8, result9, result10, result11, result12, result13, result14, result15, result16, result17)
age <- c(6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17)
training_movie_table$age <- age
prediction <- rep("movie", 12)
training_movie_table$prediction <- prediction
write.csv(training_movie_table, file="training_movie_table.csv", row.names=FALSE)


# Data frame with % mean accuracy across age and iterations
training_movie_percentIter <- rbind(pct.byIter6, pct.byIter7, pct.byIter8, pct.byIter9, pct.byIter10, pct.byIter11, pct.byIter12, pct.byIter13, pct.byIter14, pct.byIter15, pct.byIter16, pct.byIter17)
head(training_movie_percentIter)
write.csv(training_movie_percentIter, file="training_movie_percentIter.csv", row.names=FALSE)


##########  STEP 3: GENERATE THE PLOT ##########  
library(ggplot2)
library(ggsignif)
setwd("/Users/ss2569/Desktop/PRIMENET_NeuroImage_onlyCortex/train_data+pred")
training_pred <- read.csv("training_movie_table.csv", header=TRUE)
sapply(training_pred, class)
training_pred$age = factor(training_pred$age)
levels(training_pred$age)
training_pred$pct.movie = training_pred$pct.movie*100
training_pred$stderr = training_pred$stderr*100

sapply(training_pred, class)
training_pred$age = factor(training_pred$age)
levels(training_pred$age)

head(training_pred)
# get the limits for the error bars
limits <- aes(ymax = training_pred$pct.movie+ training_pred$stderr, ymin = training_pred$pct.movie - training_pred$stderr)
head(limits)

# create the graph itself
p <- ggplot(training_pred, aes(prediction, pct.movie, fill=age)) 

p
dodge <- position_dodge(width=0.9)
p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge") 
p = p + geom_bar(position=dodge, stat="identity") + 
  geom_errorbar(limits, position=dodge, width=0, size=0.8) +  theme_classic()+
  labs(x = "", y = "", fill = "") + coord_cartesian(ylim=c(0,100)) +
  theme(axis.title.x = element_text(size=15, face="bold", vjust=-0.45,family="Arial")) +
  theme(axis.text.x = element_text(size=15,vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=15, vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=15,vjust=1,family="Arial")) +
  theme(legend.text = element_text(size=15,vjust=1,family="Arial")) +
  theme(legend.title = element_text(size=15, face="bold", vjust=1,family="Arial"))+ 
  scale_y_continuous(breaks = c(0, 25,50, 75, 100)) +
  scale_fill_manual(values = c("#C8DCDE", "#BAD6DC", "#AFD2DA", "#A4CDD8", "#96C7D5", "#87C1D3", "#7ABCD1", "#6CB7CF", "#62B3CE",
                               "#58AFCD", "#4FAACC", "#4AA7CB")) 
p


png("training_predictions_movie_onlyCortex.png", width = 8, height = 4, units = 'in', res = 800)
p # Make plot
dev.off()




#---------------------------------------------------------------
#--------- Training Data: Plot ROC Curves per Age Group --------
#---------------------------------------------------------------
# ---- Create dataset with fitted values, task and age Group
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+fitted_training")
iter.names = c("0502835243", "0467929760", "0075433593", "0081367901", "0067218361", "0271765533", "0932163871", "0874185981", "0359195918", "0795717319", "0703689416", "0068879024", "0313185196",
               "0350949624", "0349302235", "0323284385", "0320499505", "0305633911", "0304964715", "0294176288", "0778040041", "0767475693", "0185908601", "0185735405", "0271081999", "0288986044", "0438175135", "0234305921",
               "0792682876", "0505067703", "0950893510", "0223317707", "0184681583", "0862018675", "0650992289", "0884674818", "0111711250", "0361210422", "0352658497", "0151607153", "0310884148", "0589399565", "0574684129",
               "0420267915", "0388651502", "0339470578", "0296435206", "0749148665", "0451547534", "0401771509", "0447397156", "0436522405", "0676346329", "0625688625", "0517876171", "0576928207", "0441274611", "0464806403",
               "0512437223", "0491657323", "0345613067", "0833559338", "0767230889", "0171830453", "0484457648", "0007435722", "0610728389", "0155232164", "0110237135", "0156604643", "0434988068", "0417401842", "0415139592",
               "0405137361", "0696727582", "0622691892", "0332134390", "0898711368", "0823401448", "0195799320", "0161874027", "0139253763", "0097338321", "0064473194", "0592080112", "0484281965", "0395606991", "0385104680",
               "0372085461", "0316343164", "0709497200", "0699425679", "0497881262", "0297479673", "0090168803", "0571316790", "0571271837", "0562984504", "0461405714", "0446985336", "0569062623", "0469031489", "0805822494",
               "0798699474", "0981666225", "0045929047", "0258740719", "0222370375", "0210300185", "0791790515", "0957173176", "0025453195", "0047109732", "0001720344", "0828948203", "0820281040", "0791799737", "0767459518",
               "0932848775", "0880908719", "0866323305", "0709476321", "0403128610", "0908197645", "0885365031", "0102002121", "0042185502", "0299980167", "0980453857", "0742757636", "0148654341", "0118616003", "0721844091",
               "0227326880", "0210373620", "0821156393", "0791608078", "0748962014", "0999034363", "0573591086", "0876726937", "0764197302", "0530855212", "0424490159", "0619026578", "0111053831", "0734623746", "0330261458",
               "0512840476", "0548811647", "0260729079", "0432097258", "0379109634", "0231037514", "0201106669", "0406853045", "0706168444", "0662986597", "0299904919", "0216740449", "0637678243", "0350892582", "0342746159",
               "0286301558", "0623853079", "0424911395", "0988984044", "0274100565", "0645047465", "0684232507", "0732525242", "0744713231", "0732799220", "0736218518", "0725815706", "0588982082", "0645114181", "0597152278",
               "0718862852", "0173011426", "0145407157", "0607734796", "0064760195", "0047415563", "0559899169", "0536992959", "0365064896", "0295213151", "0289830366", "0218211665", "0214584234", "0207658427", "0195485808",
               "0194542311", "0193146110", "0189940096", "0186787463", "0186613770", "0141119834", "0130580495", "0125369136", "0110256821", "0109094713", "0108421784", "0092418161", "0075613241", "0061753975", "0049905189",
               "0914664721", "0906690106", "0677542740", "0816518103", "0909210569", "0587349004", "0520336936", "0136717592", "0372929374", "0968456869", "0485813875", "0665010190", "0624481718", "0776971777", "0774475379",
               "0757847653", "0723422908", "0672691085", "0645123675", "0260777731", "0256533715", "0983381498", "0979532442", "0972075012", "0934671248", "0228750185", "0745223926", "0654725620", "0363274846", "0490220459",
               "0353769960", "0517314452", "0113904516", "0929135351", "0876121339", "0848019624", "0845259347", "0818612676", "0018597005", "0018324833", "0950480564", "0949857330", "0947960372", "0941889905", "0941883162",
               "0923539690", "0923215787", "0688116397", "0080746803", "0834557965", "0834199850", "0359577228", "0274371143", "0953233377", "0003852967", "0600722973", "0111960180", "0560206584", "0548224559", "0548186309",
               "0543239355", "0243268679", "0051132051", "0961488254", "0123737367", "0738334251", "0943590131", "0156447480", "0144343729", "0058120339", "0780750383", "0291415519", "0281133770", "0082433341", "0938243672",
               "0726208654", "0041368181", "0162378804", "0528248905", "0518831290", "0698860769", "0598634749", "0597622738", "0596900471", "0596395067", "0580644198", "0577765984", "0559468200", "0912362446", "0188244307",
               "0502037339", "0415572324", "0411372947", "0590040967", "0250886882", "0195866786", "0336417151", "0327951672", "0317027558", "0315845983", "0283593850", "0367855633", "0367652695", "0010753793", "0007472944",
               "0007116798", "0006230121", "0002358238", "0062757053", "0711739225", "0081612248", "0784933422", "0771526050", "0953062062", "0239617628", "0256336821", "0208545521", "0016552474", "0404150614", "0021732483",
               "0294492012", "0090689440", "0235653753", "0016291686", "0115542817", "0891728373", "0880853529", "0861209740", "0854683945", "0728725648", "0960035330", "0820026760", "0782361141", "0213028893", "0168973325",
               "0698266300", "0009899489", "0108429422", "0395826656", "0303656778", "0892069255", "0797043648", "0152039694", "0100072108", "0270254083", "0967561790", "0913807976", "0909058042", "0414813743", "0280959281",
               "0368209776", "0353495001", "0343110385", "0299110243", "0115676912", "0581926104", "0360245425", "0154766815", "0113176025", "0345811287", "0688435893", "0801545271", "0800910131", "0964173663",
               "0337162285", "0464826646", "0706527177", "0602187476", "0067636814", "0608072101", "0989496339", "0891198420", "0261897477", "0250126192", "0910812987", "0656655546", "0498175912", "0411432846",
               "0719510067", "0066257163", "0636589892", "0518595521", "0454975550", "0693079360", "0933826285", "0003352358", "0130064763", "0981970130", "0978995209", "0419944692", "0558354897", "0542974185",
               "0106562739", "0774889740", "0769690444", "0288546224", "0734763975", "0705044294", "0646512205", "0175167119", "0926075133", "0918879818", "0505225747", "0497164738", "0455016291", "0593741796",
               "0569426327", "0169993564", "0665476500", "0075961825", "0368329214", "0931067867", "0101356296", "0607068647", "0606756005", "0291205261", "0149784255", "0265962185", "0251319768", "0270787757",
               "0184304378", "0664810126", "0664537498", "0599486520", "0300488203", "0025878878", "0723748319", "0972252127", "0643623714", "0257638085", "0197961031", "0143314878", "0869254885", "0166165003",
               "0654089567", "0120380729", "0049959716", "0097050068", "0021577134", "0021295352", "0021000309", "0784271604", "0730163581", "0871004546", "0868594107", "0859839327", "0859824054", "0853209209",
               "0947844886", "0730912644", "0716945881", "0710341077", "0563887441", "0473002363", "0067702788", "0961563482", "0588175003", "0575251236", "0866417690", "0827476684", "0826964430", "0814356849",
               "0384074897", "0371831081", "0407280635", "0106357074", "0958522168", "0910599504", "0662881312", "0569674150", "0607972074", "0393073741", "0392741908", "0555293690", "0170303674", "0036995624",
               "0849458961", "0691572959", "0686477091", "0923855676", "0885195846", "0903128383", "0176215779", "0070092576", "0848863113", "0681083330", "0818615169", "0818512096", "0896447549", "0859274750",
               "0803151573", "0155366067", "0913406115", "0895055920", "0828397571", "0315134867", "0114308202", "0102379182", "0882921242", "0439389206", "0010370110", "0396890380", "0385277089", "0248438407",
               "0203695682", "0811068583", "0785163137", "0768713782", "0040921529", "0025510194", "0879735383", "0826895789", "0311485280", "0625552234", "0556924416", "0521555935", "0354759904", "0961763452",
               "0246409888", "0208207891", "0197889392", "0190429494", "0464478815", "0929553898", "0894127490", "0625202066", "0591169359", "0546170603", "0899956372", "0854453152", "0844068349", "0915176077",
               "0668581038", "0660515119", "0638046686", "0614467201", "0591711421", "0574500696", "0557754181", "0932313383", "0932142611", "0931878622", "0889940406", "0872266709", "0862046719", "0365799337",
               "0214567867", "0055167895", "0161249837", "0239883386", "0230381314", "0168053755", "0751992273", "0865225092", "0737721357", "0185143763", "0184843268", "0184117169", "0823885326", "0778731122",
               "0778441395", "0769588616", "0177611531", "0166625315", "0423482685", "0632181379", "0365066796", "0362224359", "0351372265", "0351334674", "0328519971", "0315066121", "0292558946", "0274097990",
               "0269234686", "0265217413", "0229692711", "0214856319", "0061273731", "0061025129", "0037085603", "0028323309", "0025409469", "0449543137", "0416171703", "0395362302", "0488254831", "0487822888",
               "0454417511", "0454156286", "0430965303", "0173697962", "0091740064", "0080340172", "0080097486", "0039836031", "0213147541", "0616215363", "0998237339", "0085110800", "0059248452", "0040003217",
               "0031179138", "0017900784", "0015749596", "0014531772", "0699588400", "0693985245", "0669354530", "0669009074", "0777071308", "0128357015", "0874506863", "0665300550", "0957457535", "0469488044",
               "0377012648", "0348573407", "0258250097", "0477342261", "0385886974", "0342712659", "0342313337", "0335168729", "0451788418", "0392973381", "0735273549", "0735070359", "0692492234", "0690133779",
               "0684861141", "0675478933", "0673004241", "0672920485", "0672672753", "0638359096", "0635066107", "0632480725", "0622392640", "0611848795", "0611739271", "0762145616", "0705536281", "0663954171",
               "0027761276", "0412692537", "0389646791", "0837609545", "0534805169", "0642444791", "0726140041", "0593222936", "0939719025", "0334074571", "0260348708", "0916462936", "0773863392", "0157240326",
               "0095703948", "0087623851", "0227923540", "0012795427", "0559021142", "0113561474", "0438286956", "0722493079", "0633413057", "0571754866", "0585433799", "0584840825", "0178562596", "0944624322",
               "0875725323", "0849038839", "0645013036", "0016200537", "0972377594", "0499595874", "0432559595", "0354747844", "0341410261", "0288169439", "0206278373", "0105677281", "0065710593", "0044116094",
               "0017742699", "0827224685", "0661270601", "0655751383", "0640261437", "0605444062", "0601865087", "0594262717", "0587885236", "0586405213", "0580972994", "0575282551", "0566127549", "0555991273",
               "0452039227", "0376620465", "0692791730", "0100272790", "0097894330", "0075728164", "0074037649", "0071374923", "0060621569", "0040112666", "0018890681", "0013269555", "0004801442", "0427158407",
               "0426713948", "0397040911", "0396703813", "0367427305", "0339489459", "0337011626", "0332805953", "0327084629", "0319445649", "0306222103", "0303537451", "0291765135", "0291346025", "0290911576",
               "0277926315", "0260449472", "0255126195", "0255042083", "0557971773", "0555921183", "0481617902", "0477408851", "0474101867", "0471542564", "0440899500", "0397878598", "0391232616", "0381457967",
               "0376426656", "0341221273", "0333714579", "0313008155", "0303918147", "0303583522", "0269197338", "0268842865", "0035044308", "0032662864", "0028427331", "0025471281", "0016202840", "0015667136",
               "0014435309", "0910342498", "0908251878", "0906475139", "0905192336", "0904585514", "0904311153", "0903061367", "0903001421", "0902206567", "0901835474", "0900047937", "0900006915", "0885416199",
               "0853233831", "0853118921", "0833234346", "0832897201", "0783899944", "0781332690", "0781157049", "0764580793", "0762599810", "0747725368", "0747286448", "0728224131", "0727538604", "0715722550",
               "0715361367", "0712659814", "0705296765", "0705001258", "0697483617", "0694904100", "0694550716", "0689697788", "0669620640", "0668862079", "0935115563", "0934792174", "0828359098", "0827330957",
               "0784050691", "0778508239", "0436382761", "0435854110", "0391483193", "0648406254", "0648285897", "0591333202", "0388608886", "0386124702", "0375956486", "0375698790", "0375144527", "0367732674",
               "0347933457", "0346077549", "0322683532", "0322441750", "0319792979", "0319158705", "0310627503", "0292844238", "0292730864", "0291984585", "0289573167", "0273335759", "0175543054", "0847796518",
               "0785202312", "0784533019", "0784118162", "0761300529", "0592299756", "0591509553", "0589486661", "0555069404", "0550775307", "0545647838", "0535746479", "0507861245", "0085807303", "0471097448",
               "0471032358", "0471015107", "0338518552", "0331931559", "0726292065", "0915099924", "0852539656", "0975069487", "0510646779", "0504490413", "0652315583", "0496886457", "0496588259", "0358744189",
               "0617478933", "0615564494", "0613114246", "0610298359", "0557680960", "0553229794", "0553041195", "0552355916", "0539205948", "0536978927", "0536636288", "0531522508", "0526994677", "0522842423",
               "0522805666", "0520512775", "0513018700", "0498319429", "0462301310", "0460934084", "0112412718", "0102971892", "0525847038", "0350431810", "0327267892", "0314447512", "0314246778", "0613781347",
               "0613576506", "0492479567", "0236812696", "0227564350", "0368202855", "0366199929", "0350746053", "0213246570", "0267332373", "0260377592", "0224981721", "0174265719", "0171580002", "0171238065",
               "0170844937", "0307358041", "0288618469", "0288244238", "0279478592", "0279208102", "0209739921", "0172088789", "0171813626", "0158683474", "0156942982", "0646437467", "0646276340", "0587507224",
               "0390213502", "0375284668", "0138723382", "0472012301", "0449670662", "0449635783", "0449220629", "0105130241", "0104764318", "0104371458", "0157996673", "0575278212", "0789104585", "0200225261",
               "0219397210", "0201057741", "0153947173", "0153590441", "0216646807", "0213956005", "0117055839", "0931242671", "0242110772", "0482597750", "0476090782", "0471027864", "0469072230", "0466586182",
               "0462520504", "0459213310", "0438677396", "0435919212", "0222871391", "0959339700", "0440952129", "0789386272", "0775702210", "0766021151", "0752391210", "0749870421", "0155136535", "0116635061",
               "0888606945", "0888168352", "0870847749", "0857292035", "0837289057", "0797907823", "0790267823", "0782753147", "0018189328", "0888183832", "0758869275", "0458937856", "0458868167", "0743473692",
               "0941706381", "0048191530", "0020954608", "0104000607", "0375976441", "0375976188", "0511482095", "0486771172", "0465768347", "0796643549", "0451848701", "0672794320", "0155995138", "0963985531",
               "0003151058", "0002810683", "0990608988", "0083129848", "0010462417", "0748181154", "0740313301", "0117898255", "0111130179", "0275361563", "0245007257", "0242923597", "0242586848", "0523944148",
               "0515140504", "0617242112", "0768346323", "0768012610", "0763733615", "0763540205", "0728141102", "0704775141", "0670172451", "0518134903", "0512091357", "0507857197", "0554512651", "0543008251",
               "0530733969", "0587429561", "0587338820", "0507274309", "0436041300", "0434627806", "0424789047", "0375915835", "0366593746", "0680646483", "0302980399", "0302834709", "0302359912", "0794171337",
               "0646225960", "0226139452", "0277599516", "0310127278", "0631265815", "0630223913", "0541659207", "0258651939", "0232169864", "0292458741", "0292158584", "0472610983", "0472609596", "0411260877")

pb <- txtProgressBar(0, length(iter.names), style = 3) 
for (name in iter.names){
  setTxtProgressBar(pb, name)
  filenames <- list.files("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+fitted_training",
                          pattern=name, full.names=FALSE); fittedval = filenames[1]; beh = filenames[2]
  trainfitted <- read.csv(fittedval, header=TRUE, sep=",")
  behavior <- read.csv(beh, header=FALSE, sep=",")
  training_data = cbind(trainfitted$x, behavior)
  colnames(training_data) <- c("fittedvalue", "FC", "behavior", "subject")
  write.table(training_data, paste0("training_fittedValues__", name, ".csv"), row.names=FALSE, col.names=TRUE, sep=",")
}
close(pb)



# Upload all files with fitted values
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+fitted_training")
files = NULL; filesList = NULL
files = intersect(list.files(pattern = "training_fittedValues__"), list.files(pattern = ".csv"))
filesList <- lapply(files,function(i){
  read.csv(i, header=TRUE, sep = ",")
})

length(filesList)
beh_fitted = rbindlist(filesList)


# Create new column with age group
subjects6 <- c(1, 9, 41,  63, 66,  115,  122, 135, 149)
subjects7 <- c(15, 21, 25, 29, 32, 43, 44, 47, 53, 58, 62, 123, 124, 126, 140, 142, 106)
subjects8 <- c(4, 6, 7, 8, 27, 46, 50, 56, 59, 76, 80, 81, 84, 85, 102, 107, 112, 117, 128, 132, 136, 137, 144, 148, 153)
subjects9 <- c(13, 18, 22, 33, 38, 42, 51, 57, 65, 77, 92, 93, 104, 110, 130, 156)
subjects10 <- c(2, 12, 23, 24, 35, 54, 67, 75, 90, 91, 98, 105, 131, 139, 155, 157)
subjects11 <- c(3, 11, 19, 28, 36, 40, 49, 61, 72, 74, 82, 86, 96, 99, 101, 109, 116, 145, 146, 151)
subjects12 <- c(5, 10, 14, 26, 34, 94, 103, 120, 141)
subjects13 <- c(16, 20, 45, 55, 60, 70, 95, 100, 119, 129, 138, 152, 87)
subjects14 <- c(39, 48, 68, 79, 88, 89, 111, 150)
subjects15 <- c(17, 30, 52, 69, 73, 121, 147, 154)
subjects16 <- c(31, 71, 108, 113, 133, 134)
subjects17 <- c(37, 64, 78, 83, 97, 114, 118, 125, 127, 143)
subjects = c(subjects6, subjects7, subjects8, subjects9, subjects10, subjects11, subjects12, subjects13, subjects14, subjects15, subjects16, subjects17 )


group6 <- rep(6, length(subjects6))
group7 <- rep(7, length(subjects7))
group8 <- rep(8, length(subjects8))
group9 <- rep(9, length(subjects9))
group10 <- rep(10, length(subjects10))
group11 <- rep(11, length(subjects11))
group12 <- rep(12, length(subjects12))
group13 <- rep(13, length(subjects13))
group14 <- rep(14, length(subjects14))
group15 <- rep(15, length(subjects15))
group16 <- rep(16, length(subjects16))
group17 <- rep(17, length(subjects17))
group = c(group6, group7, group8, group9, group10, group11, group12, group13, group14, group15, group16, group17)


beh_fitted$ageGroup <- group[match(beh_fitted$subject, subjects)]
beh_fitted
#write.table(beh_fitted, paste0("training_fittedValues_iter1045", ".csv"), row.names=FALSE, col.names=TRUE, sep=",")



library(data.table)
library(ggpubr)
library(dplyr)

# ---- Create ROC plot
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+fitted_training")
training_fittedValues <- read.csv("training_fittedValues_iter1045.csv", header=TRUE)
str(training_fittedValues)
sapply(training_fittedValues, class)

training_fittedValues$behavior = as.factor(training_fittedValues$behavior)
training_fittedValues$subject = as.factor(training_fittedValues$subject)
training_fittedValues$ageGroup = as.factor(training_fittedValues$ageGroup)

head(training_fittedValues)
# Subset by age group
ageGroup6 = subset(training_fittedValues, ageGroup == 6)
ageGroup7 = subset(training_fittedValues, ageGroup == 7)
ageGroup8 = subset(training_fittedValues, ageGroup == 8)
ageGroup9 = subset(training_fittedValues, ageGroup == 9)
ageGroup10 = subset(training_fittedValues, ageGroup == 10)
ageGroup11 = subset(training_fittedValues, ageGroup == 11)
ageGroup12 = subset(training_fittedValues, ageGroup == 12)
ageGroup13 = subset(training_fittedValues, ageGroup == 13)
ageGroup14 = subset(training_fittedValues, ageGroup == 14)
ageGroup15 = subset(training_fittedValues, ageGroup == 15)
ageGroup16 = subset(training_fittedValues, ageGroup == 16)
ageGroup17 = subset(training_fittedValues, ageGroup == 17)


head(ageGroup6)

par(pty = "s") ## pty sets the aspect ratio of the plot region. Two options:
##                "s" - creates a square plotting region
##                "m" - (the default) creates a maximal plotting region
#roc(ageGroup6$behavior, ageGroup6$fittedvalue, plot=TRUE, legacy.axes=TRUE, xlab="False Positive Rate", ylab="True Positive Rate", col="#377eb8", lwd=4, print.auc=TRUE)

# Plotting multiple ROC curves
add_legend <- function(...) {
  opar <- par(fig=c(0, 1, 0, 1), oma=c(0, 0, 0, 0), 
              mar=c(0, 0, 0, 0), new=TRUE)
  on.exit(par(opar))
  plot(0,0, type='n', bty='n', xaxt='n', yaxt='n')
  legend(...)
}
pdf('rplot.pdf')
roc(ageGroup6$behavior, ageGroup6$fittedvalue, plot=TRUE, legacy.axes=TRUE, percent=FALSE, xlab="False Positive Rate", ylab="True Postive Rate", col="#377eb8", print.auc.y=6, print.auc.x=30, lwd=4, print.auc=TRUE)
plot.roc(ageGroup7$behavior, ageGroup7$fittedvalue, percent=FALSE, col="#006600", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=12, print.auc.x=30)
plot.roc(ageGroup8$behavior, ageGroup8$fittedvalue, percent=FALSE, col="#FF3633", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=17, print.auc.x=30)
plot.roc(ageGroup9$behavior, ageGroup9$fittedvalue, percent=FALSE, col="black", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=22, print.auc.x=30)
plot.roc(ageGroup10$behavior, ageGroup10$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
plot.roc(ageGroup11$behavior, ageGroup11$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
plot.roc(ageGroup12$behavior, ageGroup12$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
plot.roc(ageGroup13$behavior, ageGroup13$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
plot.roc(ageGroup14$behavior, ageGroup14$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
plot.roc(ageGroup15$behavior, ageGroup15$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
plot.roc(ageGroup16$behavior, ageGroup16$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
plot.roc(ageGroup17$behavior, ageGroup17$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)

#legend("topright", inset=c(-6.5,3), legend=c("p=.01", "p=.001", p='p=.05'), col=c("#377eb8","#FF3633", "#006600"), lwd=2)
#add_legend("top", legend=c("p=.05", "p=.01", "p=.001", "p=.0001", "p=.00001"), pch=20, col=c("#377eb8", "#FF3633", "#006600","black", "deeppink3"),
#           horiz=TRUE, bty='n', cex=0.8) # "bottomright", "bottom", "bottomleft", "left", "topleft", "top", "topright", "right" and "center"
dev.off()
par(pty = "m")


devtools::install_github("stan-dev/rstan", ref = "develop", subdir = "rstan/rstan")

head(training_fittedValues)
training_fittedValues$Age = training_fittedValues$ageGroup
sapply(training_fittedValues, class)
#---- ROC Curves with ggplot
library(viridis)
library(plotROC)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+fitted_training")
#pdf("OutputROC/ROC_SVM_term2_N125_80perc_all_CV--3e-07-LOOCV-157_train_fittedValues_1598pvalues.png")
ROCAge <- ggplot(training_fittedValues, aes(d = behavior, m = fittedvalue, colour=Age)) + 
  geom_roc(n.cuts=0, lwd =2) + theme_classic() + theme(legend.position="right") + #scale_colour_viridis_d(option = "plasma", direction =1) +
  #scale_colour_manual(values = c("#CED4DF", "#BFC4CE", "#B2B6BF", "#A4A8AF", "#919499", "#7D7F82", "#6A6B6D", "#565659", "#444546", "#333335", "#1F1F20", "#0A0A0B")) +
  scale_colour_manual(values = c("#C8DCDE", "#BAD6DC", "#AFD2DA", "#A4CDD8", "#96C7D5", "#87C1D3", "#7ABCD1", "#6CB7CF", "#62B3CE","#58AFCD", "#4FAACC", "#4AA7CB")) +
  labs(x = "False Positive Rate", y = "True Positive Rate", fill = "Age" ) +
  theme(axis.title.x = element_text(size=15, vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=15, vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=15, vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=15, vjust=1,colour="black",family="Arial")) +
  theme(axis.line = element_line(colour = "black", size = 1)) +
  theme(axis.ticks.y = element_line(colour = "black", size=1), axis.ticks.length = unit(.2, "cm"),
        axis.ticks.x = element_line(colour = "black", size=1))+
  geom_abline(color="black", linetype="dashed", size=1)
ROCAge
#dev.off()

png("OutputROC/ROC_training_fittedValues_iter1045.png", width = 5, height = 4, units = 'in', res = 300)
ROCAge
dev.off()





# --------------- TESTING DATA BEGINS HERE -------------------

#---------------------------------------------------------------
#--------- Testing Data: Merge behavior & predictions ----------
#---------------------------------------------------------------
# In SVM: rest = 1, movie = 2
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+predictions_test")
setwd("/Users/ss2569/Desktop/PRIMENET_NeuroImage_onlyCortex/test_data+pred")
#iter.names = c("0053334204")
iter.names = c("0053334204", "0154618127", "0318902978", "0380208018", "0427744164", "0463507329", "0484523452", "0485360435", "0486777338", "0539128390", "0059395620", 
               "0173589794", "0264304179", "0320022089", "0362030707", "0382560372", "0382579046", "0384948992", "0387045920", "0407090699", "0407108472", "0504587204", 
               "0551119274", "0882210460", "0232688233", "0234317952", "0237577048", "0237817168", "0238660009", "0241513728", "0242753512", "0244376097", "0244662287",
               "0246326917", "0246340624", "0247560265", "0247596581", "0247624809", "0247660322", "0248767289", "0248800057", "0258422928", "0258679186", "0270479039", 
               "0270658785", "0480925733", "0765353246", "0766933124", "0781035658", "0781638339", "0791654228", "0811618048", "0811673769", "0813185300", "0813653455", 
               "0813692092", "0814931232", "0815026554", "0815268513", "0815566562", "0816162687", "0817040539", "0817064278", "0823717723", "0824097256", "0824586862", 
               "0824640737", "0827501672", "0827504223", "0830208272", "0830208319", "0857531322", "0876699730", "0878978526", "0091831923", "0091890552", "0093017529", 
               "0100468404", "0105625740", "0157972092", "0163445296", "0164261907", "0182788974", "0200081538", "0200618828", "0210822039", "0214519995", "0219263132", 
               "0232189273", "0232228846", "0235372381", "0237112845", "0241478668", "0243740619", "0245915793", "0247313870", "0248045049", "0254069275", "0269145676", 
               "0269996404", "0270032997", "0270053565", "0273914243", "0275114332", "0275413707", "0280671402", "0285853229", "0286722840", "0291541646", "0292016063", 
               "0299327646", "0301464171", "0304933084", "0312141636", "0312869832", "0341931838", "0342138652", "0371431523", "0371615031", "0374828981", "0391242073", 
               "0417776720", "0419141386", "0997262563", "0059643650", "0082009280", "0085678436", "0179714768", "0180462762", "0181295002", "0188109706", "0191096531", 
               "0194596182", "0198463235", "0198583293", "0199199095", "0199309015", "0199353502", "0199543522", "0199879888", "0202267466", "0210739032", "0219783301", 
               "0223201173", "0223282092", "0226626695", "0231729443", "0231759144", "0234021747", "0238188518", "0249744209", "0251509648", "0254474748", "0259858584", 
               "0288174888", "0289069782", "0295816385", "0303993278", "0338647795", "0362200578", "0368806353", "0377837341", "0414325501", "0718508213", "0719931717", 
               "0731815155", "0733744384", "0735443173", "0737401460", "0737771611", "0757726460", "0770654049", "0797245797", "0807876150", "0068034159", "0104894062", 
               "0128175825", "0372472680", "0375948829", "0386191094", "0389551784", "0405754189", "0432668652", "0436425535", "0437793663", "0444785033", "0448348033", 
               "0455119101", "0456373211", "0458109910", "0460787934", "0470005134", "0470318624", "0470597763", "0470680933", "0473299739", "0474724891", "0478054302", 
               "0481246044", "0482907334", "0484138098", "0489158123", "0496815134", "0500235339", "0501636285", "0507190679", "0511861927", "0513819106", "0523015471", 
               "0527468151", "0529463800", "0530449762", "0534706071", "0534937049", "0537971995", "0564722986", "0575719496", "0580150619", "0580744224", "0587994489", 
               "0588667594", "0591909886", "0616455215", "0880643090", "0040161071", "0043744980", "0110225425", "0153209707", "0164724829", "0191377075", "0204610246", 
               "0210664188", "0212164124", "0212766563", "0292744892", "0292780541", "0295442640", "0309126381", "0341838041", "0376695282", "0482034492", "0485167919", 
               "0488085221", "0494995227", "0495016538", "0501391478", "0502916252", "0519252153", "0529416364", "0551956170", "0552263572", "0559129972", "0560361522", 
               "0561186384", "0562246369", "0563082575", "0565915394", "0570073373", "0580580279", "0584241062", "0586861904", "0605832136", "0613773791", "0620123505", 
               "0641076953", "0647138687", "0659979928", "0664945318", "0786172397", "0847240085", "0911854437", "0948676186", "0987184388", "0989679159", "0554588846", 
               "0743883522", "0748683387", "0749027605", "0750210281", "0753759267", "0755197726", "0758249937", "0759147095", "0765907716", "0765931196", "0770578606", 
               "0772082962", "0779314922", "0796971188", "0810201590", "0813493457", "0813936126", "0817873415", "0826379149", "0828473870", "0828510753", "0829311168", 
               "0831180435", "0831657645", "0833296812", "0833425892", "0837027849", "0838136061", "0854599380", "0874366680", "0876824939", "0879545396", "0921583895", 
               "0922419267", "0924986165", "0925182374", "0927039676", "0927643779", "0927962338", "0929463109", "0930368575", "0934450616", "0934732669", "0935440048", 
               "0936198872", "0974918152", "0977309511", "0985661445", "0985862284", "0052626218", "0073017333", "0130817058", "0150018994", "0171172820", "0198188135", 
               "0228213524", "0228231591", "0339511430", "0339989166", "0356607214", "0356735030", "0367297437", "0370516811", "0375400749", "0381797251", "0426971314", 
               "0484889116", "0525266389", "0603372810", "0621259380", "0622196947", "0622239081", "0677499740", "0679042063", "0688387478", "0689062314", "0695354685", 
               "0695382410", "0695829722", "0722592818", "0734215348", "0739025986", "0739234676", "0747231396", "0754022085", "0754210495", "0770499480", "0774723418", 
               "0870539227", "0961549425", "0963293239", "0994325813", "0078106924", "0610966551", "0624954287", "0644192298", "0653050026", "0667906148", "0688114524", 
               "0015959991", "0020452132", "0029720035", "0030471148", "0058487347", "0059772098", "0063917455", "0120847287", "0155980698", "0179838112", "0188327889", 
               "0190410595", "0192892328", "0196179451", "0234959939", "0234991147", "0250233478", "0254664184", "0255756634", "0261412898", "0266768755", "0270298520", 
               "0271298488", "0275501070", "0276901448", "0283065410", "0297717376", "0297726516", "0311213582", "0313632419", "0316616534", "0322256760", "0322682274",
               "0323330941", "0323852731", "0324435556", "0324614594", "0325020955", "0325519415", "0336241970", "0362344516", "0365176075", "0365686980", "0379718233", 
               "0379720182", "0739081023", "0898042991", "0929725960", "0940629622", "0999314476", "0827533576", "0005592616", "0007677584", "0009371511", "0012447709", 
               "0027588371", "0030635400", "0035052275", "0041377754", "0044101034", "0051268082", "0064317409", "0094679918", "0218078352", "0257881458", "0271496745", 
               "0294762820", "0507856313", "0514386996", "0514529559", "0540298506", "0545162787", "0571633840", "0574256230", "0575458714", "0588465946", "0633066265", 
               "0680528291", "0694844239", "0703131012", "0707520372", "0710352715", "0713391941", "0835168921", "0842857863", "0854442700", "0855981282", "0904595715", 
               "0905019028", "0909459704", "0910717602", "0922736235", "0931068954", "0946840238", "0951990209", "0966518402", "0976429680", "0976947346", "0977665921", 
               "0987183453", "0043746083", "0045171380", "0045707669", "0115049732", "0139615024", "0140055111", "0174866274", "0179977676", "0216181498", "0217267068", 
               "0221539606", "0273851184", "0323976552", "0325496658", "0326864191", "0376961542", "0389293346", "0413842531", "0414718021", "0967143196", "0989843486", 
               "0124448377", "0414607109", "0717772551", "0892387710", "0267065526", "0585394338", "0569519314", "0572067217", "0590011828", "0741234179", "0775467522", 
               "0953998736", "0509380826", "0518128111", "0518282047", "0518816821", "0519094156", "0519187162", "0519188070", "0519203123", "0519361225", "0519914230", 
               "0520391334", "0520726274", "0522042364", "0528241830", "0535041346", "0541132839", "0542238236", "0545870438", "0546542262", "0549324903", "0550091547", 
               "0557021427", "0557079006", "0583204389", "0589078919", "0591972631", "0598467771", "0602060729", "0622022673", "0622028867", "0622447462", "0803722432", 
               "0833560049", "0842729176", "0843928737", "0040815909", "0598706256", "0599155774", "0599484754", "0641605961", "0642619927", "0209561566", "0266915391", 
               "0266918698", "0848887711", "0848920659", "0849226023", "0850254442", "0850265146", "0850487484", "0851085122", "0851107734", "0851121952", "0851189313", 
               "0851247650", "0859107024", "0867633597", "0874630221", "0874755499", "0880498594", "0003215540", "0008249400", "0023581611", "0075353448", "0077801765", 
               "0973863290", "0976446156", "0976459755", "0978254817", "0982535940", "0988902862", "0003135662", "0017126959", "0021372924", "0024188283", "0024639286", 
               "0026648585", "0033999740", "0035079655", "0062988686", "0088474210", "0151788695", "0167829061", "0175685686", "0194863497", "0258714129", "0293421589", 
               "0326718657", "0372723309", "0376743860", "0380141226", "0381567048", "0404443559", "0480403738", "0513050412", "0525041547", "0547953639", "0553683751", 
               "0596828389", "0609848521", "0628219639", "0631634648", "0639275863", "0713923874", "0716688597", "0727646945", "0765702589", "0771887719", "0773608854", 
               "0774011842", "0775041590", "0848601534", "0851529369", "0873147675", "0910633153", "0918898768", "0924569646", "0931954234", "0932599338", "0995199173", 
               "0999439413", "0001060147", "0002154229", "0010344278", "0015753285", "0015800378", "0029436073", "0049965531", "0052522784", "0068111258", "0084670960", 
               "0096459586", "0102644595", "0126886705", "0159250290", "0162500500", "0164207899", "0171287516", "0176655249", "0178738968", "0183686058", "0184521961", 
               "0185234545", "0185458249", "0186682288", "0187441053", "0187795114", "0188775186", "0192522864", "0193661461", "0196213373", "0198404448", "0199889584", 
               "0204720356", "0216926627", "0233155475", "0244821603", "0272226950", "0274241259", "0282237518", "0287840253", "0323279722", "0409633410", "0413467418", 
               "0487928056", "0490571282", "0497280557", "0501829089", "0511005583", "0524640720", "0994860682", "0006413916", "0033626941", "0051768197", "0074310500", 
               "0079881642", "0091267132", "0109911939", "0122235762", "0126452729", "0152274088", "0156004404", "0156539792", "0157382372", "0162318577", "0165488785", 
               "0170563887", "0194347989", "0226993935", "0254056121", "0254884940", "0256630036", "0276720988", "0319857260", "0375311877", "0393517537", "0397749612", 
               "0404595312", "0425056170", "0436425749", "0450787715", "0493595733", "0514149302", "0555434258", "0608541517", "0641719155", "0693999766", "0701485508", 
               "0717488371", "0736950034", "0749484396", "0787475659", "0793987949", "0866746512", "0866756449", "0878038596", "0878083840", "0945801563", "0949609069", 
               "0955045352", "0963877379", "0007027992", "0024442356", "0027766639", "0033604578", "0040161222", "0072974446", "0090442145", "0115963080", "0157985208", 
               "0159699256", "0168171507", "0222159318", "0250640354", "0251924676", "0265140872", "0278126684", "0296294023", "0322364883", "0367910131", "0460453478", 
               "0517711008", "0531222452", "0540267889", "0542805573", "0603035803", "0603966624", "0629811575", "0632414894", "0683848520", "0688303167", "0695512907", 
               "0695536702", "0705342903", "0735832774", "0751982001", "0772987017", "0834528150", "0901704856", "0903299830", "0923229004", "0940510172", "0943236704", 
               "0956643917", "0963797055", "0980177110", "0981890128", "0989303066", "0992742472", "0993579726", "0997222167", "0000986323", "0010710731", "0025698150", 
               "0039132847", "0046051738", "0072701730", "0074698826", "0109107738", "0115711696", "0133978867", "0144371734", "0208039514", "0212221651", "0212845674", 
               "0262107799", "0313203488", "0368295568", "0373702483", "0424019800", "0432153487", "0459939959", "0474983263", "0494756567", "0498657131", "0502666677", 
               "0513363667", "0522961638", "0560535951", "0561602318", "0588492384", "0594894990", "0595567621", "0598757256", "0601084715", "0607027445", "0615581105", 
               "0645129156", "0653579357", "0686359943", "0690229234", "0751173364", "0778577999", "0783145589", "0789660768", "0801115448", "0834734094", "0854651934", 
               "0913025602", "0923815133", "0965697238", "0464542648", "0476229006", "0556713638", "0560971908", "0566441821", "0566703362", "0567658812", "0568897683", 
               "0583417549", "0584088016", "0585781664", "0585820564", "0586822091", "0587047224", "0587558773", "0590046671", "0594317933", "0605336831", "0606588891", 
               "0613727127", "0638795138", "0655747262", "0674741933", "0675425609", "0680783353", "0700328023", "0713693781", "0718378894", "0718820446", "0719237352", 
               "0719692772", "0719699058", "0722651687", "0731318716", "0733499522", "0733759887", "0738084930", "0751735088", "0793132273", "0370423516", "0370957585", 
               "0373973520", "0374089728", "0374307269", "0374587163", "0379123413", "0396627561", "0411388154", "0422669827", "0435546827", "0440488388", "0454130178", 
               "0460559668", "0462356312", "0466873883", "0467118139", "0515164096", "0517692879", "0517781420", "0518701402", "0518961122", "0529468073", "0530502407", 
               "0548080783", "0548762348", "0549211733", "0549257362", "0565346892", "0567530405", "0571573098", "0573149827", "0610036026", "0615009137", "0625717012", 
               "0627458864", "0634846583", "0661296012", "0669573037", "0669801188", "0672391263", "0673240580", "0676299158", "0127706652", "0129345602", "0130951589", 
               "0139424395", "0145997913", "0154722987", "0189460966", "0200494599", "0232776824", "0400568747", "0400868886", "0502895294", "0039203811", "0721086696", 
               "0917151369", "0919188072", "0928642529", "0935486809", "0936823573", "0937397199", "0949555973", "0956789706", "0004937969", "0999957274", "0243468433", 
               "0243740835", "0243779964", "0243803780", "0245095968", "0248614759", "0249601266", "0253121958", "0253720853", "0255203822", "0263551625", "0268937988", 
               "0274600332", "0276260954", "0278242117", "0286364132", "0294105522", "0305541275", "0306593420", "0308150191", "0311145761", "0328017669", "0032734284", 
               "0090878501", "0097207014", "0102235179", "0118025323", "0206147506", "0216829826", "0421267217", "0422241449", "0439568213", "0442664172", "0443422003", 
               "0443646038", "0444756413", "0444793796", "0451081547", "0468730203", "0484026156", "0484780721", "0499296780", "0507281374", "0526055655", "0535686058", 
               "0536142690", "0536162835", "0542841033", "0562397925", "0593311571", "0609819746", "0610701883", "0696865570", "0699851696", "0700232533", "0702200829", 
               "0702624673", "0712781740", "0755865616", "0765840068", "0774473352", "0775350055", "0775529337", "0775956052", "0776245423", "0781211182", "0788949807", 
               "0788952563", "0830495545", "0913683459", "0941653922", "0989167109", "0804276186", "0807614938", "0826583948", "0963459911")


pb <- txtProgressBar(0, length(iter.names), style = 3) 
for (name in iter.names){
  setTxtProgressBar(pb, name)
  filenames <- list.files("/Users/ss2569/Desktop/PRIMENET_NeuroImage_onlyCortex/test_data+pred",
                          pattern=name, full.names=FALSE); pred = filenames[2]; beh = filenames[1]
  train_predictions <- read.csv(pred, header=TRUE, sep=",")
  behavior <- read.csv(beh, header=FALSE, sep=",")
  training_data = cbind(train_predictions$x, behavior)
  colnames(training_data) <- c("prediction", "FC", "behavior", "subject")
  write.table(training_data, paste0("test_predictions__", name, ".csv"), row.names=FALSE, col.names=TRUE, sep=",")
}
close(pb)



# Upload all files with predictions
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh_test")
setwd("/Users/ss2569/Desktop/PRIMENET_NeuroImage_onlyCortex/test_data+pred")
files = NULL; filesList = NULL
files = intersect(list.files(pattern = "test_predictions__"), list.files(pattern = ".csv"))
filesList <- lapply(files,function(i){
  read.csv(i, header=TRUE, sep = ",")
})

length(filesList)
beh_predictions = rbindlist(filesList)


# Create new column with age group
subjects6 <- c(1, 9, 41,  63, 66,  115,  122, 135, 149)
subjects7 <- c(15, 21, 25, 29, 32, 43, 44, 47, 53, 58, 62, 123, 124, 126, 140, 142, 106)
subjects8 <- c(4, 6, 7, 8, 27, 46, 50, 56, 59, 76, 80, 81, 84, 85, 102, 107, 112, 117, 128, 132, 136, 137, 144, 148, 153)
subjects9 <- c(13, 18, 22, 33, 38, 42, 51, 57, 65, 77, 92, 93, 104, 110, 130, 156)
subjects10 <- c(2, 12, 23, 24, 35, 54, 67, 75, 90, 91, 98, 105, 131, 139, 155, 157)
subjects11 <- c(3, 11, 19, 28, 36, 40, 49, 61, 72, 74, 82, 86, 96, 99, 101, 109, 116, 145, 146, 151)
subjects12 <- c(5, 10, 14, 26, 34, 94, 103, 120, 141)
subjects13 <- c(16, 20, 45, 55, 60, 70, 95, 100, 119, 129, 138, 152, 87)
subjects14 <- c(39, 48, 68, 79, 88, 89, 111, 150)
subjects15 <- c(17, 30, 52, 69, 73, 121, 147, 154)
subjects16 <- c(31, 71, 108, 113, 133, 134)
subjects17 <- c(37, 64, 78, 83, 97, 114, 118, 125, 127, 143)
subjects = c(subjects6, subjects7, subjects8, subjects9, subjects10, subjects11, subjects12, subjects13, subjects14, subjects15, subjects16, subjects17 )


group6 <- rep(6, length(subjects6))
group7 <- rep(7, length(subjects7))
group8 <- rep(8, length(subjects8))
group9 <- rep(9, length(subjects9))
group10 <- rep(10, length(subjects10))
group11 <- rep(11, length(subjects11))
group12 <- rep(12, length(subjects12))
group13 <- rep(13, length(subjects13))
group14 <- rep(14, length(subjects14))
group15 <- rep(15, length(subjects15))
group16 <- rep(16, length(subjects16))
group17 <- rep(17, length(subjects17))
group = c(group6, group7, group8, group9, group10, group11, group12, group13, group14, group15, group16, group17)


beh_predictions$ageGroup <- group[match(beh_predictions$subject, subjects)]
beh_predictions
#write.table(beh_predictions, paste0("test_predictions_iter1010", ".csv"), row.names=FALSE, col.names=TRUE, sep=",")

#setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+predictions_test")
#training_pred <- read.csv("test_predictions_iter1045.csv", header=TRUE)
iteration.number <- rep(1:1010, each = 64) 
beh_predictions$iteration <- iteration.number
write.table(beh_predictions, paste0("training_predictions_iter1010", ".csv"), row.names=FALSE, col.names=TRUE, sep=",")

#---------------------------------------------------------------
#--------- Test Data: Plot behavior & predictions --------------
#---------------------------------------------------------------

#--- Prepare dataset ----
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+predictions_test")
setwd("/Users/ss2569/Desktop/PRIMENET_NeuroImage_onlyCortex/test_data+pred")
test_pred <- read.csv("training_predictions_iter1010.csv", header=TRUE)
head(test_pred)
sapply(test_pred, class)

test_pred$prediction = factor(test_pred$prediction, levels=c("1", "2"), labels=c("rest", "movie"))
levels(test_pred$prediction)

test_pred$subject = factor(test_pred$subject)
levels(test_pred$subject)

test_pred$ageGroup = factor(test_pred$ageGroup)
levels(test_pred$ageGroup)

head(test_pred)
## SUBSET of rest
test_rest = subset(test_pred, behavior == "rest")
head(test_rest)

## SUBSET of movie
test_movie = subset(test_pred, behavior == "movie")
head(test_movie)

# library(ggplot2)
# testRest = ggplot(test_rest, aes(ageGroup, ..count..)) + geom_bar(aes(fill = prediction), position = "dodge")
# testMovie = ggplot(test_movie, aes(ageGroup, ..count..)) + geom_bar(aes(fill = prediction), position = "dodge")
# 
# png("test_preds_restCounts.png", width = 8, height = 3, units = 'in', res = 800)
# testRest # Make plot
# dev.off()
# 
# png("test_pred_movieCounts.png", width = 8, height = 3, units = 'in', res = 800)
# testMovie # Make plot
# dev.off()


# ---------------------- TEST DATA WITH MOVIE SCANS ----------------------
library(dplyr)
library(ggplot2)
library(extrafont)

test_movie$FC <- NULL
## SUBSET of movie scans by ageGroup
test_movie_6 = subset(test_movie, ageGroup == "6")
test_movie_7 = subset(test_movie, ageGroup == "7")
test_movie_8 = subset(test_movie, ageGroup == "8")
test_movie_9 = subset(test_movie, ageGroup == "9")
test_movie_10 = subset(test_movie, ageGroup == "10")
test_movie_11 = subset(test_movie, ageGroup == "11")
test_movie_12 = subset(test_movie, ageGroup == "12")
test_movie_13 = subset(test_movie, ageGroup == "13")
test_movie_14 = subset(test_movie, ageGroup == "14")
test_movie_15 = subset(test_movie, ageGroup == "15")
test_movie_16 = subset(test_movie, ageGroup == "16")
test_movie_17 = subset(test_movie, ageGroup == "17")


#-- 6 year olds
group6 <- test_movie_6 %>% group_by(iteration)
head(group6)
pct.byIter <- as.data.frame(summarise(group6, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result6 <- as.data.frame(summarise(pct.byIter, pct.movie = mean(pct.movie),
                                   stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result6


#-- 7 year olds
group7 <- test_movie_7 %>% group_by(iteration)
head(group7)
pct.byIter <- as.data.frame(summarise(group7, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result7 <- as.data.frame(summarise(pct.byIter, pct.movie = mean(pct.movie),
                                   stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result7


#-- 8 year olds
group8 <- test_movie_8 %>% group_by(iteration)
head(group8)
pct.byIter <- as.data.frame(summarise(group8, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result8 <- as.data.frame(summarise(pct.byIter, pct.movie = mean(pct.movie),
                                   stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result8


#-- 9 year olds
group9 <- test_movie_9 %>% group_by(iteration)
head(group9)
pct.byIter <- as.data.frame(summarise(group9, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result9 <- as.data.frame(summarise(pct.byIter, pct.movie = mean(pct.movie),
                                   stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result9


#-- 10 year olds
group10 <- test_movie_10 %>% group_by(iteration)
head(group10)
pct.byIter <- as.data.frame(summarise(group10, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result10 <- as.data.frame(summarise(pct.byIter, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result10


#-- 11 year olds
group11 <- test_movie_11 %>% group_by(iteration)
head(group11)
pct.byIter <- as.data.frame(summarise(group11, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result11 <- as.data.frame(summarise(pct.byIter, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result11



#-- 12 year olds
group12 <- test_movie_12 %>% group_by(iteration)
head(group12)
pct.byIter <- as.data.frame(summarise(group12, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result12 <- as.data.frame(summarise(pct.byIter, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result12


#-- 13 year olds
group13 <- test_movie_13 %>% group_by(iteration)
head(group13)
pct.byIter <- as.data.frame(summarise(group13, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result13 <- as.data.frame(summarise(pct.byIter, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result13



#-- 14 year olds
group14 <- test_movie_14 %>% group_by(iteration)
head(group14)
pct.byIter <- as.data.frame(summarise(group14, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result14 <- as.data.frame(summarise(pct.byIter, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result14


#-- 15 year olds
group15 <- test_movie_15 %>% group_by(iteration)
head(group15)
pct.byIter <- as.data.frame(summarise(group15, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result15 <- as.data.frame(summarise(pct.byIter, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result15



#-- 16 year olds
group16 <- test_movie_16 %>% group_by(iteration)
head(group16)
pct.byIter <- as.data.frame(summarise(group16, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result16 <- as.data.frame(summarise(pct.byIter, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result16


#-- 17 year olds
group17 <- test_movie_17 %>% group_by(iteration)
head(group17)
pct.byIter <- as.data.frame(summarise(group17, 
                                      behavior = first(behavior),
                                      pct.movie = mean(prediction == "movie")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result17 <- as.data.frame(summarise(pct.byIter, pct.movie = mean(pct.movie),
                                    stderr = sqrt((pct.movie*(1-pct.movie))/length(behavior))))
result17


# Create final data frame

test_movie_table <- rbind(result6, result7, result8, result9, result10, result11, result12, result13, result14, result15, result16, result17)
age <- c(6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17)
test_movie_table$age <- age
prediction <- rep("movie", 12)
test_movie_table$prediction <- prediction
write.csv(test_movie_table, file="test_movie_table_onlyCortex.csv", row.names=FALSE)




##########  STEP 3: GENERATE THE PLOT ##########  
library(ggplot2)
library(ggsignif)
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+predictions_test")
setwd("/Users/ss2569/Desktop/PRIMENET_NeuroImage_onlyCortex/test_data+pred")
test_pred <- read.csv("test_movie_table_onlyCortex.csv", header=TRUE)
sapply(test_pred, class)
test_pred$age = factor(test_pred$age)
levels(test_pred$age)

head(test_pred)
test_pred$pct.movie = test_pred$pct.movie*100
test_pred$stderr = test_pred$stderr*100

# get the limits for the error bars
limits <- aes(ymax = test_pred$pct.movie+ test_pred$stderr, ymin = test_pred$pct.movie - test_pred$stderr)
head(limits)

# create the graph itself
library(viridis)
p <- ggplot(test_pred, aes(prediction, pct.movie, fill=age)) 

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
  scale_y_continuous(breaks = c(0, 25,50, 75, 100)) +
  scale_fill_manual(values = c("#C7DADC", "#BDCECD", "#B3C3BF", "#ADBCB5", "#A3B0A6", "#95A092", "#8C998A", "#859687", "#7C9385",
                               "#759082", "#6E8D80", "#64897D")) 

p

png("test_predictions_movie_onlyCortex.png", width = 8, height = 4, units = 'in', res = 800)
p # Make plot
dev.off()

# 
# 
# # --- by subject plot
# ##########  STEP 3: GENERATE THE PLOT ##########  
# library(ggplot2)
# library(ggsignif)
# setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+predictions_test")
# test_pred <- read.csv("test_predictions_movie.csv", header=TRUE)
# sapply(test_pred, class)
# test_pred$ageGroup = factor(test_pred$ageGroup)
# levels(test_pred$ageGroup)
# 
# head(pct.bySubj)
# pct.bySubj$pct.movie = pct.bySubj$pct.movie*100
# #test_pred$stderr = test_pred$stderr*100
# 
# plot(pct.bySubj)
# 
# # get the limits for the error bars
# limits <- aes(ymax = test_pred$pct.movie+ test_pred$stderr, ymin = test_pred$pct.movie - test_pred$stderr)
# head(limits)
# 
# # create the graph itself
# p <- ggplot(test_pred, aes(prediction, pct.movie, fill=ageGroup)) 
# 
# p
# dodge <- position_dodge(width=0.9)
# p = p + stat_summary(fun.y = mean, geom = "bar", position="dodge") 
# p = p + geom_bar(position=dodge, stat="identity") + 
#   geom_errorbar(limits, position=dodge, width=0, size=0.8) + theme_classic()+
#   labs(x = "Age Group", y = "Ratio", fill = "Prediction") + coord_cartesian(ylim=c(0,100)) +
#   theme(axis.title.x = element_text(size=15, face="bold", vjust=-0.45,family="Arial")) +
#   theme(axis.text.x = element_text(size=15,vjust=1,colour="black", family="Arial")) +
#   theme(axis.title.y = element_text(size=15, vjust=.45,family="Arial")) +
#   theme(axis.text.y = element_text(size=15,vjust=1,family="Arial")) +
#   theme(legend.text = element_text(size=15,vjust=1,family="Arial")) +
#   theme(legend.title = element_text(size=15, face="bold", vjust=1,family="Arial"))+ 
#   scale_y_continuous(breaks = c(0, 25,50, 75, 100))+
#   scale_fill_manual(values = c("#C7DADC", "#BDCECD", "#B3C3BF", "#ADBCB5", "#A3B0A6", "#95A092", "#8C998A", "#859687", "#7C9385", "759082", "#6E8D80", "#64897D")) 
# p
# 
# 
# png("test_predictions_movie.png", width = 8, height = 4, units = 'in', res = 800)
# p # Make plot
# dev.off()

# ---------------------- TEST DATA WITH REST SCANS ----------------------
library(dplyr)
library(ggplot2)
library(extrafont)

test_rest$FC <- NULL
## SUBSET of rest scans by ageGroup
test_rest_6 = subset(test_rest, ageGroup == "6")
test_rest_7 = subset(test_rest, ageGroup == "7")
test_rest_8 = subset(test_rest, ageGroup == "8")
test_rest_9 = subset(test_rest, ageGroup == "9")
test_rest_10 = subset(test_rest, ageGroup == "10")
test_rest_11 = subset(test_rest, ageGroup == "11")
test_rest_12 = subset(test_rest, ageGroup == "12")
test_rest_13 = subset(test_rest, ageGroup == "13")
test_rest_14 = subset(test_rest, ageGroup == "14")
test_rest_15 = subset(test_rest, ageGroup == "15")
test_rest_16 = subset(test_rest, ageGroup == "16")
test_rest_17 = subset(test_rest, ageGroup == "17")


#-- 6 year olds
group6 <- test_rest_6 %>% group_by(iteration)
head(group6)
pct.byIter <- as.data.frame(summarise(group6, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result6 <- as.data.frame(summarise(pct.byIter, pct.rest = mean(pct.rest),
                                   stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result6


#-- 7 year olds
group7 <- test_rest_7 %>% group_by(iteration)
head(group7)
pct.byIter <- as.data.frame(summarise(group7, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result7 <- as.data.frame(summarise(pct.byIter, pct.rest = mean(pct.rest),
                                   stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result7


#-- 8 year olds
group8 <- test_rest_8 %>% group_by(iteration)
head(group8)
pct.byIter <- as.data.frame(summarise(group8, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result8 <- as.data.frame(summarise(pct.byIter, pct.rest = mean(pct.rest),
                                   stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result8


#-- 9 year olds
group9 <- test_rest_9 %>% group_by(iteration)
head(group9)
pct.byIter <- as.data.frame(summarise(group9, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result9 <- as.data.frame(summarise(pct.byIter, pct.rest = mean(pct.rest),
                                   stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result9


#-- 10 year olds
group10 <- test_rest_10 %>% group_by(iteration)
head(group10)
pct.byIter <- as.data.frame(summarise(group10, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result10 <- as.data.frame(summarise(pct.byIter, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result10


#-- 11 year olds
group11 <- test_rest_11 %>% group_by(iteration)
head(group11)
pct.byIter <- as.data.frame(summarise(group11, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result11 <- as.data.frame(summarise(pct.byIter, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result11



#-- 12 year olds
group12 <- test_rest_12 %>% group_by(iteration)
head(group12)
pct.byIter <- as.data.frame(summarise(group12, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result12 <- as.data.frame(summarise(pct.byIter, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result12


#-- 13 year olds
group13 <- test_rest_13 %>% group_by(iteration)
head(group13)
pct.byIter <- as.data.frame(summarise(group13, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result13 <- as.data.frame(summarise(pct.byIter, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result13



#-- 14 year olds
group14 <- test_rest_14 %>% group_by(iteration)
head(group14)
pct.byIter <- as.data.frame(summarise(group14, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result14 <- as.data.frame(summarise(pct.byIter, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result14


#-- 15 year olds
group15 <- test_rest_15 %>% group_by(iteration)
head(group15)
pct.byIter <- as.data.frame(summarise(group15, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result15 <- as.data.frame(summarise(pct.byIter, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result15



#-- 16 year olds
group16 <- test_rest_16 %>% group_by(iteration)
head(group16)
pct.byIter <- as.data.frame(summarise(group16, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result16 <- as.data.frame(summarise(pct.byIter, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result16


#-- 17 year olds
group17 <- test_rest_17 %>% group_by(iteration)
head(group17)
pct.byIter <- as.data.frame(summarise(group17, 
                                      behavior = first(behavior),
                                      pct.rest = mean(prediction == "rest")))
head(pct.byIter)
str(pct.byIter)


# -- Calculate mean and standard error of binary category (standard error of proportions)
result17 <- as.data.frame(summarise(pct.byIter, pct.rest = mean(pct.rest),
                                    stderr = sqrt((pct.rest*(1-pct.rest))/length(behavior))))
result17


# Create final data frame

test_rest_table <- rbind(result6, result7, result8, result9, result10, result11, result12, result13, result14, result15, result16, result17)
age <- c(6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17)
test_rest_table$age <- age
prediction <- rep("rest", 12)
test_rest_table$prediction <- prediction
write.csv(test_rest_table, file="test_rest_table_onlyCortex.csv", row.names=FALSE)




##########  STEP 3: GENERATE THE PLOT ##########  
library(ggplot2)
library(ggsignif)
#setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+predictions_test")
setwd("/Users/ss2569/Desktop/PRIMENET_NeuroImage_onlyCortex/test_data+pred")
test_pred <- read.csv("test_rest_table_onlyCortex.csv", header=TRUE)
sapply(test_pred, class)
test_pred$age = factor(test_pred$age)
levels(test_pred$age)
head(test_pred)

test_pred$pct.rest = test_pred$pct.rest*100
test_pred$stderr = test_pred$stderr*100
head(test_pred)

# limits <- aes(ymax = test_ACC$Perc + choice.as.table$Stderr, ymin = choice.as.table$Perc - choice.as.table$Stderr)
limits <- aes(ymax = test_pred$pct.rest+ test_pred$stderr, ymin = test_pred$pct.rest - test_pred$stderr)
head(limits)

# create the graph itself
p <- ggplot(test_pred, aes(prediction, pct.rest, fill=age)) 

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
  scale_y_continuous(breaks = c(0, 25,50, 75, 100)) +
  scale_fill_manual(values = c("#C7DADC", "#BDCECD", "#B3C3BF", "#ADBCB5", "#A3B0A6", "#95A092", "#8C998A", "#859687", "#7C9385",
                               "#759082", "#6E8D80", "#64897D")) 

p

png("test_predictions_rest_onlyCortex.png", width = 8, height = 4, units = 'in', res = 800)
p # Make plot
dev.off()




#---------------------------------------------------------------
#--------- Test Data: Plot ROC Curves per Age Group ------------
#---------------------------------------------------------------
# ---- Create dataset with fitted values, task and age Group
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+fitted_test")
iter.names = c("0502835243", "0467929760", "0075433593", "0081367901", "0067218361", "0271765533", "0932163871", "0874185981", "0359195918", "0795717319", "0703689416", "0068879024", "0313185196",
               "0350949624", "0349302235", "0323284385", "0320499505", "0305633911", "0304964715", "0294176288", "0778040041", "0767475693", "0185908601", "0185735405", "0271081999", "0288986044", "0438175135", "0234305921",
               "0792682876", "0505067703", "0950893510", "0223317707", "0184681583", "0862018675", "0650992289", "0884674818", "0111711250", "0361210422", "0352658497", "0151607153", "0310884148", "0589399565", "0574684129",
               "0420267915", "0388651502", "0339470578", "0296435206", "0749148665", "0451547534", "0401771509", "0447397156", "0436522405", "0676346329", "0625688625", "0517876171", "0576928207", "0441274611", "0464806403",
               "0512437223", "0491657323", "0345613067", "0833559338", "0767230889", "0171830453", "0484457648", "0007435722", "0610728389", "0155232164", "0110237135", "0156604643", "0434988068", "0417401842", "0415139592",
               "0405137361", "0696727582", "0622691892", "0332134390", "0898711368", "0823401448", "0195799320", "0161874027", "0139253763", "0097338321", "0064473194", "0592080112", "0484281965", "0395606991", "0385104680",
               "0372085461", "0316343164", "0709497200", "0699425679", "0497881262", "0297479673", "0090168803", "0571316790", "0571271837", "0562984504", "0461405714", "0446985336", "0569062623", "0469031489", "0805822494",
               "0798699474", "0981666225", "0045929047", "0258740719", "0222370375", "0210300185", "0791790515", "0957173176", "0025453195", "0047109732", "0001720344", "0828948203", "0820281040", "0791799737", "0767459518",
               "0932848775", "0880908719", "0866323305", "0709476321", "0403128610", "0908197645", "0885365031", "0102002121", "0042185502", "0299980167", "0980453857", "0742757636", "0148654341", "0118616003", "0721844091",
               "0227326880", "0210373620", "0821156393", "0791608078", "0748962014", "0999034363", "0573591086", "0876726937", "0764197302", "0530855212", "0424490159", "0619026578", "0111053831", "0734623746", "0330261458",
               "0512840476", "0548811647", "0260729079", "0432097258", "0379109634", "0231037514", "0201106669", "0406853045", "0706168444", "0662986597", "0299904919", "0216740449", "0637678243", "0350892582", "0342746159",
               "0286301558", "0623853079", "0424911395", "0988984044", "0274100565", "0645047465", "0684232507", "0732525242", "0744713231", "0732799220", "0736218518", "0725815706", "0588982082", "0645114181", "0597152278",
               "0718862852", "0173011426", "0145407157", "0607734796", "0064760195", "0047415563", "0559899169", "0536992959", "0365064896", "0295213151", "0289830366", "0218211665", "0214584234", "0207658427", "0195485808",
               "0194542311", "0193146110", "0189940096", "0186787463", "0186613770", "0141119834", "0130580495", "0125369136", "0110256821", "0109094713", "0108421784", "0092418161", "0075613241", "0061753975", "0049905189",
               "0914664721", "0906690106", "0677542740", "0816518103", "0909210569", "0587349004", "0520336936", "0136717592", "0372929374", "0968456869", "0485813875", "0665010190", "0624481718", "0776971777", "0774475379",
               "0757847653", "0723422908", "0672691085", "0645123675", "0260777731", "0256533715", "0983381498", "0979532442", "0972075012", "0934671248", "0228750185", "0745223926", "0654725620", "0363274846", "0490220459",
               "0353769960", "0517314452", "0113904516", "0929135351", "0876121339", "0848019624", "0845259347", "0818612676", "0018597005", "0018324833", "0950480564", "0949857330", "0947960372", "0941889905", "0941883162",
               "0923539690", "0923215787", "0688116397", "0080746803", "0834557965", "0834199850", "0359577228", "0274371143", "0953233377", "0003852967", "0600722973", "0111960180", "0560206584", "0548224559", "0548186309",
               "0543239355", "0243268679", "0051132051", "0961488254", "0123737367", "0738334251", "0943590131", "0156447480", "0144343729", "0058120339", "0780750383", "0291415519", "0281133770", "0082433341", "0938243672",
               "0726208654", "0041368181", "0162378804", "0528248905", "0518831290", "0698860769", "0598634749", "0597622738", "0596900471", "0596395067", "0580644198", "0577765984", "0559468200", "0912362446", "0188244307",
               "0502037339", "0415572324", "0411372947", "0590040967", "0250886882", "0195866786", "0336417151", "0327951672", "0317027558", "0315845983", "0283593850", "0367855633", "0367652695", "0010753793", "0007472944",
               "0007116798", "0006230121", "0002358238", "0062757053", "0711739225", "0081612248", "0784933422", "0771526050", "0953062062", "0239617628", "0256336821", "0208545521", "0016552474", "0404150614", "0021732483",
               "0294492012", "0090689440", "0235653753", "0016291686", "0115542817", "0891728373", "0880853529", "0861209740", "0854683945", "0728725648", "0960035330", "0820026760", "0782361141", "0213028893", "0168973325",
               "0698266300", "0009899489", "0108429422", "0395826656", "0303656778", "0892069255", "0797043648", "0152039694", "0100072108", "0270254083", "0967561790", "0913807976", "0909058042", "0414813743", "0280959281",
               "0368209776", "0353495001", "0343110385", "0299110243", "0115676912", "0581926104", "0360245425", "0154766815", "0113176025", "0345811287", "0688435893", "0801545271", "0800910131", "0964173663",
               "0337162285", "0464826646", "0706527177", "0602187476", "0067636814", "0608072101", "0989496339", "0891198420", "0261897477", "0250126192", "0910812987", "0656655546", "0498175912", "0411432846",
               "0719510067", "0066257163", "0636589892", "0518595521", "0454975550", "0693079360", "0933826285", "0003352358", "0130064763", "0981970130", "0978995209", "0419944692", "0558354897", "0542974185",
               "0106562739", "0774889740", "0769690444", "0288546224", "0734763975", "0705044294", "0646512205", "0175167119", "0926075133", "0918879818", "0505225747", "0497164738", "0455016291", "0593741796",
               "0569426327", "0169993564", "0665476500", "0075961825", "0368329214", "0931067867", "0101356296", "0607068647", "0606756005", "0291205261", "0149784255", "0265962185", "0251319768", "0270787757",
               "0184304378", "0664810126", "0664537498", "0599486520", "0300488203", "0025878878", "0723748319", "0972252127", "0643623714", "0257638085", "0197961031", "0143314878", "0869254885", "0166165003",
               "0654089567", "0120380729", "0049959716", "0097050068", "0021577134", "0021295352", "0021000309", "0784271604", "0730163581", "0871004546", "0868594107", "0859839327", "0859824054", "0853209209",
               "0947844886", "0730912644", "0716945881", "0710341077", "0563887441", "0473002363", "0067702788", "0961563482", "0588175003", "0575251236", "0866417690", "0827476684", "0826964430", "0814356849",
               "0384074897", "0371831081", "0407280635", "0106357074", "0958522168", "0910599504", "0662881312", "0569674150", "0607972074", "0393073741", "0392741908", "0555293690", "0170303674", "0036995624",
               "0849458961", "0691572959", "0686477091", "0923855676", "0885195846", "0903128383", "0176215779", "0070092576", "0848863113", "0681083330", "0818615169", "0818512096", "0896447549", "0859274750",
               "0803151573", "0155366067", "0913406115", "0895055920", "0828397571", "0315134867", "0114308202", "0102379182", "0882921242", "0439389206", "0010370110", "0396890380", "0385277089", "0248438407",
               "0203695682", "0811068583", "0785163137", "0768713782", "0040921529", "0025510194", "0879735383", "0826895789", "0311485280", "0625552234", "0556924416", "0521555935", "0354759904", "0961763452",
               "0246409888", "0208207891", "0197889392", "0190429494", "0464478815", "0929553898", "0894127490", "0625202066", "0591169359", "0546170603", "0899956372", "0854453152", "0844068349", "0915176077",
               "0668581038", "0660515119", "0638046686", "0614467201", "0591711421", "0574500696", "0557754181", "0932313383", "0932142611", "0931878622", "0889940406", "0872266709", "0862046719", "0365799337",
               "0214567867", "0055167895", "0161249837", "0239883386", "0230381314", "0168053755", "0751992273", "0865225092", "0737721357", "0185143763", "0184843268", "0184117169", "0823885326", "0778731122",
               "0778441395", "0769588616", "0177611531", "0166625315", "0423482685", "0632181379", "0365066796", "0362224359", "0351372265", "0351334674", "0328519971", "0315066121", "0292558946", "0274097990",
               "0269234686", "0265217413", "0229692711", "0214856319", "0061273731", "0061025129", "0037085603", "0028323309", "0025409469", "0449543137", "0416171703", "0395362302", "0488254831", "0487822888",
               "0454417511", "0454156286", "0430965303", "0173697962", "0091740064", "0080340172", "0080097486", "0039836031", "0213147541", "0616215363", "0998237339", "0085110800", "0059248452", "0040003217",
               "0031179138", "0017900784", "0015749596", "0014531772", "0699588400", "0693985245", "0669354530", "0669009074", "0777071308", "0128357015", "0874506863", "0665300550", "0957457535", "0469488044",
               "0377012648", "0348573407", "0258250097", "0477342261", "0385886974", "0342712659", "0342313337", "0335168729", "0451788418", "0392973381", "0735273549", "0735070359", "0692492234", "0690133779",
               "0684861141", "0675478933", "0673004241", "0672920485", "0672672753", "0638359096", "0635066107", "0632480725", "0622392640", "0611848795", "0611739271", "0762145616", "0705536281", "0663954171",
               "0027761276", "0412692537", "0389646791", "0837609545", "0534805169", "0642444791", "0726140041", "0593222936", "0939719025", "0334074571", "0260348708", "0916462936", "0773863392", "0157240326",
               "0095703948", "0087623851", "0227923540", "0012795427", "0559021142", "0113561474", "0438286956", "0722493079", "0633413057", "0571754866", "0585433799", "0584840825", "0178562596", "0944624322",
               "0875725323", "0849038839", "0645013036", "0016200537", "0972377594", "0499595874", "0432559595", "0354747844", "0341410261", "0288169439", "0206278373", "0105677281", "0065710593", "0044116094",
               "0017742699", "0827224685", "0661270601", "0655751383", "0640261437", "0605444062", "0601865087", "0594262717", "0587885236", "0586405213", "0580972994", "0575282551", "0566127549", "0555991273",
               "0452039227", "0376620465", "0692791730", "0100272790", "0097894330", "0075728164", "0074037649", "0071374923", "0060621569", "0040112666", "0018890681", "0013269555", "0004801442", "0427158407",
               "0426713948", "0397040911", "0396703813", "0367427305", "0339489459", "0337011626", "0332805953", "0327084629", "0319445649", "0306222103", "0303537451", "0291765135", "0291346025", "0290911576",
               "0277926315", "0260449472", "0255126195", "0255042083", "0557971773", "0555921183", "0481617902", "0477408851", "0474101867", "0471542564", "0440899500", "0397878598", "0391232616", "0381457967",
               "0376426656", "0341221273", "0333714579", "0313008155", "0303918147", "0303583522", "0269197338", "0268842865", "0035044308", "0032662864", "0028427331", "0025471281", "0016202840", "0015667136",
               "0014435309", "0910342498", "0908251878", "0906475139", "0905192336", "0904585514", "0904311153", "0903061367", "0903001421", "0902206567", "0901835474", "0900047937", "0900006915", "0885416199",
               "0853233831", "0853118921", "0833234346", "0832897201", "0783899944", "0781332690", "0781157049", "0764580793", "0762599810", "0747725368", "0747286448", "0728224131", "0727538604", "0715722550",
               "0715361367", "0712659814", "0705296765", "0705001258", "0697483617", "0694904100", "0694550716", "0689697788", "0669620640", "0668862079", "0935115563", "0934792174", "0828359098", "0827330957",
               "0784050691", "0778508239", "0436382761", "0435854110", "0391483193", "0648406254", "0648285897", "0591333202", "0388608886", "0386124702", "0375956486", "0375698790", "0375144527", "0367732674",
               "0347933457", "0346077549", "0322683532", "0322441750", "0319792979", "0319158705", "0310627503", "0292844238", "0292730864", "0291984585", "0289573167", "0273335759", "0175543054", "0847796518",
               "0785202312", "0784533019", "0784118162", "0761300529", "0592299756", "0591509553", "0589486661", "0555069404", "0550775307", "0545647838", "0535746479", "0507861245", "0085807303", "0471097448",
               "0471032358", "0471015107", "0338518552", "0331931559", "0726292065", "0915099924", "0852539656", "0975069487", "0510646779", "0504490413", "0652315583", "0496886457", "0496588259", "0358744189",
               "0617478933", "0615564494", "0613114246", "0610298359", "0557680960", "0553229794", "0553041195", "0552355916", "0539205948", "0536978927", "0536636288", "0531522508", "0526994677", "0522842423",
               "0522805666", "0520512775", "0513018700", "0498319429", "0462301310", "0460934084", "0112412718", "0102971892", "0525847038", "0350431810", "0327267892", "0314447512", "0314246778", "0613781347",
               "0613576506", "0492479567", "0236812696", "0227564350", "0368202855", "0366199929", "0350746053", "0213246570", "0267332373", "0260377592", "0224981721", "0174265719", "0171580002", "0171238065",
               "0170844937", "0307358041", "0288618469", "0288244238", "0279478592", "0279208102", "0209739921", "0172088789", "0171813626", "0158683474", "0156942982", "0646437467", "0646276340", "0587507224",
               "0390213502", "0375284668", "0138723382", "0472012301", "0449670662", "0449635783", "0449220629", "0105130241", "0104764318", "0104371458", "0157996673", "0575278212", "0789104585", "0200225261",
               "0219397210", "0201057741", "0153947173", "0153590441", "0216646807", "0213956005", "0117055839", "0931242671", "0242110772", "0482597750", "0476090782", "0471027864", "0469072230", "0466586182",
               "0462520504", "0459213310", "0438677396", "0435919212", "0222871391", "0959339700", "0440952129", "0789386272", "0775702210", "0766021151", "0752391210", "0749870421", "0155136535", "0116635061",
               "0888606945", "0888168352", "0870847749", "0857292035", "0837289057", "0797907823", "0790267823", "0782753147", "0018189328", "0888183832", "0758869275", "0458937856", "0458868167", "0743473692",
               "0941706381", "0048191530", "0020954608", "0104000607", "0375976441", "0375976188", "0511482095", "0486771172", "0465768347", "0796643549", "0451848701", "0672794320", "0155995138", "0963985531",
               "0003151058", "0002810683", "0990608988", "0083129848", "0010462417", "0748181154", "0740313301", "0117898255", "0111130179", "0275361563", "0245007257", "0242923597", "0242586848", "0523944148",
               "0515140504", "0617242112", "0768346323", "0768012610", "0763733615", "0763540205", "0728141102", "0704775141", "0670172451", "0518134903", "0512091357", "0507857197", "0554512651", "0543008251",
               "0530733969", "0587429561", "0587338820", "0507274309", "0436041300", "0434627806", "0424789047", "0375915835", "0366593746", "0680646483", "0302980399", "0302834709", "0302359912", "0794171337",
               "0646225960", "0226139452", "0277599516", "0310127278", "0631265815", "0630223913", "0541659207", "0258651939", "0232169864", "0292458741", "0292158584", "0472610983", "0472609596", "0411260877")

max = length(iter.names)
pb <- txtProgressBar(0, max, style = 3) 
for (name in iter.names){
  setTxtProgressBar(pb, name)
  filenames <- list.files("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+fitted_test",
                          pattern=name, full.names=FALSE); fittedval = filenames[1]; beh = filenames[2]
  testfitted <- read.csv(fittedval, header=TRUE, sep=",")
  behavior <- read.csv(beh, header=FALSE, sep=",")
  test_data = cbind(testfitted$rest.movie, behavior)
  colnames(test_data) <- c("fittedvalue", "FC", "behavior", "subject")
  write.table(test_data, paste0("test_fittedValues__", name, ".csv"), row.names=FALSE, col.names=TRUE, sep=",")
}
close(pb)



# Upload all files with fitted values
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+fitted_test")
files = NULL; filesList = NULL
files = intersect(list.files(pattern = "test_fittedValues__"), list.files(pattern = ".csv"))
filesList <- lapply(files,function(i){
  read.csv(i, header=TRUE, sep = ",")
})

length(filesList)
beh_fitted = rbindlist(filesList)


# Create new column with age group
subjects6 <- c(1, 9, 41,  63, 66,  115,  122, 135, 149)
subjects7 <- c(15, 21, 25, 29, 32, 43, 44, 47, 53, 58, 62, 123, 124, 126, 140, 142, 106)
subjects8 <- c(4, 6, 7, 8, 27, 46, 50, 56, 59, 76, 80, 81, 84, 85, 102, 107, 112, 117, 128, 132, 136, 137, 144, 148, 153)
subjects9 <- c(13, 18, 22, 33, 38, 42, 51, 57, 65, 77, 92, 93, 104, 110, 130, 156)
subjects10 <- c(2, 12, 23, 24, 35, 54, 67, 75, 90, 91, 98, 105, 131, 139, 155, 157)
subjects11 <- c(3, 11, 19, 28, 36, 40, 49, 61, 72, 74, 82, 86, 96, 99, 101, 109, 116, 145, 146, 151)
subjects12 <- c(5, 10, 14, 26, 34, 94, 103, 120, 141)
subjects13 <- c(16, 20, 45, 55, 60, 70, 95, 100, 119, 129, 138, 152, 87)
subjects14 <- c(39, 48, 68, 79, 88, 89, 111, 150)
subjects15 <- c(17, 30, 52, 69, 73, 121, 147, 154)
subjects16 <- c(31, 71, 108, 113, 133, 134)
subjects17 <- c(37, 64, 78, 83, 97, 114, 118, 125, 127, 143)
subjects = c(subjects6, subjects7, subjects8, subjects9, subjects10, subjects11, subjects12, subjects13, subjects14, subjects15, subjects16, subjects17 )


group6 <- rep(6, length(subjects6))
group7 <- rep(7, length(subjects7))
group8 <- rep(8, length(subjects8))
group9 <- rep(9, length(subjects9))
group10 <- rep(10, length(subjects10))
group11 <- rep(11, length(subjects11))
group12 <- rep(12, length(subjects12))
group13 <- rep(13, length(subjects13))
group14 <- rep(14, length(subjects14))
group15 <- rep(15, length(subjects15))
group16 <- rep(16, length(subjects16))
group17 <- rep(17, length(subjects17))
group = c(group6, group7, group8, group9, group10, group11, group12, group13, group14, group15, group16, group17)


beh_fitted$ageGroup <- group[match(beh_fitted$subject, subjects)]
beh_fitted
write.table(beh_fitted, paste0("test_fittedValues_iter1045", ".csv"), row.names=FALSE, col.names=TRUE, sep=",")




# ---- Create ROC plot
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+fitted_test")
test_fittedValues <- read.csv("test_fittedValues_iter1045.csv", header=TRUE)
str(test_fittedValues)
sapply(test_fittedValues, class)

test_fittedValues$behavior = as.factor(test_fittedValues$behavior)
test_fittedValues$subject = as.factor(test_fittedValues$subject)
test_fittedValues$ageGroup = as.factor(test_fittedValues$ageGroup)

head(test_fittedValues)
# Subset by age group
ageGroup6 = subset(test_fittedValues, ageGroup == 6)
ageGroup7 = subset(test_fittedValues, ageGroup == 7)
ageGroup8 = subset(test_fittedValues, ageGroup == 8)
ageGroup9 = subset(test_fittedValues, ageGroup == 9)
ageGroup10 = subset(test_fittedValues, ageGroup == 10)
ageGroup11 = subset(test_fittedValues, ageGroup == 11)
ageGroup12 = subset(test_fittedValues, ageGroup == 12)
ageGroup13 = subset(test_fittedValues, ageGroup == 13)
ageGroup14 = subset(test_fittedValues, ageGroup == 14)
ageGroup15 = subset(test_fittedValues, ageGroup == 15)
ageGroup16 = subset(test_fittedValues, ageGroup == 16)
ageGroup17 = subset(test_fittedValues, ageGroup == 17)


head(ageGroup6)

par(pty = "s") ## pty sets the aspect ratio of the plot region. Two options:
##                "s" - creates a square plotting region
##                "m" - (the default) creates a maximal plotting region
#roc(ageGroup6$behavior, ageGroup6$fittedvalue, plot=TRUE, legacy.axes=TRUE, xlab="False Positive Rate", ylab="True Positive Rate", col="#377eb8", lwd=4, print.auc=TRUE)

# Ploting multiple ROC curves
add_legend <- function(...) {
  opar <- par(fig=c(0, 1, 0, 1), oma=c(0, 0, 0, 0), 
              mar=c(0, 0, 0, 0), new=TRUE)
  on.exit(par(opar))
  plot(0,0, type='n', bty='n', xaxt='n', yaxt='n')
  legend(...)
}
pdf('rplot.pdf')
roc(ageGroup6$behavior, ageGroup6$fittedvalue, plot=TRUE, legacy.axes=TRUE, percent=FALSE, xlab="False Positive Rate", ylab="True Postive Rate", col="#377eb8", print.auc.y=6, print.auc.x=30, lwd=4, print.auc=TRUE)
plot.roc(ageGroup7$behavior, ageGroup7$fittedvalue, percent=FALSE, col="#006600", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=12, print.auc.x=30)
plot.roc(ageGroup8$behavior, ageGroup8$fittedvalue, percent=FALSE, col="#FF3633", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=17, print.auc.x=30)
plot.roc(ageGroup9$behavior, ageGroup9$fittedvalue, percent=FALSE, col="black", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=22, print.auc.x=30)
plot.roc(ageGroup10$behavior, ageGroup10$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
plot.roc(ageGroup11$behavior, ageGroup11$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
plot.roc(ageGroup12$behavior, ageGroup12$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
plot.roc(ageGroup13$behavior, ageGroup13$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
plot.roc(ageGroup14$behavior, ageGroup14$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
plot.roc(ageGroup15$behavior, ageGroup15$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
plot.roc(ageGroup16$behavior, ageGroup16$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)
plot.roc(ageGroup17$behavior, ageGroup17$fittedvalue, percent=FALSE, col="deeppink3", lwd=4, print.auc=TRUE, add=TRUE, print.auc.y=26, print.auc.x=30)

#legend("topright", inset=c(-6.5,3), legend=c("p=.01", "p=.001", p='p=.05'), col=c("#377eb8","#FF3633", "#006600"), lwd=2)
#add_legend("top", legend=c("p=.05", "p=.01", "p=.001", "p=.0001", "p=.00001"), pch=20, col=c("#377eb8", "#FF3633", "#006600","black", "deeppink3"),
#           horiz=TRUE, bty='n', cex=0.8) # "bottomright", "bottom", "bottomleft", "left", "topleft", "top", "topright", "right" and "center"
dev.off()
par(pty = "m")


head(test_fittedValues)
test_fittedValues$Age = test_fittedValues$ageGroup
#---- ROC Curves with ggplot
library(viridis)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/Results_1000iter/beh+fitted_test")
#pdf("OutputROC/ROC_SVM_term2_N125_80perc_all_CV--3e-07-LOOCV-157_train_fittedValues_1598pvalues.png")
ROCAge <- ggplot(test_fittedValues, aes(d = behavior, m = fittedvalue, colour=Age)) + 
  geom_roc(n.cuts=0, lwd =2) + theme_classic() + theme(legend.position="right") + #scale_colour_viridis_d(option = "plasma", direction =1) +
 # scale_colour_manual(values = c("#CED4DF", "#BFC4CE", "#B2B6BF", "#A4A8AF", "#919499", "#7D7F82", "#6A6B6D", "#565659", "#444546", "#333335", "#1F1F20", "#0A0A0B")) +
  scale_colour_manual(values = c("#C7DADC", "#BDCECD", "#B3C3BF", "#ADBCB5", "#A3B0A6", "#95A092", "#8C998A", "#859687", "#7C9385",
                               "#759082", "#6E8D80", "#64897D")) +
  labs(x = "False Positive Rate", y = "True Positive Rate", fill = "Age" ) +
  theme(axis.title.x = element_text(size=15, vjust=-0.45,colour="black",family="Arial")) +
  theme(axis.text.x = element_text(size=15, vjust=1,colour="black", family="Arial")) +
  theme(axis.title.y = element_text(size=15, vjust=.45,family="Arial")) +
  theme(axis.text.y = element_text(size=15, vjust=1,colour="black",family="Arial")) +
  theme(axis.line = element_line(colour = "black", size = 1)) +
  theme(axis.ticks.y = element_line(colour = "black", size=1), axis.ticks.length = unit(.2, "cm"),
        axis.ticks.x = element_line(colour = "black", size=1))+
  geom_abline(color="black", linetype="dashed", size=1)
ROCAge
#dev.off()

png("OutputROC/ROC_test_fittedValues_iter1045.png", width = 5, height = 4, units = 'in', res = 300)
ROCAge
dev.off()


# ---------------------------------------------
# ------------- OLD CODE ----------------------
# ---------------------------------------------

# # ------------- ANOVAS by age group ---------
# # -- Summary statistics
# std.error <- function(x) sd(x)/sqrt(length(x))
# 
# require("dplyr")
# table_train <- group_by(acc.df, behavior, ageGroup) %>%
#   summarise(
#     count = n(),
#     mean = mean(pct, na.rm = TRUE),
#     se = std.error(pct)
#   )
# 
# print(tbl_df(table_train), n=100)
# # behavior ageGroup count  mean      sd
# # <fct>    <fct>    <int> <dbl>   <dbl>
# #   1 rest     6      1044 0.890 0.0605 
# # 2 rest     7         1044 0.731 0.0712 
# # 3 rest     8         1044 0.765 0.0449 
# # 4 rest     9         1044 0.686 0.0628 
# # 5 rest     10        1044 0.861 0.0555 
# # 6 rest     11        1044 0.877 0.0661 
# # 7 rest     12        1044 0.792 0.0885 
# # 8 rest     13        1044 0.859 0.0744 
# # 9 rest     14        1044 0.998 0.0157 
# # 10 rest     15       1044 0.922 0.0803 
# # 11 rest     16       1044 1     0      
# # 12 rest     17       1044 1.000 0.00516
# # 13 movie    6         1044 0.885 0.0631 
# # 14 movie    7         1044 0.880 0.0433 
# # 15 movie    8         1044 0.922 0.0292 
# # 16 movie    9         1044 0.946 0.0380 
# # 17 movie    10        1044 0.750 0.0594 
# # 18 movie    11        1044 0.845 0.0479 
# # 19 movie    12        1044 0.887 0.0638 
# # 20 movie    13        1044 1     0      
# # 21 movie    14        1044 0.987 0.0471 
# # 22 movie    15        1044 0.733 0.0964 
# # 23 movie    16        1044 0.999 0.0145 
# # 24 movie    17        1044 0.911 0.0775 
# 
# 
# head(acc.df)
# acc.df6 <- acc.df[ which(acc.df$ageGroup==6),]
# df6.aov <- aov(pct ~ behavior+iteration, data = acc.df6)
# summary(df6.aov)
# # Df Sum Sq Mean Sq F value Pr(>F)  
# # behavior       1  0.015 0.01541   4.034 0.0447 *
# #   Residuals   2086  7.969 0.00382                 
# # ---
# #   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# 
# head(acc.df)
# acc.df7 <- acc.df[ which(acc.df$ageGroup==7),]
# df7.aov <- aov(pct ~ behavior, data = acc.df7)
# summary(df7.aov)
# # Df Sum Sq Mean Sq F value Pr(>F)    
# # behavior       1 11.528  11.528    3316 <2e-16 ***
# #   Residuals   2086  7.252   0.003                   
# # ---
# #   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# 
# head(acc.df)
# acc.df8 <- acc.df[ which(acc.df$ageGroup==8),]
# df8.aov <- aov(pct ~ behavior, data = acc.df8)
# summary(df8.aov)
# # Df Sum Sq Mean Sq F value Pr(>F)    
# # behavior       1 12.856  12.856    8960 <2e-16 ***
# #   Residuals   2086  2.993   0.001                   
# # ---
# #   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# 
# head(acc.df)
# acc.df9 <- acc.df[ which(acc.df$ageGroup==9),]
# df9.aov <- aov(pct ~ behavior, data = acc.df9)
# summary(df9.aov)
# 
# # Df Sum Sq Mean Sq F value Pr(>F)    
# # behavior       1  35.39   35.39   13141 <2e-16 ***
# #   Residuals   2086   5.62    0.00                   
# # ---
# #   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# head(acc.df)
# acc.df10 <- acc.df[ which(acc.df$ageGroup==10),]
# df10.aov <- aov(pct ~ behavior, data = acc.df10)
# summary(df10.aov)
# # Df Sum Sq Mean Sq F value Pr(>F)    
# # behavior       1  6.414   6.414    1943 <2e-16 ***
# #   Residuals   2086  6.886   0.003                   
# # ---
# #   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# 
# 
# head(acc.df)
# acc.df11 <- acc.df[ which(acc.df$ageGroup==11),]
# df11.aov <- aov(pct ~ behavior, data = acc.df11)
# summary(df11.aov)
# # Df Sum Sq Mean Sq F value Pr(>F)    
# # behavior       1  0.552  0.5520   165.7 <2e-16 ***
# #   Residuals   2086  6.951  0.0033                   
# # ---
# #   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# 
# 
# head(acc.df)
# acc.df12 <- acc.df[ which(acc.df$ageGroup==12),]
# df12.aov <- aov(pct ~ behavior, data = acc.df12)
# summary(df12.aov)
# # Df Sum Sq Mean Sq F value Pr(>F)    
# # behavior       1  4.721   4.721   793.8 <2e-16 ***
# #   Residuals   2086 12.407   0.006                   
# # ---
# #   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# 
# acc.df13 <- acc.df[ which(acc.df$ageGroup==13),]
# df13.aov <- aov(pct ~ behavior, data = acc.df13)
# summary(df13.aov)
# # Df Sum Sq Mean Sq F value Pr(>F)    
# # behavior       1 10.451  10.451    3781 <2e-16 ***
# #   Residuals   2086  5.766   0.003                   
# # ---
# #   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# 
# acc.df14 <- acc.df[ which(acc.df$ageGroup==14),]
# df14.aov <- aov(pct ~ behavior, data = acc.df14)
# summary(df14.aov)
# # Df Sum Sq Mean Sq F value   Pr(>F)    
# # behavior       1 0.0716 0.07165   58.23 3.53e-14 ***
# #   Residuals   2086 2.5667 0.00123                     
# # ---
# #   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# 
# acc.df15 <- acc.df[ which(acc.df$ageGroup==15),]
# df15.aov <- aov(pct ~ behavior, data = acc.df15)
# summary(df15.aov)
# # Df Sum Sq Mean Sq F value Pr(>F)    
# # behavior       1  18.71  18.708    2379 <2e-16 ***
# #   Residuals   2086  16.41   0.008                   
# # ---
# #   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# 
# acc.df16 <- acc.df[ which(acc.df$ageGroup==16),]
# df16.aov <- aov(pct ~ behavior, data = acc.df16)
# summary(df16.aov)
# 
# # Df  Sum Sq   Mean Sq F value Pr(>F)  
# # behavior       1 0.00039 0.0003879    3.71 0.0542 .
# # Residuals   2086 0.21811 0.0001046                 
# # ---
# #   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# acc.df17 <- acc.df[ which(acc.df$ageGroup==17),]
# df17.aov <- aov(pct ~ behavior, data = acc.df17)
# summary(df17.aov)
# # Df Sum Sq Mean Sq F value Pr(>F)    
# # behavior       1  4.126   4.126    1369 <2e-16 ***
# #   Residuals   2086  6.286   0.003                   
# # ---
# #   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# head(acc.df17)
# 
# 
# 