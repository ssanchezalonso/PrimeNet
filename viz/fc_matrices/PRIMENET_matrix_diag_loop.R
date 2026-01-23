
# --- Remove subcortex from FC matrixes and set diagonal to 1 - REST
setwd("/Users/ssanchezalonso/Desktop/bold2_poster")

file_names2 = list.files(getwd())
file_names2 = file_names2[grepl(".csv",file_names2)]
file_names2

# change diagonal to 1
for (filename in file_names2) {
  matrix <- read.csv(filename, sep="\t", header=FALSE); matrix_temp=as.matrix(matrix)
  diag(matrix_temp) <- 1
  write.table(matrix_temp, paste0("withDiag_",filename), row.names=FALSE, col.names=FALSE, sep=",")
}

# Store matrixes into RData object
# setwd("/Users/ssanchezalonso/Desktop/bold2_poster/withDiag")
# file_names2 = list.files(getwd())
# file_names2 = file_names2[grepl(".csv",file_names2)]
# file_names2
# 
# library(data.table) 
# temp <- lapply(file_names2, fread,  sep="\t", header=FALSE)
# data <- rbindlist(temp)
# save(data,file = "test.RData")
# FCmats <- load("test.RData")
# str(FCmats)

setwd("/Users/ssanchezalonso/Desktop/bold2_poster/withDiag")
matrix_1 <- read.csv("withDiag_NDARAA306NT2_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_2 <- read.csv("withDiag_NDARAH304ED7_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_3 <- read.csv("withDiag_NDARAP785CTE_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_4 <- read.csv("withDiag_NDARAX283MAK_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_5 <- read.csv("withDiag_NDARAX358NB5_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_6 <- read.csv("withDiag_NDARBL042LWN_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_7 <- read.csv("withDiag_NDARCA740UC8_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_8 <- read.csv("withDiag_NDARCV981XUY_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_9 <- read.csv("withDiag_NDARCY178KJP_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_10 <- read.csv("withDiag_NDARDJ970ELG_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_11 <- read.csv("withDiag_NDARDN489EXJ_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_12 <- read.csv("withDiag_NDARDN996CPF_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_13 <- read.csv("withDiag_NDARDX872VH6_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_14 <- read.csv("withDiag_NDARDZ627XFA_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_15 <- read.csv("withDiag_NDAREG013BLG_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_16 <- read.csv("withDiag_NDAREW661NZJ_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_17 <- read.csv("withDiag_NDARFE299MWU_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_18 <- read.csv("withDiag_NDARFX710UZA_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_19 <- read.csv("withDiag_NDARGF543PM2_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_20 <- read.csv("withDiag_NDARGR354WBH_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_21 <- read.csv("withDiag_NDARHM475DC5_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_22 <- read.csv("withDiag_NDARHP841RMR_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_23 <- read.csv("withDiag_NDARHX418ZGJ_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_24 <- read.csv("withDiag_NDARJB366HYJ_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_25 <- read.csv("withDiag_NDARJD235KZA_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_26 <- read.csv("withDiag_NDARJH910CGX_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_27 <- read.csv("withDiag_NDARJJ345VHW_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_28 <- read.csv("withDiag_NDARKJ322ELL_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_29 <- read.csv("withDiag_NDARKP053GCC_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_30 <- read.csv("withDiag_NDARKR155ME9_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_31 <- read.csv("withDiag_NDARKT540ZW0_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_32 <- read.csv("withDiag_NDARLG154ZA3_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_33 <- read.csv("withDiag_NDARLM877UZM_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_34 <- read.csv("withDiag_NDARLR039GJL_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_35 <- read.csv("withDiag_NDARLU111UYF_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_36 <- read.csv("withDiag_NDARMJ333WJM_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_37 <- read.csv("withDiag_NDARMJ495DE0_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_38 <- read.csv("withDiag_NDARMM486AJU_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_39 <- read.csv("withDiag_NDARMT882AWE_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_40 <- read.csv("withDiag_NDARMU518TVN_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_41 <- read.csv("withDiag_NDARMX482GWR_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_42 <- read.csv("withDiag_NDARND697FLK_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_43 <- read.csv("withDiag_NDARNX125KJ1_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_44 <- read.csv("withDiag_NDARNY205RK8_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_45 <- read.csv("withDiag_NDARNY894TH7_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_46 <- read.csv("withDiag_NDARNZ610KZY_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_47 <- read.csv("withDiag_NDARPF042DD2_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_48 <- read.csv("withDiag_NDARPG847LB8_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_49 <- read.csv("withDiag_NDARPL596YTD_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_50 <- read.csv("withDiag_NDARRA719CPH_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_51 <- read.csv("withDiag_NDARRB338YZ0_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_52 <- read.csv("withDiag_NDARRM122UPB_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_53 <- read.csv("withDiag_NDARRP008LJ6_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_54 <- read.csv("withDiag_NDARRU499DP2_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_55 <- read.csv("withDiag_NDARRV941EAC_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_56 <- read.csv("withDiag_NDARRZ927VC3_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_57 <- read.csv("withDiag_NDARTC527WPZ_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_58 <- read.csv("withDiag_NDARTN173MXV_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_59 <- read.csv("withDiag_NDARTW404GKM_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_60 <- read.csv("withDiag_NDARUD776KFT_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_61 <- read.csv("withDiag_NDARUK054GTN_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_62 <- read.csv("withDiag_NDARUY730ANT_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_63 <- read.csv("withDiag_NDARVG958MHH_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_64 <- read.csv("withDiag_NDARVV926KLM_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_65 <- read.csv("withDiag_NDARWF593BNF_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_66 <- read.csv("withDiag_NDARWM656UWL_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_67 <- read.csv("withDiag_NDARWR628EFJ_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_68 <- read.csv("withDiag_NDARWU876CWH_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_69 <- read.csv("withDiag_NDARWV568MEU_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_70 <- read.csv("withDiag_NDARXE542EMB_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_71 <- read.csv("withDiag_NDARYK164AEJ_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_72 <- read.csv("withDiag_NDARYW622BCK_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_73 <- read.csv("withDiag_NDARZG081LYG_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_74 <- read.csv("withDiag_NDARZR529EJ1_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
matrix_75 <- read.csv("withDiag_NDARZW363UGM_bold2_Atlas_s_hpss_res-mVWMWB_lpss_BOLD-CAB-NP-v1.0_r_Fz.pconn.csv", sep="\t", header=TRUE)
class(matrix_1)

# Save matrixes to Rdata object
save(matrix_1, matrix_2, matrix_3, matrix_4, matrix_5, matrix_6, matrix_7, matrix_8, matrix_9, matrix_10,
     matrix_11, matrix_12, matrix_13, matrix_14, matrix_15, matrix_16, matrix_17, matrix_18, matrix_19, matrix_20,
     matrix_21, matrix_22, matrix_23, matrix_24, matrix_25, matrix_26, matrix_27, matrix_28, matrix_29, matrix_30,
     matrix_31, matrix_32, matrix_33, matrix_34, matrix_35, matrix_36, matrix_37, matrix_38, matrix_39, matrix_40,
     matrix_41, matrix_42, matrix_43, matrix_44, matrix_45, matrix_46, matrix_47, matrix_48, matrix_49, matrix_50,
     matrix_51, matrix_52, matrix_53, matrix_54, matrix_55, matrix_56, matrix_57, matrix_58, matrix_59, matrix_60,
     matrix_61, matrix_62, matrix_63, matrix_64, matrix_65, matrix_66, matrix_67, matrix_68, matrix_69, matrix_70,
     matrix_71, matrix_72, matrix_73, matrix_74, matrix_75,file = "FCmats.RData")
FCmats <- load("FCmats.RData")
str(FCmats)
FCmats[1]

matrix_1

for (filename in file_names2) {
  matrix <- read.csv(filename, sep="\t", header=FALSE); matrix2=as.matrix(matrix)
  matrix2_temp <- matrix2[-c(361:718), ]
  matrix_final <- matrix2_temp[ ,-c(361:718)]
  diag(matrix_final) <- 1
  write.table(matrix_final, paste0("rest_cortexOnly_",filename), row.names=FALSE, col.names=FALSE, sep=",")
}



# --- Remove subcortex from FC matrixes and set diagonal to 1 - MOVIE
setwd("/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/NeuroImage_movie1_pconn")

file_names2 = list.files(getwd())
file_names2 = file_names2[grepl(".csv",file_names2)]
file_names2

for (filename in file_names2) {
  matrix <- read.csv(filename, sep="\t", header=FALSE); matrix2=as.matrix(matrix)
  matrix2_temp <- matrix2[-c(361:718), ]
  matrix_final <- matrix2_temp[ ,-c(361:718)]
  diag(matrix_final) <- 1
  write.table(matrix_final, paste0("bold6_cortexOnly_",filename), row.names=FALSE, col.names=FALSE, sep=",")
}





# --- Set diagonal to 1 for data1 -- MOVIE
library(tseries)
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2_pconn")
# 
file_names = list.files(getwd())
file_names = file_names[grepl(".csv",file_names)]
file_names

for (filename in file_names) {
  matrix <- read.csv(filename, sep="\t", header=FALSE)
  matrix2=as.matrix(matrix)
  diag(matrix2) <- 1
  write.table(matrix2, paste0("movieDM_",filename), row.names=FALSE, col.names=FALSE, sep=",")
}


# Set diagonal to 1 for data2 -- REST
setwd("/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_rest1_pconn")

file_names2 = list.files(getwd())
file_names2 = file_names2[grepl(".csv",file_names2)]
file_names2

for (filename in file_names2) {
  matrix <- read.csv(filename, sep="\t", header=FALSE)
  matrix2=as.matrix(matrix)
  diag(matrix2) <- 1
  write.table(matrix2, paste0("rest_",filename), row.names=FALSE, col.names=FALSE, sep=",")
}

