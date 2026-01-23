# bash script for PRIMENET visualization

# Convert csv vector to pscalar
WorkDir="/Users/ssanchezalonso/Desktop/main_folder/Research/ResearchProjects/hbn.BBRF/HNB_BBRF_INSAR_poster/bold2_poster/masks_pc3"
CIFTITemplate="/Users/ssanchezalonso/Desktop/main_folder/Research/ResearchProjects/hbn.BBRF/HNB_BBRF_INSAR_poster/bold2_poster/masks_pc3/bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_cov_GBC.pscalar.nii"
CIFTIOutDir="/Users/ssanchezalonso/Desktop/main_folder/Research/ResearchProjects/hbn.BBRF/HNB_BBRF_INSAR_poster/bold2_poster/masks_pc3"
MATS="mask_CVresults_pmat_term1___N125_80perc_all_CV-1.9e-07-LOOCV-157-vct-threshold2.csv"

cd ${WorkDir}
if [ ! -d ${OutputFolder} ]; then mkdir -p ${OutputFolder}; fi

csv-to-pscalar() {
    cat ${MAT} | tr  "," "\t"  > ${MAT}.txt;
    wb_command -cifti-convert -from-text ${WorkDir}/${MAT}.txt ${CIFTITemplate} ${CIFTIOutDir}/${MAT}.pscalar.nii; 
}

for MAT in ${MATS}; do csv-to-pscalar; done

# ----- Convert csv file to pconn
WorkDir="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2-bold1_diff_unthresholded"
CIFTITemplate="/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_cov.pconn.nii"
CIFTIOutDir="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2-bold1_diff_unthresholded"
MATS="fcmatrix_thresholded_difference_n63_MovieDM_bold7-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv"

cd ${WorkDir}
if [ ! -d ${OutputFolder} ]; then mkdir -p ${OutputFolder}; fi

csv-to-pconn() {
    cat ${MAT} | tr  "," "\t"  > ${MAT}.txt;
    wb_command -cifti-convert -from-text ${WorkDir}/${MAT}.txt ${CIFTITemplate} ${CIFTIOutDir}/${MAT}.pconn.nii; 
}

for MAT in ${MATS}; do csv-to-pconn; done


# ----- Convert pconn to csv file
WorkDir="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2_pconn"
CIFTIOutDir="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2_pconn"
MATS="fcmatrix_unthresholded_difference_n78_MovieDM_bold7-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii"

cd ${WorkDir}
if [ ! -d ${CIFTIOutDir} ]; then mkdir -p ${CIFTIOutDir}; fi

pconn-to-csv() {
    wb_command -cifti-convert -to-text ${WorkDir}/${MAT}  ${CIFTIOutDir}/${MAT}.csv; 
}
for MAT in ${MATS}; do pconn-to-csv; done


#  ----- Convert SEVERAL pconn files to csv files across sites
# bold7 
CASES="NDARGZ038DRL NDARGX443CEU NDARGM196JMM NDARGL800LDW NDARGK041TPB NDARGJ395FKP NDARGE536BGD NDARGB441VVD NDARGB000CW8 NDARFY009MNL NDARFW972KFQ NDARFV780ABD NDARFM749LF3 NDARFM619GTV NDARFG851ZNZ NDAREK801BPB NDAREE675XRY NDAREC964CRA NDARDY150ZP9 NDARDV245WJG NDARDR067YMC NDARDL511UND NDARDH086ZKK NDARDC704GKW NDARCW963FP9 NDARCW933FD5 NDARCU118LMX NDARCR582GKJ NDARCM302VJ1 NDARCM135DVC NDARCL590LPD NDARCG808HDJ NDARCG159AAP NDARCF052AE0 NDARCA690EBC NDARCA153NKE NDARBU928LV0 NDARBK638HLZ NDARBK082PDD NDARBG188RA5 NDARBE123PWH NDARAV610EY3 NDARAG340ERT NDARAE012DGA NDARLZ701LJ3 NDARLY483UNZ NDARLR030EW6 NDARLM196YRG NDARLL720BGU NDARLF446MT5 NDARKY667THK NDARKP815KPZ NDARKN509RP9 NDARKF909WM5 NDARJZ679KXJ NDARJX258XF0 NDARJV377HG4 NDARJV268PNW NDARJP444DZM NDARJL303FKR NDARJF517HC8 NDARJE686DJL NDARJC010YYF NDARHX963YU1 NDARHU896TWV NDARHR372GJ7 NDARHD931FNA NDARHC825ZFZ NDARHB764VZ2 NDARPW577WJ7 NDARPL215MTH NDARPF937BDQ NDARPE056ACA NDARPC817XZ5 NDARNT541VT2 NDARNR734JZH NDARNL134VF0 NDARNH147WGN NDARNF873FCV NDARNE758RD6 NDARND348HB3 NDARMW178UDD NDARMV605LGH NDARMV319CAT NDARMU053YEU NDARMT784NED NDARMM137PT6 NDARMK825WAX NDARMH249AWF NDARMA449YB6 NDARMA449JDZ NDARTW889JN9 NDARTU777GVV NDARTK933KL9 NDARTH473LF8 NDARTG679NKQ NDARTE785ZMJ NDARRY280KNW NDARRY006EMB NDARRW940BL6 NDARRW680PHD NDARRV480PU1 NDARRU979UBW NDARRP818DWL NDARRK882CLT NDARRK213WCF NDARRJ989YPA NDARRG199RU4 NDARRD326KB9 NDARRC295CHW NDARPW786GC4 NDARWA622HHZ NDARVT488RXJ NDARVC711ZK0 NDARVC195NLH NDARVB151GXF NDARUW816MP3 NDARUV041YCY NDARUT470BM4 NDARUR987CDM NDARUP249AMD NDARUM791WPF NDARUL456EER NDARUJ779NM0 NDARUG323DM3 NDARUC851WHU NDARTX659HAF NDARYA503XVQ NDARXZ902NFM NDARXY532ZTT NDARXV294YRJ NDARXU018RGY NDARXR637JER NDARXR346UT5 NDARXH597ML1 NDARXF203DCD NDARXE193CZ1 NDARXD502MC1 NDARXB692PXC NDARWR678HLF NDARWR247CE1 NDARWP595TE6 NDARWN523GVF NDARWH725TXP NDARWG798MJG NDARZW930MF2 NDARZM903TNL NDARZJ016GL0 NDARZE963MEU NDARYU120NDA NDARYR829KD8 NDARYM277DEA NDARYL758JGG NDARYL124VM6 NDARYH697TPA"
CASES="NDARYA955CY1"

StudyFolder="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2_pconn"
for CASE in ${CASES}; do wb_command -cifti-convert -to-text  ${StudyFolder}/${CASE}_bold7_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.nii ${StudyFolder}/${CASE}_bold7_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv; done

# ----- Reorder PCONN value to be ordered by network
StudyFolder="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2_pconn"
AtlasFolder="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate"
OutputFolder="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2_pconn"

cd ${StudyFolder}
if [ ! -d ${OutputFolder} ]; then mkdir -p ${OutputFolder}; fi

wb_command -cifti-reorder fcmatrix_unthresholded_difference_n78_MovieDM_bold7-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.csv.pconn.nii COLUMN ${AtlasFolder}/ColeAnticevicNetPartition/cortex_subcortex_community_order.txt fcmatrix_unthresholded_difference_n78_MovieDM_bold7-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii
wb_command -cifti-reorder fcmatrix_unthresholded_difference_n78_MovieDM_bold7-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii     ROW ${AtlasFolder}/ColeAnticevicNetPartition/cortex_subcortex_community_order.txt  fcmatrix_unthresholded_difference_n78_MovieDM_bold7-bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.REORDERED.pconn.nii          


# ----- Reorder PSCALAR to be ordered by network
StudyFolder="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2_pconn"
AtlasFolder="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate"
OutputFolder="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/PRIMENET.Methods.manuscript/FCTemplate/NeuroImage_movie2_pconn"

cd ${StudyFolder}
if [ ! -d ${OutputFolder} ]; then mkdir -p ${OutputFolder}; fi

wb_command -cifti-reorder fcmatrices_rest_n157_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean.pscalar.nii COLUMN ${AtlasFolder}/ColeAnticevicNetPartition/cortex_subcortex_community_order.txt fcmatrices_rest_n157_mean_pmask_term2_sum_1050iter_p1.9e-07_binaryMask_edgeMean_REORDERED.pscalar.nii












