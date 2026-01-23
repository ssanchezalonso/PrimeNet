#!/bin/bash


# ------------------------------------
# ----- MISCELLANEOUS COMMANDS -------
# ------------------------------------

# Push code to Bitbucket
PRIMENET_REPO="/Users/ss2569/Desktop/Research/Software/primenet"
export PRIMENET_REPO; export PATH="$PATH:$PRIMENET_REPO"; export PATH

gitpushprimenet() {
cd $PRIMENET_REPO
git add --all
git commit -m 'First update with hbn_asd_project'
git push origin master
}

# Clone git hub repository in local directory. First, make sure you are in local directory
git clone git@bitbucket.org:sanchezalonsosara/primenet.git
open -a TextWrangler ./*

# Check/load available pacakages on Grace
module spyder
module load Rpkgs/VEGAN/2.4-0


# Install R packages using local library
export R_LIBS=$HOME/project/r_libs/
#mkdir $R_LIBS
#module load Apps/R/3.5.1-generic
module load R
R
install.packages("hypergeo", repos="http://cran.r-project.org")
install.packages("contfrac", repos="http://cran.r-project.org")
install.packages("deSolve", repos="http://cran.r-project.org")
install.packages("R.matlab", repos="http://cran.r-project.org")
install.packages("stats", repos="http://cran.r-project.org")
install.packages("nlme", repos="http://cran.r-project.org")
install.packages("traitr", repos="http://cran.r-project.org")
install.packages("aod", repos="http://cran.r-project.org")
install.packages("ggplot2", repos="http://cran.r-project.org")
install.packages("glm2", repos="http://cran.r-project.org")
install.packages("gdata", repos="http://cran.r-project.org")
install.packages("e1071", repos="http://cran.r-project.org")
install.packages("kernlab", repos="http://cran.r-project.org")
install.packages("e1071", repos="http://cran.r-project.org")
install.packages("ISLR", repos="http://cran.r-project.org")
install.packages("RColorBrewer", repos="http://cran.r-project.org")
install.packages("caTools", repos="http://cran.r-project.org")
install.packages("GGally", repos="http://cran.r-project.org")
install.packages("ROCR", repos="http://cran.r-project.org")
install.packages("abind", repos="http://cran.r-project.org")
install.packages("precrec", repos="http://cran.r-project.org")
install.packages("Cairo", repos="http://cran.r-project.org")
install.packages("Cairo", repos="http://cran.r-project.org")
install.packages("data.table", repos="http://cran.r-project.org")
install.packages("ROCR", repos="http://cran.r-project.org")



# Install R packages using conda
module load Tools/miniconda
echo "export CONDA_ENVS_PATH=~/project/conda_envs:$CONDA_ENVS_PATH" >> ~/.bashrc
source ~/.bashrc
conda create -n r_env r-essentials r-base

# Find a specific file name across subdirectories:
find . -name 'iter1dat.csv' | wc
find . -name 'iter1data_test.csv' | wc
find . -name 'iter1__term2_N125_80perc_all_CV-1.9e-07-LOOCV-157__train_predictions.csv' | wc
find . -name 'iter1__term2N125_80perc_all_CV-1.9e-07-LOOCV-157__test_predictions.csv' | wc


# Bonferroni corrected pvalue
0.05/((718*718)/2-718) = 0.00000019


# Remove log files
rm -r *.log

# How to retrieve header of nii.gz file:
fslhd /gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/subjects-CBIC/sub-NDARAY461TZZ/func/sub-NDARAY461TZZ_task-rest_run-1_bold.nii.gz
-You can  find the follwoing information on data acquisition in the ni.gz file:
dim1           90 - Acquisition matrix
dim2           90 - Acquisition matrix
dim3           66 - number of slices per volume
dim4           370 - volumetric images per subject

You can find additional information in the json file:
    "RepetitionTime": 0.8 (x1000= 800)
    "SliceThickness": 2.4 (voxel size)
     "FlipAngle": 52
     "EchoTime": 0.03  (x1000=30)
Acquisition matrix * voxel size = field of view (e.g., 90*2.4=216)


# -------------------------------------------
# ------------ PRIMENET - Permute -----------
# -------------------------------------------
# set number of "Runs" to however many iterations you want
# sshcpuday

# -- Single job sbatch
StudyFolder="/gpfs/loomis/home.grace/fas/aslin/ss2569/scratch60/PRIMENET_bolds6-7_concatenatedRest1-2/bold7_movie2DM_750Frames"
cd ${StudyFolder}
unset Iterations; Iterations=1
unset Runs; Runs=1
unset Run; Run=1
unset FunctionToRun; FunctionToRun="PRIMENET_Permute"; export FunctionToRun

Command="${PRIMENET_REPO}/PRIMENET_Processing.sh \
    --path=${StudyFolder} \
    --iterations=${Iterations} \
    --function=${FunctionToRun} \
    --slurmrun=yes \
    --slurmscript=${PRIMENET_REPO}/PRIMENET_Permute_slurmBatch.sh "

 while [[ ${Run} -le ${Runs} ]]; do eval ${Command}; let Run=Run+1; done
 
 
 

PRIMENET_REPO="/gpfs/project/fas/n3/Users/aa353/PN/primenet"; export PRIMENET_REPO; PATH=${PRIMENET_REPO}:${PATH}; export PATH
StudyFolder="/gpfs/project/fas/n3/Users/aa353/PN/bold7_movie2DM_450Frames"
cd ${StudyFolder}
unset Iterations; Iterations=1
unset Runs; Runs=250
unset Run; Run=1
unset FunctionToRun; FunctionToRun="PRIMENET_Permute"; export FunctionToRun
Command="${PRIMENET_REPO}/PRIMENET_Processing.sh \
    --path=${StudyFolder} \
    --iterations=${Iterations} \
    --function=${FunctionToRun} \
    --slurmrun=yes \
    --slurmscript=${PRIMENET_REPO}/PRIMENET_Permute_slurmBatch.sh "
while [[ ${Run} -le ${Runs} ]]; do eval ${Command}; let Run=Run+1; done




# # -- SLURM array
# StudyFolder="/gpfs/loomis/home.grace/fas/aslin/ss2569/scratch60/bold7_movie1TP_175Frames"
# cd ${StudyFolder}
# unset Iterations; Iterations=1
# unset Runs; Runs=200
# unset Run; Run=1
# unset FunctionToRun; FunctionToRun="PRIMENET_Permute"; export FunctionToRun
# #TimeStamp=`date +%F-%H-%M-%S-%N`
# TimeStamp=`date +%F-%H-%M-%S`
#
#
# # -- Test code
# # ArrayCommand='echo "Hello world!" >> ~/dsqTest.out'
# # dsqArrayFile="$HOME/dsqTest_JobArray_n${Runs}_${TimeStamp}.out"
#
# # -- The code below must be submitted together
# ArrayCommand="${PRIMENET_REPO}/PRIMENET_Processing.sh \
# --path=${StudyFolder} \
# --iterations=${Iterations} \
# --function=${FunctionToRun}"
# dsqArrayFile="${StudyFolder}/PRIMENET_Processing_JobArray_n${Runs}_${TimeStamp}.out"
#
# while [[ ${Run} -le ${Runs} ]]; do
#     if [[ -z `ls ${dsqArrayFile}` ]]; then
#        touch ${dsqArrayFile}
#     fi
#     echo ${ArrayCommand} >> ${dsqArrayFile}
# let Run=Run+1; done


# -- SLURM array
StudyFolder="/gpfs/loomis/home.grace/fas/aslin/ss2569/scratch60/PRIMENET_bolds6-7_concatenatedRest1-2/bold7_movie2DM_450Frames"
cd ${StudyFolder}
unset Iterations; Iterations=1
unset Runs; Runs=300
unset Run; Run=1
unset FunctionToRun; FunctionToRun="PRIMENET_Permute"; export FunctionToRun
TimeStamp=`date +%F-%H-%M-%S-%N`

# -- Test code
# ArrayCommand='echo "Hello world!" >> ~/dsqTest.out'
# dsqArrayFile="$HOME/dsqTest_JobArray_n${Runs}_${TimeStamp}.out"

ArrayCommand="${PRIMENET_REPO}/PRIMENET_Processing.sh \
--path=${StudyFolder} \
--iterations=${Iterations} \
--function=${FunctionToRun}"
dsqArrayFile="${StudyFolder}/PRIMENET_Processing_JobArray_n${Runs}_${TimeStamp}.out"

while [[ ${Run} -le ${Runs} ]]; do
if [[ -z `ls ${dsqArrayFile}` ]]; then
touch ${dsqArrayFile}
fi
echo ${ArrayCommand} >> ${dsqArrayFile}
let Run=Run+1; done

# next step
module load dSQ
dsq --job-file ${dsqArrayFile} --mem-per-cpu 30g -t 23:59:00 --mail-type ALL
dsqScript=`ls *.sh -t | head -n1`

sbatch ${dsqScript}


#
# /gpfs/loomis/home.grace/fas/aslin/ss2569/project/software/primenet/PRIMENET_Processing.sh
# --path='/gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/analysis/PRIMENET'
# --iterations='1'
# --function='PRIMENET_Permute'
# --slurmrun='yes'
# --slurmscript='/gpfs/loomis/home.grace/fas/aslin/ss2569/project/software/primenet/PRIMENET_Permute_slurmBatch.sh'
#
#
# # This function works
# sshcpuday
# StudyFolder="/gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/analysis/PRIMENET"
# IterFolder="/gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/analysis/PRIMENET/Results"
# cd ${StudyFolder}
#
# PRIMENET_Permute() {
#
#     # RunCommand="${PRIMENET_REPO}/PRIMENET.RPackages.R "
#     R --slave -f ${PRIMENET_REPO}/PRIMENET_Permutations.R
#  }
#
#
# PRIMENET_Permute
#


# -----------------------------------------------------------
# ------------ File Conversion for Visualization ------------
# -----------------------------------------------------------
WorkDir="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/CVresults___N125_80perc_all_CV-0.001-LOOCV-157"
CIFTITemplate="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_cov.pconn.nii"
CIFTIOutDir="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/CVresults___N125_80perc_all_CV-0.001-LOOCV-157"
MATS="iter1__CVresults_fmat_term2___N125_80perc_all_CV-9e-07-LOOCV-157_scalar_vct_1iter.csv"

csv-to-pconn() {
    cat ${MAT} | tr  "," "\t"  > ${MAT}.txt;
    wb_command -cifti-convert -from-text ${WorkDir}/${MAT}.txt ${CIFTITemplate} ${CIFTIOutDir}/${MAT}.pconn.nii;
}

for MAT in ${MATS}; do csv-to-pconn; done

/gpfs/loomis/home.grace/fas/aslin/ss2569/scratch60/PRIMENET_bolds6-7_concatenatedRest1-2/bold7_movie2DM_750Frames/Results,,1594651953000
# -----------------------------------------------------------
# ----- Move iteration files to single folder ---------------
# -----------------------------------------------------------
# Transfer mats for term 2 to one folder
OriginalOutputNames="iter1__SVM_data_test.csv"
InputPath="/gpfs/loomis/home.grace/fas/aslin/ss2569/scratch60/bold7_movie2DM_750Frames/Results"
Prefix="Results_Iteration_1_"
OutputPath="/gpfs/loomis/home.grace/fas/aslin/ss2569/scratch60/bold7_movie2DM_750Frames/Results/data"

#function_renameoutputs() {
echo "Input path --> ${InputPath}"
cd ${InputPath}
if [ ! -d ${OutputPath} ]; then mkdir -p ${OutputPath}; fi
echo "Input path --> ${OutputPath}"
echo "Original names --> ${OriginalOutputNames}"
for OriginalOutputName in ${OriginalOutputNames}; do
    echo "  -- Working on name --> ${OriginalOutputName}"
    FILES=`ls ${Prefix}*/${OriginalOutputName}`
    for FILE in ${FILES}; do
        Name=`echo ${FILE} | tr -s '/' '_'`
        cp ${FILE} ${OutputPath}/${Name}
    done
done
#}


OriginalOutputNames="iter1__term2_N67_80perc_all_CV--1.9e-07-LOOCV-84__train_fittedValues.csv"
InputPath="/gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/analysis/PRIMENET_NI_N78_movie1TP/Results"
Prefix="Results_Iteration_1_"
OutputPath="/gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/analysis/PRIMENET_NI_N78_movie1TP/Results/trainFitted"

#function_renameoutputs() {
echo "Input path --> ${InputPath}"
cd ${InputPath}
if [ ! -d ${OutputPath} ]; then mkdir -p ${OutputPath}; fi
echo "Input path --> ${OutputPath}"
echo "Original names --> ${OriginalOutputNames}"
for OriginalOutputName in ${OriginalOutputNames}; do
    echo "  -- Working on name --> ${OriginalOutputName}"
    FILES=`ls ${Prefix}*/${OriginalOutputName}`
    for FILE in ${FILES}; do
        Name=`echo ${FILE} | tr -s '/' '_'`
        cp ${FILE} ${OutputPath}/${Name}
    done
done
#}

OriginalOutputNames="iter1__term2_N67_80perc_all_CV--1.9e-07-LOOCV-84__test2_fittedValues.csv"
InputPath="/gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/analysis/PRIMENET_NI_N78_movie1TP/Results"
Prefix="Results_Iteration_1_"
OutputPath="/gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/analysis/PRIMENET_NI_N78_movie1TP/Results/testFitted2"

#function_renameoutputs() {
echo "Input path --> ${InputPath}"
cd ${InputPath}
if [ ! -d ${OutputPath} ]; then mkdir -p ${OutputPath}; fi
echo "Input path --> ${OutputPath}"
echo "Original names --> ${OriginalOutputNames}"
for OriginalOutputName in ${OriginalOutputNames}; do
    echo "  -- Working on name --> ${OriginalOutputName}"
    FILES=`ls ${Prefix}*/${OriginalOutputName}`
    for FILE in ${FILES}; do
        Name=`echo ${FILE} | tr -s '/' '_'`
        cp ${FILE} ${OutputPath}/${Name}
    done
done
#}

OriginalOutputNames="iter1__term2_N125_80perc_all_CV--1.9e-07-LOOCV-157__train_fittedValues.csv"
InputPath="/gpfs/loomis/home.grace/fas/aslin/ss2569/scratch60/PRIMENET_bolds6-7_concatenatedRest1-2/bold7_movie2DM_325Frames/Results"
Prefix="Results_Iteration_1_"
OutputPath="/gpfs/loomis/home.grace/fas/aslin/ss2569/scratch60/PRIMENET_bolds6-7_concatenatedRest1-2/bold7_movie2DM_325Frames/Results/trainFitted"

#function_renameoutputs() {
echo "Input path --> ${InputPath}"
cd ${InputPath}
if [ ! -d ${OutputPath} ]; then mkdir -p ${OutputPath}; fi
echo "Input path --> ${OutputPath}"
echo "Original names --> ${OriginalOutputNames}"
for OriginalOutputName in ${OriginalOutputNames}; do
    echo "  -- Working on name --> ${OriginalOutputName}"
    FILES=`ls ${Prefix}*/${OriginalOutputName}`
    for FILE in ${FILES}; do
        Name=`echo ${FILE} | tr -s '/' '_'`
        cp ${FILE} ${OutputPath}/${Name}
    done
done
#}

OriginalOutputNames="iter1__term2N125_80perc_all_CV--1.9e-07-LOOCV-157__test_fittedValues.csv"
InputPath="/gpfs/loomis/home.grace/fas/aslin/ss2569/scratch60/PRIMENET_bolds6-7_concatenatedRest1-2/bold7_movie2DM_325Frames/Results"
Prefix="Results_Iteration_1_"
OutputPath="/gpfs/loomis/home.grace/fas/aslin/ss2569/scratch60/PRIMENET_bolds6-7_concatenatedRest1-2/bold7_movie2DM_325Frames/Results/testFitted"

#function_renameoutputs() {
echo "Input path --> ${InputPath}"
cd ${InputPath}
if [ ! -d ${OutputPath} ]; then mkdir -p ${OutputPath}; fi
echo "Input path --> ${OutputPath}"
echo "Original names --> ${OriginalOutputNames}"
for OriginalOutputName in ${OriginalOutputNames}; do
    echo "  -- Working on name --> ${OriginalOutputName}"
    FILES=`ls ${Prefix}*/${OriginalOutputName}`
    for FILE in ${FILES}; do
        Name=`echo ${FILE} | tr -s '/' '_'`
        cp ${FILE} ${OutputPath}/${Name}
    done
done
#}


OriginalOutputNames="iter1__term2_N125_80perc_all_CV--1.9e-07-LOOCV-157__train_fittedValues.csv"
InputPath="/gpfs/project/fas/n3/Users/aa353/PN/bold7_movie2DM_550Frames/Results"
Prefix="Results_Iteration_1_"
OutputPath="/gpfs/project/fas/n3/Users/aa353/PN/bold7_movie2DM_550Frames/Results/trainFitted"

#function_renameoutputs() {
echo "Input path --> ${InputPath}"
cd ${InputPath}
if [ ! -d ${OutputPath} ]; then mkdir -p ${OutputPath}; fi
echo "Input path --> ${OutputPath}"
echo "Original names --> ${OriginalOutputNames}"
for OriginalOutputName in ${OriginalOutputNames}; do
    echo "  -- Working on name --> ${OriginalOutputName}"
    FILES=`ls ${Prefix}*/${OriginalOutputName}`
    for FILE in ${FILES}; do
        Name=`echo ${FILE} | tr -s '/' '_'`
        cp ${FILE} ${OutputPath}/${Name}
    done
done
#}




OriginalOutputNames="iter1__term2N125_80perc_all_CV--1.9e-07-LOOCV-157__test_fittedValues.csv"
InputPath="/gpfs/project/fas/n3/Users/aa353/PN/bold7_movie2DM_550Frames/Results"
Prefix="Results_Iteration_1_"
OutputPath="/gpfs/project/fas/n3/Users/aa353/PN/bold7_movie2DM_550Frames/Results/testFitted"

#function_renameoutputs() {
echo "Input path --> ${InputPath}"
cd ${InputPath}
if [ ! -d ${OutputPath} ]; then mkdir -p ${OutputPath}; fi
echo "Input path --> ${OutputPath}"
echo "Original names --> ${OriginalOutputNames}"
for OriginalOutputName in ${OriginalOutputNames}; do
    echo "  -- Working on name --> ${OriginalOutputName}"
    FILES=`ls ${Prefix}*/${OriginalOutputName}`
    for FILE in ${FILES}; do
        Name=`echo ${FILE} | tr -s '/' '_'`
        cp ${FILE} ${OutputPath}/${Name}
    done
done
#}



# --------------------------------------------------------------
# ------------------------- BOLD Movement and SNR --------------
# --------------------------------------------------------------
# Note that the code produces two files within the folder 'Movement' called scrub and stats.


# SNR & Mov Scrub code
#BOLDS="1  6"
BOLDS="7"

# -- RU
CASES="sub-NDARAE012DGA sub-NDARAG340ERT  sub-NDARAV610EY3 sub-NDARBE123PWH sub-NDARBK082PDD sub-NDARBU928LV0 sub-NDARCA153NKE sub-NDARCA690EBC sub-NDARCL590LPD sub-NDARCM135DVC sub-NDARCM302VJ1 sub-NDARCU118LMX sub-NDARCW933FD5 sub-NDARCW963FP9 sub-NDARDC704GKW sub-NDARDL511UND sub-NDARDR067YMC sub-NDARDY150ZP9 sub-NDAREC964CRA sub-NDAREK801BPB sub-NDARFV780ABD sub-NDARFW972KFQ sub-NDARFY009MNL sub-NDARGB441VVD sub-NDARGE536BGD sub-NDARGJ395FKP sub-NDARGK041TPB sub-NDARGL800LDW sub-NDARGX443CEU sub-NDARGZ038DRL sub-NDARHB764VZ2 sub-NDARHR372GJ7 sub-NDARJE686DJL sub-NDARJL303FKR sub-NDARJP444DZM sub-NDARJV268PNW sub-NDARJV377HG4 sub-NDARJZ679KXJ sub-NDARKF909WM5 sub-NDARKN509RP9 sub-NDARKP815KPZ sub-NDARKY667THK sub-NDARLL720BGU sub-NDARLR030EW6 sub-NDARLY483UNZ sub-NDARMA449JDZ sub-NDARMH249AWF sub-NDARMM137PT6 sub-NDARMT784NED sub-NDARMU053YEU sub-NDARMW178UDD sub-NDARND348HB3 sub-NDARNE758RD6 sub-NDARNL134VF0 sub-NDARNR734JZH sub-NDARNT541VT2 sub-NDARPC817XZ5 sub-NDARPE056ACA sub-NDARPW577WJ7 sub-NDARPW786GC4 sub-NDARRD326KB9 sub-NDARRG199RU4 sub-NDARRJ989YPA sub-NDARRK213WCF sub-NDARRK882CLT sub-NDARRP818DWL sub-NDARRV480PU1 sub-NDARRW940BL6 sub-NDARRY280KNW sub-NDARTE785ZMJ sub-NDARTH473LF8 sub-NDARTK933KL9 sub-NDARTU777GVV sub-NDARTW889JN9 sub-NDARTX659HAF sub-NDARUC851WHU sub-NDARUG323DM3 sub-NDARUJ779NM0 sub-NDARUL456EER sub-NDARUM791WPF sub-NDARUP249AMD sub-NDARUR987CDM sub-NDARUT470BM4 sub-NDARUW816MP3 sub-NDARVT488RXJ sub-NDARWA622HHZ sub-NDARWG798MJG sub-NDARWH725TXP sub-NDARWN523GVF sub-NDARWP595TE6 sub-NDARWR678HLF sub-NDARXD502MC1 sub-NDARXF203DCD sub-NDARXH597ML1 sub-NDARXR637JER sub-NDARXU018RGY sub-NDARYA503XVQ sub-NDARYL124VM6 sub-NDARYL758JGG sub-NDARYR829KD8 sub-NDARZJ016GL0 sub-NDARZW930MF2"
SubjectsFolder="/gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/subjects-RU"

# -- CBIC
CASES="sub-NDARBG188RA5 sub-NDARBK638HLZ sub-NDARCF052AE0 sub-NDARCG159AAP sub-NDARCG808HDJ sub-NDARCR582GKJ sub-NDARDH086ZKK sub-NDARDV245WJG sub-NDAREE675XRY sub-NDARFG851ZNZ sub-NDARFM619GTV sub-NDARFM749LF3 sub-NDARGB000CW8 sub-NDARGM196JMM sub-NDARHC825ZFZ sub-NDARHD931FNA sub-NDARHU896TWV sub-NDARHW270BD0 sub-NDARHX963YU1 sub-NDARJC010YYF sub-NDARJF517HC8 sub-NDARJX258XF0 sub-NDARLF446MT5 sub-NDARLM196YRG sub-NDARLZ701LJ3 sub-NDARMA449YB6 sub-NDARMK825WAX sub-NDARMV319CAT sub-NDARMV605LGH sub-NDARNF873FCV sub-NDARNH147WGN sub-NDARPF937BDQ sub-NDARPL215MTH sub-NDARRC295CHW sub-NDARRU979UBW sub-NDARRW680PHD sub-NDARRY006EMB sub-NDARTG679NKQ sub-NDARUV041YCY sub-NDARVB151GXF sub-NDARVC195NLH sub-NDARVC711ZK0 sub-NDARWR247CE1 sub-NDARXB692PXC sub-NDARXE193CZ1 sub-NDARXR346UT5 sub-NDARXV294YRJ sub-NDARXY532ZTT sub-NDARXZ902NFM sub-NDARYA955CY1 sub-NDARYH697TPA sub-NDARYM277DEA sub-NDARYU120NDA sub-NDARZE963MEU sub-NDARZM903TNL"
SubjectsFolder="/gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/subjects-CBIC"

TimeStamp=`date +%Y-%m-%d_%H.%M.%10N`

tsnr_mov_qc_function() {
        BOLDSuffix="_Atlas"
        tSNRLog="tSNR.${TimeStamp}.log"
        MovScrubLog="MovScrub.${TimeStamp}.log"
        MovStatsLog="MovStats.${TimeStamp}.log"
        # -- tSNR
         if [[ ! -d ${SubjectsFolder}/QC/SNR ]]; then mkdir ${SubjectsFolder}/QC/SNR; fi
         if [ ! -z `ls ${SubjectsFolder}/${CASE}/hcp/${CASE}${SetHCPSuffix}/MNINonLinear/Results/${BOLD}/${BOLD}${BOLDSuffix}.dtseries.nii 2> /dev/null` ]; then
             echo ""
             echo "Found ${SubjectsFolder}/${CASE}/hcp/${CASE}${SetHCPSuffix}/MNINonLinear/Results/${BOLD}/${BOLD}${BOLDSuffix}.dtseries.nii"
             echo ""
             # Reduce dtseries
             wb_command -cifti-reduce ${SubjectsFolder}/${CASE}/hcp/${CASE}${SetHCPSuffix}/MNINonLinear/Results/${BOLD}/${BOLD}${BOLDSuffix}.dtseries.nii TSNR \
             ${SubjectsFolder}/${CASE}/hcp/${CASE}${SetHCPSuffix}/MNINonLinear/Results/${BOLD}/${BOLD}${BOLDSuffix}_TSNR.dscalar.nii -exclude-outliers 4 4 2> /dev/null
             # Fix NaNs in image
             wb_command -cifti-math 'a' ${SubjectsFolder}/${CASE}/hcp/${CASE}${SetHCPSuffix}/MNINonLinear/Results/${BOLD}/${BOLD}${BOLDSuffix}_TSNR.dscalar.nii -fixnan 0 \
             -var a ${SubjectsFolder}/${CASE}/hcp/${CASE}${SetHCPSuffix}/MNINonLinear/Results/${BOLD}/${BOLD}${BOLDSuffix}_TSNR.dscalar.nii
             # Compute SNR
             TSNR=`wb_command -cifti-stats ${SubjectsFolder}/${CASE}/hcp/${CASE}${SetHCPSuffix}/MNINonLinear/Results/${BOLD}/${BOLD}${BOLDSuffix}_TSNR.dscalar.nii -reduce MEAN 2> /dev/null`
             # Record values
             TSNRLog="${SubjectsFolder}/${CASE}/hcp/${CASE}${SetHCPSuffix}/MNINonLinear/Results/${BOLD}/${BOLD}${BOLDSuffix}_TSNR.dscalar.nii: ${TSNR}"
             # Echo to log
             echo $TSNRLog >> ${SubjectsFolder}/QC/SNR/${tSNRLog}
         else
             echo ""
             echo "Not found ${SubjectsFolder}/${CASE}/hcp/${CASE}${SetHCPSuffix}/MNINonLinear/Results/${BOLD}/${BOLD}${BOLDSuffix}.dtseries.nii"
             echo ""
             echo "${SubjectsFolder}/${CASE}/hcp/${CASE}${SetHCPSuffix}/MNINonLinear/Results/${BOLD}/${BOLD}${BOLDSuffix}.dtseries.nii: File missing" >> ${SubjectsFolder}/QC/SNR/${tSNRLog}
         fi
        # -- Scrubbing
        if [[ ! -d ${SubjectsFolder}/QC/movement ]]; then mkdir ${SubjectsFolder}/QC/movement; fi
        if [ ! -z `ls ${SubjectsFolder}/${CASE}/images/functional/movement/bold${BOLD}.scrub 2> /dev/null` ]; then
            echo ""
            echo "Found ${SubjectsFolder}/${CASE}/images/functional/movement/bold${BOLD}.scrub"
            echo ""
            # Get motion stats from scrubbing file
            MovScrub=`grep '%' ${SubjectsFolder}/${CASE}/images/functional/movement/bold${BOLD}.scrub`
            # Echo to log
            if [[ -z `cat ${SubjectsFolder}/QC/movement/${MovScrubLog} | grep 'Parameters used'` ]]; then
                ScrubParams=`more ${SubjectsFolder}/${CASE}/images/functional/movement/bold${BOLD}.scrub | grep '# '`
                echo "${ScrubParams}" >> ${SubjectsFolder}/QC/movement/${MovScrubLog}
                echo "-----------------------------------" >> ${SubjectsFolder}/QC/movement/${MovScrubLog}
                echo "${SubjectsFolder}/<CASE>/images/functional/movement/bold<Number>.scrub: frame      n          m          var        sd         dvars      dvarsm     dvarsme    fd" >> ${SubjectsFolder}/QC/movement/${MovScrubLog}
            fi
            echo "${SubjectsFolder}/${CASE}/images/functional/movement/bold${BOLD}.scrub: $MovScrub" >> ${SubjectsFolder}/QC/movement/${MovScrubLog}
        else
            echo ""
            echo "Not found ${SubjectsFolder}/${CASE}/images/functional/movement/bold${BOLD}.scrub"
            echo ""
            echo "${SubjectsFolder}/${CASE}/images/functional/movement/bold${BOLD}.scrub: File missing" >> ${SubjectsFolder}/QC/movement/${MovScrubLog}
        fi
        # -- Raw motion and DVARS
        if [[ ! -d ${SubjectsFolder}/QC/movement ]]; then mkdir ${SubjectsFolder}/QC/movement; fi
        if [ ! -z `ls ${SubjectsFolder}/${CASE}/images/functional/movement/bold${BOLD}.bstats 2> /dev/null` ]; then
            echo ""
            echo "Found ${SubjectsFolder}/${CASE}/images/functional/movement/bold${BOLD}.bstats"
            echo ""
            # Get motion stats from bstats file
            MovStats=`grep '#mean' ${SubjectsFolder}/${CASE}/images/functional/movement/bold${BOLD}.bstats`
            # Echo to log
            if [[ -z `cat ${SubjectsFolder}/QC/movement/${MovStatsLog} | grep 'dvarsme    fd'` ]]; then
                echo "${SubjectsFolder}/<CASE>/images/functional/movement/bold<Number>.bstats: frame      n          m          var        sd         dvars      dvarsm     dvarsme    fd" >> ${SubjectsFolder}/QC/movement/${MovStatsLog}
            fi
            echo "${SubjectsFolder}/${CASE}/images/functional/movement/bold${BOLD}.bstats: $MovStats" >> ${SubjectsFolder}/QC/movement/${MovStatsLog}
        else
            echo ""
            echo "Not found ${SubjectsFolder}/${CASE}/images/functional/movement/bold${BOLD}.bstats"
            echo ""
            echo "${SubjectsFolder}/${CASE}/images/functional/movement/bold${BOLD}.bstats: File missing" >> ${SubjectsFolder}/QC/movement/${MovStatsLog}
        fi
}


for CASE in ${CASES}; do for BOLD in ${BOLDS}; do tsnr_mov_qc_function; done; done



# --------------------------------------------------------------
# ------------------------- VISUALIZE NIFTI FILE ---------------
# --------------------------------------------------------------

# -- Visualize NIFTI file to check for missing slices
/gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/subjects-RU/sub-NDARCW963FP9/hcp/sub-NDARCW963FP9/BOLD_7_fncb
    cp -r /gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/subjects-RU/sub-NDARCW963FP9/hcp/sub-NDARCW963FP9/BOLD_7_fncb/slicesdir /gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/analysis/GroupFC/bold7_slicedir/NDARCW963FP9_slicesdir
                  /gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/analysis/GroupFC/bold7_slicedir


StudyFolder="/gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN"
#Site="RU"
#unset CASE
#CASES="NDARCA153NKE NDARCW963FP9 NDARKN509RP9 NDARUJ779NM0 NDARVT488RXJ NDARXD502MC1"

Site="CBIC"
unset CASE
CASES="NDARCF052AE0 NDARHU896TWV NDARLZ701LJ3 NDARRY006EMB NDARVC711ZK0 NDARXB692PXC NDARXR346UT5 NDARYA955CY1 NDARYM277DEA NDARZM903TNL"

for CASE in ${CASES}; do
    #slicesdir -S ${StudyFolder}/subjects-${Site}/sub-${CASE}/hcp/sub-${CASE}/BOLD_7_fncb/sub-${CASE}_fncb_BOLD_7.nii.gz
    cp -r ${StudyFolder}/subjects-${Site}/sub-${CASE}/hcp/sub-${CASE}/BOLD_7_fncb/slicesdir ${StudyFolder}/analysis/GroupFC/bold7_slicedir/${CASE}_slicesdir
    cp -r ${StudyFolder}/subjects-${Site}/sub-${CASE}/hcp/sub-${CASE}/BOLD_1_fncb/slicesdir ${StudyFolder}/analysis/GroupFC/bold1_slicedir/${CASE}_slicesdir; done




StudyFolder="/gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN"
cd  ${StudyFolder}/subjects-RU/sub-NDARGZ038DRL/hcp/sub-NDARGZ038DRL/BOLD_7_fncb
slicesdir -S sub-NDARGZ038DRL_fncb_BOLD_7.nii.gz
ls


cd  ${StudyFolder}/subjects-RU/sub-NDARGZ038DRL/hcp/sub-NDARGZ038DRL/BOLD_1_fncb
slicesdir -S sub-NDARGZ038DRL_fncb_BOLD_1.nii.gz
ls


# --------------------------------------------------------------
# ---------------- MOVE FINAL PCONNS TO A FOLDER ---------------
# --------------------------------------------------------------
CASES="NDARAE012DGA NDARAG340ERT NDARAV610EY3 NDARBE123PWH NDARBG188RA5 NDARBK082PDD NDARBK638HLZ NDARBU928LV0 NDARCA690EBC NDARCG159AAP NDARCG808HDJ NDARCL590LPD NDARCM135DVC NDARCM302VJ1 NDARCR582GKJ NDARCU118LMX NDARCW933FD5 NDARDC704GKW NDARDH086ZKK NDARDL511UND NDARDR067YMC NDARDV245WJG NDARDY150ZP9 NDAREC964CRA NDAREE675XRY NDAREK801BPB NDARFG851ZNZ NDARFM619GTV NDARFM749LF3 NDARFV780ABD NDARFW972KFQ NDARFY009MNL NDARGB000CW8 NDARGB441VVD NDARGE536BGD NDARGJ395FKP NDARGK041TPB NDARGL800LDW NDARGM196JMM NDARGX443CEU NDARHB764VZ2 NDARHC825ZFZ NDARHD931FNA NDARHR372GJ7 NDARHX963YU1 NDARJC010YYF NDARJE686DJL NDARJF517HC8 NDARJL303FKR NDARJP444DZM NDARJV268PNW NDARJV377HG4 NDARJX258XF0 NDARJZ679KXJ NDARKF909WM5 NDARKP815KPZ NDARKY667THK NDARLF446MT5 NDARLL720BGU NDARLM196YRG NDARLR030EW6 NDARLY483UNZ NDARMA449JDZ NDARMA449YB6 NDARMH249AWF NDARMM137PT6 NDARMT784NED NDARMU053YEU NDARMV319CAT NDARMV605LGH NDARMW178UDD NDARND348HB3 NDARNE758RD6 NDARNF873FCV NDARNH147WGN NDARNL134VF0 NDARNR734JZH NDARNT541VT2 NDARPC817XZ5 NDARPE056ACA NDARPF937BDQ NDARPL215MTH NDARPW577WJ7 NDARPW786GC4 NDARRC295CHW NDARRD326KB9 NDARRG199RU4 NDARRJ989YPA NDARRK213WCF NDARRK882CLT NDARRP818DWL NDARRU979UBW NDARRV480PU1 NDARRW680PHD NDARRW940BL6 NDARRY280KNW NDARTE785ZMJ NDARTG679NKQ NDARTH473LF8 NDARTK933KL9 NDARTU777GVV NDARTW889JN9 NDARTX659HAF NDARUC851WHU NDARUG323DM3 NDARUL456EER NDARUM791WPF NDARUP249AMD NDARUR987CDM NDARUT470BM4 NDARUV041YCY NDARUW816MP3 NDARVB151GXF NDARVC195NLH NDARWA622HHZ NDARWG798MJG NDARWH725TXP NDARWN523GVF NDARWP595TE6 NDARWR247CE1 NDARWR678HLF NDARXE193CZ1 NDARXF203DCD NDARXH597ML1 NDARXR637JER NDARXU018RGY NDARXV294YRJ NDARXY532ZTT NDARXZ902NFM NDARYA503XVQ NDARYH697TPA NDARYL124VM6 NDARYL758JGG NDARYR829KD8 NDARYU120NDA NDARZE963MEU NDARZJ016GL0 NDARZW930MF2"

for CASE in ${CASES}; do
    cp ./${CASE}_bold6_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.nii ./movie1_final_pconns; done


NDARZJ016GL0_bold7_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_r_Fz.pconn.nii


