#!/bin/bash
#
#~ND~FORMAT~MARKDOWN~
#~ND~START~
#
# ## COPYRIGHT NOTICE
#
# Copyright (C) 2018 Sara Sanchez Alonso
#
# ## PRODUCT
#
# * Wrapper for launching PRIMENET
#
# ## LICENSE
#
# # --> for license terms see: 
#       https://bitbucket.org/sanchezalonsosara/primenet/src/master/LICENCE.md
#
# ## Description:
#
# * This is a wrapper script for PRIMENET
#
# ### Installed Software (Prerequisites)
#
# * R v.3.5.1 with the following packages:
#
#   hypergeo R.matlab stats traitr aod ggplot2 glm2 nlme gdata e1071 kernlab e1071 ISLR RColorBrewer caTools GGally kernlab ISLR ROCR abind precrec
#
#~ND~END~
# 
#
# ------------------------------------------------------------------------------
#  Code starts here
# ------------------------------------------------------------------------------

# -- Define script name
scriptName=$(basename ${0})

redeho="echo -e \e[31mRed"
redeho='echo -e "Default \e[32mGreen"'
redeho='echo -e "Default \e[33mYellow"'
redeho='echo -e "Default \e[34mBlue"'
redeho='echo -e "Default \e[35mMagenta"'
redeho='echo -e "Default \e[36mCyan"'
redeho='echo -e "Default \e[37mLight gray"'
redeho='echo -e "Default \e[90mDark gray"'
redeho='echo -e "Default \e[91mLight red"'
redeho='echo -e "Default \e[92mLight green"'
redeho='echo -e "Default \e[93mLight yellow"'
redeho='echo -e "Default \e[94mLight blue"'
redeho='echo -e "Default \e[95mLight magenta"'
redeho='echo -e "Default \e[96mLight cyan"'
redeho='echo -e "Default \e[97mWhite"'

BLACK_F="\033[30m"; BLACK_B="\033[40m"
RED_F="\033[31m"; RED_B="\033[41m"
GREEN_F="\033[32m"; GREEN_B="\033[42m"
YELLOW_F="\033[33m"; YELLOW_B="\033[43m"
BLUE_F="\033[34m"; BLUE_B="\033[44m"
MAGENTA_F="\033[35m"; MAGENTA_B="\033[45m"
CYAN_F="\033[36m"; CYAN_B="\033[46m"
WHITE_F="\033[37m"; WHITE_B="\033[47m"

reho() {
    echo -e "$RED_F$1 \033[0m"
}

geho() {
    echo -e "$GREEN_F$1 \033[0m"
}

yeho() {
    echo -e "$YELLOW_F$1 \033[0m"
}

beho() {
    echo -e "$BLUE_F$1 \033[0m"
}

mageho() {
    echo -e "$MAGENTA_F$1 \033[0m"
}

 cyaneho() {
    echo -e "$CYAN_F$1 \033[0m"
}

weho() {
    echo -e "$WHITE_F$1 \033[0m"
}

#
# Description:
# 
#   parses the input command line for a specified command line option
#
# Input:
# 
#   The first parameter is the command line option to look for.
#   The remaining parameters are the full list of command line arguments
#
opts_GetOpt() {
sopt="$1"
shift 1
for fn in "$@" ; do
    if [ `echo $fn | grep -- "^${sopt}=" | wc -w` -gt 0 ]; then
        echo $fn | sed "s/^${sopt}=//"
        return 0
    fi
done
}


# ------------------------------------------------------------------------------
#  Usage Description Function
# ------------------------------------------------------------------------------

FunctionsList="function_Debug"

show_usage() {
echo ""
echo "Usage: PRIMENET.sh [mandatory inputs]"
echo ""
echo "  --path=<path>                    Path to study data folder (required)"
echo "                                   Used with --subject input to create full path to root"
echo "                                   directory for all outputs generated as path/subject"
echo "  --subjects=<subject>             Subject IDs (required)"
echo "  --overwrite=<yes/no>             Overwrite prior run (yes/no). Default is [no]."
echo "                                   Used with --path input to create full path to root"
echo "                                   directory for all outputs generated as path/subject"
echo "  --site=<study_site>              Which site to work on"
echo "  --bolds=<bold#s>                 Enter bold numbers"
echo "  --function=<function_to_run>     Which step to run"
echo "                                   List of functions: "
echo "                                   $FunctionsList"
echo "  --slurmrun=<yes/no>              Whether to run via SLURM (yes/no)"
echo "                                   Default [no]"
echo "  --slurmscript=<path_to_script>   Define script to run via SLURM"
echo "                                   Default []"
echo ""
echo "  PreFreeSurfer (hcp1) arguments"
echo ""
echo "                         "
echo " --seechospacing=<seconds>         Effective Echo Spacing of Spin Echo Field Map,"
echo "                                   (in seconds) or "NONE" if not used"
echo " --seunwarpdir={x, y, NONE}        Phase encoding direction of the spin echo "
echo "                                   field map. (Only applies when using a spin echo"
echo "                                   field map.)"
echo " --t1samplespacing=<seconds>       T1 image sample spacing, "NONE" if not used"
echo " --t2samplespacing=<seconds>       T2 image sample spacing, "NONE" if not used"
echo " --unwarpdir={x, y, z}             Readout direction of the T1w and T2w images"
echo "                                   (Used with either a gradient echo field map "
echo "                                    or a spin echo field map)"
echo ""
echo ""
echo "Example: ./PRIMENET.sh --path='path_to_study' --subjects='subject_id' --function='function_name' "
exit 0
}

if [[ -z $1 ]] || [[ $1 == "--help" ]] || [[ $1 == "help" ]] || [[ $1 == "-help" ]] || [[ $1 == "--usage" ]]; then
    show_usage
fi

# ------------------------------------------------------------------------------
#  Parse Command Line Options
# ------------------------------------------------------------------------------

# -- Get options
StudyFolder=`opts_GetOpt "--path" $@`
if [ -z "${StudyFolder}" ]; then reho " -- Note: --path not defined. Setting default: $DefaultStudyFolder"; StudyFolder="$DefaultStudyFolder"; fi
CASES=`opts_GetOpt "--subjects" "$@" | sed 's/,/ /g;s/|/ /g'`; CASES=`echo "$CASES" | sed 's/,/ /g;s/|/ /g'`
if [ -z "${CASES}" ]; then reho " -- ERROR: --subjects not defined."; ex--it 1; fi
DataDrop="${StudyFolder}/DataDrop"
Overwrite=`opts_GetOpt "--overwrite" $@`
BOLDS=`opts_GetOpt "--bolds" "$@" | sed 's/,/ /g;s/|/ /g'`; BOLDS=`echo "$BOLDS" | sed 's/,/ /g;s/|/ /g'`
T1wInputImages=`opts_GetOpt "--t1" $@`
T2wInputImages=`opts_GetOpt "--t2" $@`
FunctionsToRun=`opts_GetOpt "--function" "$@" | sed 's/,/ /g;s/|/ /g'`; FunctionToRun=`echo "$FunctionToRun" | sed 's/,/ /g;s/|/ /g'`
SLURMRun=`opts_GetOpt "--slurmrun" $@`
SLURMScript=`opts_GetOpt "--slurmscript" $@`
DICOMPATH=`opts_GetOpt "--dicompath" $@`
logdir="${StudyFolder}/logs"
mkdir ${logdir} &> /dev/null

# -- Set scheduler checks
if [ -z "${SLURMRun}" ] || [ "${SLURMRun}" == "no" ]; then 
    echo ""; reho " -- Note: SLURM not used."; echo ""
fi
if [ "${SLURMRun}" == "yes" ]; then 
    if [ -z "${SLURMScript}" ]; then 
         echo ""; echo " -- Note: SLURM script not defined. Exiting..."; echo ""
         exit 1
    else
         echo ""; geho " -- Note: Using SLURM with the following script: ${SLURMScript}"; echo ""
    fi
fi

# -- Set logging function
captureLog() {
unset TimeStamp
TimeStamp=`date +%Y-%m-%d_%H.%M.%10N`
OutputLog="${logdir}/log_${FunctionToRun}_${CASE}_${TimeStamp}.log"
dataOrganizeLog="${logdir}/log_${FunctionToRun}_AllCases_${TimeStamp}.log"
VolumeLog="${logdir}/log_${FunctionToRun}_AllCases_${TimeStamp}.log"
SurfaceLog="${logdir}/log_${FunctionToRun}_AllCases_${TimeStamp}.log"
IcafixLog="${logdir}/log_${FunctionToRun}_AllCases_${TimeStamp}.log"
RestingStateStatsLog="${logdir}/log_${FunctionToRun}_AllCases_${TimeStamp}.log"
}

if [ -z ${Overwrite} ]; then 
   Overwrite="no"
fi

# -- Report options
echo ""
geho "-- ${scriptName}: Specified Command-Line Options - Start --"
geho ""
geho "   Function to run: ${FunctionToRun}"
geho "   Use SLURM batch run: ${SLURMRun}"
geho "   SLURM script to run: ${SLURMScript}"
geho "   Subjects: ${CASES}"
geho "   Overwrite: ${Overwrite}"
geho "   Study folder: ${StudyFolder}"
geho "   Subjects folder: ${SubjectsFolder}"
geho "   DataDrop folder: ${DataDrop}"
geho "   Site: ${Site}"
if [[ ! -z ${BOLDS} ]]; then
    geho "   BOLDS: ${BOLDS}"
fi
geho
geho "-- ${scriptName}: Specified Command-Line Options - End --"


# =-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
# =-=-=-=-=-=-=-=-=-=-=-=-=-=- MAIN CODE START =-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
# =-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-


geho ""
geho "------------------------- Start of PRIMENET Workflow --------------------------------"
geho ""


# ------------------------------------------------------------------------------
#  Execute scheduler SLURM job
# ------------------------------------------------------------------------------

SLURMRun() {
export StudyFolder
captureLog
echo "" 2>&1 | tee -a ${OutputLog}
cyaneho " ===> ~~~ RUNNING: $FunctionName ..." 2>&1 | tee -a ${OutputLog}
echo "" 2>&1 | tee -a ${OutputLog}
chmod 770 ${SLURMScript}
fbname=$(basename ${SLURMScript} .sh)
for CASE in ${CASES}; do
   export Study
   export CASE
   export Overwrite
   export Site
   echo " -- Running ${SLURMScript} on ${CASE}" 2>&1 | tee -a ${OutputLog}
   echo "" 2>&1 | tee -a ${OutputLog}
   sbatch ${SLURMScript} --output=slurm-${fbname}-${TimeStamp}.${CASE}.out 2>&1 | tee -a ${OutputLog}
done
echo "" 2>&1 | tee -a ${OutputLog}
cyaneho " ===> ~~~ FINISHED: $FunctionName ..." 2>&1 | tee -a ${OutputLog}
echo "" 2>&1 | tee -a ${OutputLog}
}

# ------------------------------------------------------------------------------
#  Function: <NAME_OF_FUNCTION>
# ------------------------------------------------------------------------------

function_Debug() {
    echo ""
    geho " -- Hello world! "
    echo ""
}

# ------------------------------------------------------------------------------
#  Function: Generate structure, define variables and run PRIMENET Permutations
# ------------------------------------------------------------------------------

function_PRIMENETPermute() {
    echo ""
    geho " -- Hello world! "
    echo ""
}

# ------------------------------------------------------------------------------
#  Function: Generate output figures and files for visualization
# ------------------------------------------------------------------------------

function_GenerateVis() {
    echo ""
    geho " -- Hello world! "
    echo ""
}

# =-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
# =-=-=-=-=-=-=-=-=-=-=-=-=-=- MAIN CODE END =-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
# =-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-


# ------------------------------------------------------------------------------
#  Run function
# ------------------------------------------------------------------------------

for FunctionToRun in ${FunctionsToRun}; do
    echo ""
    echo "===> Starting up: $FunctionToRun"
    echo ""
    
    $FunctionToRun
    
    echo ""
    echo "===> Finished with: $FunctionToRun"
    echo ""
done

# -- END of PRIMENET.sh

# ------------------------------------------------------------------------------
# ------------------------------------------------------------------------------
# -------------------------  WORKING CODE BELOW  -------------------------------
# ------------------------------------------------------------------------------
# ------------------------------------------------------------------------------



export R_LIBS=$HOME/project/r_libs/
mkdir $R_LIBS
module load Apps/R/3.5.1-generic  

# cd to folder with script
R --slave -f myscript.R


#!/bin/bash
#SBATCH -J my_r_program


WorkDir="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/CVresults___N125_80perc_all_CV-0.001-LOOCV-157"
CIFTITemplate="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/bold1_Atlas_g7_hpss_res-mVWMWB_lpss_CAB-NP_cov.pconn.nii"
CIFTIOutDir="/Users/ss2569/Desktop/Research/Manuscripts/InPrep/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/CVresults___N125_80perc_all_CV-0.001-LOOCV-157"
MATS="CVresults_pmat_term1___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term1___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term2___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term2___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term3___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term3___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term4___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term4___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term5___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term5___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term6___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term6___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term7___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term7___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term8___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term8___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term9___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term9___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term10___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term10___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term11___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term11___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term12___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term12___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term13___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term13___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term14___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term14___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term15___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term15___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term16___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term16___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term17___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term17___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term18___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term18___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term19___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term19___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term20___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term20___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term21___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term21___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term22___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term22___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term23___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term23___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term24___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term24___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term25___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term25___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term26___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term26___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term27___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term27___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term28___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term28___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term29___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term29___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term30___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term30___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term31___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term31___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_pmat_term32___N125_80perc_all_CV-0.001-LOOCV-157.csv CVresults_fmat_term32___N125_80perc_all_CV-0.001-LOOCV-157.csv"

csv-to-pconn() {
    cat ${MAT} | tr  "," "\t"  > ${MAT}.txt;
    wb_command -cifti-convert -from-text ${WorkDir}/${MAT}.txt ${CIFTITemplate} ${CIFTIOutDir}/${MAT}.pconn.nii; 
}

for MAT in ${MATS}; do csv-to-pconn; done

#!/bin/bash
#SBATCH --partition=day
#SBATCH --job-name=hcp1_HBN
#SBATCH --ntasks=1 --nodes=1
#SBATCH --mem-per-cpu=8000
#SBATCH --time=4:00:00
#SBATCH --mail-type=ALL
#SBATCH --mail-user=sara.sanchez.alonso@yale.edu

${HBNCode}/ProcessingHBN.sh \
--path="${StudyFolder}" \
--subjects="${CASE}" \
--function="hcp1" \
--site="${Site}" \



StudyFolder="/gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/analysis/PRIMENET"; cd ${StudyFolder} \
--slurmscript="${HBNCode}/slurmBatch_PRIMENET_Permutation.sh" \


# -------------------------
#!/bin/bash
#SBATCH --partition=day
#SBATCH --job-name=hcp1_HBN
#SBATCH --ntasks=1 --nodes=1
#SBATCH --mem-per-cpu=8000
#SBATCH --time=4:00:00
#SBATCH --mail-type=ALL
#SBATCH --mail-user=sara.sanchez.alonso@yale.edu
#SBATCH -J my_r_program

# Set working directory
StudyFolder="/gpfs/loomis/home.grace/fas/aslin/ss2569/project/Studies/HBN/analysis/PRIMENET"; cd ${StudyFolder} \

# Run R script 
module load Apps/R/3.5.1-generic
R --slave -f myscript.R

