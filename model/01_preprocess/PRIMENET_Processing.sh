#!/bin/bash
#
#~ND~FORMAT~MARKDOWN~
#~ND~START~
#
# ## COPYRIGHT NOTICE
#
# Copyright (C) 2018 Sara Sanchez-Alonso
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
# hypergeo R.matlab stats traitr aod ggplot2 glm2 nlme gdata e1071 kernlab e1071 ISLR RColorBrewer caTools GGally kernlab ISLR ROCR abind precrec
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

FunctionsList="function_Debug SLURMRun PRIMENET_Permute function_GenerateVis"

show_usage() {
echo ""
echo "Usage: PRIMENET.sh [mandatory inputs]"
echo ""
echo "  --path=<path>                    Path to study data folder (required)"
echo "                                   Used with --subject input to create full path to root"
echo "                                   directory for all outputs generated as path/subject"
echo "  --overwrite=<yes/no>             Overwrite prior run (yes/no). Default is [no]."
echo "                                   Used with --path input to create full path to root"
echo "                                   directory for all outputs generated as path/subject"
echo "  --function=<function_to_run>     Which step to run"
echo "                                   List of functions: "
echo "                                   $FunctionsList"
echo "  --iterations=<number>            Define number of outer loop iterations [1000]"
echo "  --slurmrun=<yes/no>              Whether to run via SLURM (yes/no)"
echo "                                   Default [no]"
echo "  --slurmscript=<path_to_script>   Define script to run via SLURM"
echo "                                   Default []"
echo ""
echo "Example: ./ProcessingPRIMENET.sh --path='path_to_study' --subjects='subject_id' --function='function_name' "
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
OutputFolder="${StudyFolder}/Results"
Overwrite=`opts_GetOpt "--overwrite" $@`
Iterations=`opts_GetOpt "--iterations" $@`
FunctionsToRun=`opts_GetOpt "--function" "$@" | sed 's/,/ /g;s/|/ /g'`; FunctionToRun=`echo "$FunctionToRun" | sed 's/,/ /g;s/|/ /g'`
SLURMRun=`opts_GetOpt "--slurmrun" $@`
SLURMScript=`opts_GetOpt "--slurmscript" $@`
logdir="${StudyFolder}/logs"
mkdir ${logdir} &> /dev/null
if [ -z "${Iterations}" ]; then Iterations="1000"; reho " -- Note: --iterations not defined. Setting default: $Iterations"; fi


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
OutputLog="${logdir}/log_${FunctionToRun}_${TimeStamp}.log"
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
geho "   Overwrite: ${Overwrite}"
geho "   Study folder: ${StudyFolder}"
geho "   OutputFolder folder: ${OutputFolder}"
geho "   Iterations for outer loop: ${Iterations}"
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
export StudyFolder; export FunctionToRun
captureLog
echo "" 2>&1 | tee -a ${OutputLog}
cyaneho " ===> ~~~ RUNNING: $FunctionToRun ..." 2>&1 | tee -a ${OutputLog}
echo "" 2>&1 | tee -a ${OutputLog}
chmod 770 ${SLURMScript}
unset fbname
fbname=$(basename ${SLURMScript} .sh)
export StudyFolder
export Overwrite
export FunctionToRun
export Iterations
export fbname
echo " -- Running ${SLURMScript}..." 2>&1 | tee -a ${OutputLog}
echo "" 2>&1 | tee -a ${OutputLog}
sbatch ${SLURMScript} --output=slurm-${fbname}-${TimeStamp}.${FunctionToRun}.${Iterations}.out 2>&1 | tee -a ${OutputLog}
echo "" 2>&1 | tee -a ${OutputLog}
cyaneho " ===> ~~~ FINISHED: $FunctionToRun ..." 2>&1 | tee -a ${OutputLog}
echo "" 2>&1 | tee -a ${OutputLog}
}



# ------------------------------------------------------------------------------
#  Function: <NAME_OF_FUNCTION>
# ------------------------------------------------------------------------------

function_Debug() {
    echo ""
    geho " -- Hello world! " 2>&1 | tee -a ${OutputLog}
    echo ""
}

# ------------------------------------------------------------------------------
#  Function: Generate structure, define variables and run PRIMENET Permutations
# ------------------------------------------------------------------------------

PRIMENET_Permute() {
 captureLog
 
 echo "$OutputLog"
 echo "" 2>&1 | tee -a ${OutputLog}
 cyaneho " ===> ~~~ RUNNING: $FunctionName ..." 2>&1 | tee -a ${OutputLog}
 echo "" 2>&1 | tee -a ${OutputLog}
 
 # -- Set iterations
 unset Iteration; Iteration=1
 while [[ ${Iteration} -le ${Iterations} ]]; do
     # -- Go to study folder and perform checks
     cd ${StudyFolder}
     unset IterFolderTimeStamp
     IterFolderTimeStamp=`date +%Y-%m-%d_%H.%M.%10N`
     IterFolder="${StudyFolder}/Results/Results_Iteration_${Iteration}_${IterFolderTimeStamp}"
     if [[ ! -d ${OutputFolder} ]]; then mkdir -p ${OutputFolder}; fi
     if [[ ! -d ${IterFolder} ]]; then mkdir -p ${IterFolder}; fi
     # -- Specify command
     RunCommand="Rscript ${PRIMENET_REPO}/PRIMENET.Permutations_baseCode.R ${IterFolder}"
     # -- Print command on the screen
     echo "${RunCommand}" 2>&1 | tee -a ${OutputLog}
     echo "" 2>&1 | tee -a ${OutputLog}
     # -- Execute command
     eval "${RunCommand}" 2>&1 | tee -a ${OutputLog}
     echo "" 2>&1 | tee -a ${OutputLog}
     cyaneho " ===> ~~~ FINISHED: $FunctionName ..." 2>&1 | tee -a ${OutputLog}
     echo "" 2>&1 | tee -a ${OutputLog}
     let Iteration=Iteration+1
 done
 
}

# PRIMENET_Permute() {
#  captureLog
#  
#  echo "" 2>&1 | tee -a ${OutputLog}
#  cyaneho " ===> ~~~ RUNNING: $FunctionName ..." 2>&1 | tee -a ${OutputLog}
#  echo "" 2>&1 | tee -a ${OutputLog}
#  
#  # -- Set iterations
#  unset Iteration; Iteration=1
#      # -- Go to study folder and perform checks
#      cd ${StudyFolder}
#      unset IterFolderTimeStamp
#      IterFolderTimeStamp=`date +%Y-%m-%d_%H.%M.%10N`
#      IterFolder="${StudyFolder}/Results/Results_Iteration_${Iteration}_${IterFolderTimeStamp}"
#      if [[ ! -d ${OutputFolder} ]]; then mkdir -p ${OutputFolder}; fi
#      if [[ ! -d ${IterFolder} ]]; then mkdir -p ${IterFolder}; fi
#      # -- Specify command
#      RunCommand="Rscript ${PRIMENET_REPO}/PRIMENET_Permutations.R ${IterFolder}"
#      # -- Print command on the screen
#      echo "${RunCommand}" 2>&1 | tee -a ${OutputLog}
#      echo "" 2>&1 | tee -a ${OutputLog}
#      # -- Execute command
#      eval "${RunCommand}" 2>&1 | tee -a ${OutputLog}
#      echo "" 2>&1 | tee -a ${OutputLog}
#      cyaneho " ===> ~~~ FINISHED: $FunctionName ..." 2>&1 | tee -a ${OutputLog}
#      echo "" 2>&1 | tee -a ${OutputLog}
# }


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

if [[ ${SLURMRun} == 'yes' ]]; then
   SLURMRun
   exit 0
else
   for FunctionToRun in ${FunctionsToRun}; do
       echo ""
       echo "===> Starting up: $FunctionToRun"
       echo ""
       
       $FunctionToRun
       
       echo ""
       echo "===> Finished with: $FunctionToRun"
       echo ""
   done
fi

# -- END of PRIMENET.sh
