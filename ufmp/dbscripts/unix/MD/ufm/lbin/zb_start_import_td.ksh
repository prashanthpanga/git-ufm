#!/usr/bin/ksh
#------------------------------------------------------------------------------------------
# File:    zb_start_import_td.sh
#------------------------------------------------------------------------------------------
# set -vxue
# Extract script's directory name
#
#------------------------------------------------------------------------------------------
# check right number of parameters
#------------------------------------------------------------------------------------------
if [ "$#" -ne 5 ]
   then echo "------------------------------------------------"
    	echo " Call without or with wrong number of parameter "
    	exit 1 
   else #  Read parameter $1 and translate to uppercase
    	export L_BATCHUSER=`echo $1 | tr "[a-z]" "[A-Z]"` 
fi

L_DIRNAME=`dirname $0`
if [ $L_DIRNAME = '.' ]; then
  L_DIRNAME=`pwd`
fi
# Call main environment script
#
. $L_DIRNAME/../.env
LogMsg "#---------------------------------------------------------------------------------"
LogMsg "# module: zb_start_import_td.sh                                                   "
LogMsg "# --------------------------------------------------------------------------------"
LogMsg "# function: Creating a standard distribution key by categories                    "
LogMsg "#                                                                                 "
LogMsg "# Usage: zb_start_import_td.ksh <Batch-User> <Daten-Kennung> <Sub-Kennung>        "
LogMsg "#         <Abweichung Tagesdatum> <Import-Instance>/n                             "
LogMsg "#                                                                                 "
LogMsg "# Aufgaben: Standardverteiler nach Kategorien erstellen                           "
LogMsg "#---------------------------------------------------------------------------------"
LogMsg "# Particular instructions of restart in case of aborts: (Please marked with [X]   "
LogMsg "# [ ] Can't be rerun, error check is necessary                                    "
LogMsg "# [X] Can be rerun any time                                                       "
LogMsg "# [ ] Can be rerun in case of DB-Error 'snapshot too old', but not in other cases "
LogMsg "# [ ] Can only be rerun after consulting SLS                                      "
LogMsg "# [ ] Can be rerun after rerunning script <SCRIPT NAME>                           "
LogMsg "#                                                                                 "
LogMsg "# [X] Abort is not critical, should be handeled in 1 days                         "
LogMsg "# [ ] Abort is critical, the support team should be called also at night          "
LogMsg "#---------------------------------------------------------------------------------"
LogMsg "# Return-Codes:  0 = successfully, otherwise = error (see error message)          "
LogMsg "#                                                                                 "
LogMsg "#---------------------------------------------------------------------------------"
LogMsg "# history                                                                         "
LogMsg "# --------------------------------------------------------------------------------"
LogMsg "#										  "
LogMsg "# Date         Author               Description                          Version  "
LogMsg "# -----------  -------------------  -----------------------------------  -------  "
LogMsg "# 08.10.2008   Christoph Telle      Erstellt                             1.0.000  "
LogMsg "#	25.03.2010   Michael Freyt        added a parameter for the                     "
LogMsg "#	                                  Importinstance																"
LogMsg "#-------------------------------------------------------------------------------  "

L_VERSION=9.1.410

#------------------------------------------------------------------------------------------
# Check for the existence of environment variables which are required for the script
#------------------------------------------------------------------------------------------
if [ -z $ENV_SQL_DIR ]; then
  LogMsg "Env variable ENV_SQL_DIR is not set"
  exit 1
fi
if [ -z $ENV_LOG_FILE ]; then
  LogMsg "Env variable ENV_LOG_FILE is not set"
  exit 1
fi
L_DB_FILE=$ENV_SQL_DIR/zb_start_import_td.sql

if [ ! -f "$L_DB_FILE" ]; then
  LogMsg "SQL File $L_DB_FILE does not exist in the sql folder"
  exit 2
fi

#------------------------------------------------------------------------------------------
# End of check for the existence of environment variables which are required for the script
#------------------------------------------------------------------------------------------
L_SCRIPT=`basename $0`        # Save scriptname with extension
L_PRGNAME=`basename $0 .sh`   # Save scriptname without extension

  L_P_DATEN_KENN=$2
  L_P_SUB_KENN=$3
  L_P_DATUM=$4
  # Import Instance is the c02_parameter containing the HIER_LFDs which the import shall work on.
  L_P_IMPORT_INSTANCE=$5
  
#
# Pruefung der Parameter
#
  LogMsg "Check input parameter"
  
#CheckParameter

LogMsg "Parameter DATA_CODE     : $L_P_DATEN_KENN"
LogMsg "Parameter SUB_DATA_CODE : $L_P_SUB_KENN"
LogMsg "Parameter DATE_DIFF     : $L_P_DATUM"
LogMsg "Parameter IMPORT_INSTANCE : $L_P_IMPORT_INSTANCE"

#------------------------------------------------------------------------------------------
# Read connectstring
#------------------------------------------------------------------------------------------
DBuser $L_BATCHUSER
#------------------------------------------------------------------------------------------
# Make sure, that the database is running
#------------------------------------------------------------------------------------------
tnsping $ENV_TNS_ALIAS
L_RET=$?
#
if [ "$L_RET" != "0" ]
 then
   LogMsg "----------------------------------------"
   LogMsg " Database $ENV_TNS_ALIAS is not running "
   LogMsg "----------------------------------------"
   L_ENDE='ABORT'
   L_RCTEXT=' RC:'
   
   exit $L_RET
fi
#
#------------------------------------------------------------------------------------------
sqlplus <<EOD >> $ENV_LOG_FILE
        ${ENV_CONNECT_STRING}
        @$L_DB_FILE $L_P_DATEN_KENN $L_P_SUB_KENN $L_P_DATUM $L_P_IMPORT_INSTANCE
EOD
L_RET=$?
LogMsg "Return Code: $L_RET"
#
L_ENDE='ENDED'                                                              
L_RCTEXT=' RC:'

LogMsg "Now add LOG_FILE:"
cat $ENV_LOG_FILE
LogMsg "End of LOG_FILE!"
exit $L_RET
