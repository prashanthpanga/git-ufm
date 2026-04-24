#!/usr/bin/sh


# Extract script's directory name
L_DIRNAME=`dirname $0`
if [ $L_DIRNAME = '.' ]; then
  L_DIRNAME=`pwd`
fi


# Call configuration script
. $L_DIRNAME/../.env


LogMsg "# --------------------------------------------------------------------------------"
LogMsg "# module: zb_reorg.sh"
LogMsg "# --------------------------------------------------------------------------------"
LogMsg "# function: reorganisation of zb_xxx tables"
LogMsg "#"
LogMsg "# --------------------------------------------------------------------------------"
LogMsg "# Particular instructions of restart in case of aborts: (Please marked with [X])"
LogMsg "#"
LogMsg "# [X] Can't be rerun, error check is necessary"
LogMsg "# [ ] Can be rerun any time"
LogMsg "# [ ] Can be rerun in case of DB-Error - snapshot too old - , but not in other cases"
LogMsg "# [ ] Can only be rerun after consulting SLS"
LogMsg "# [ ] Can be rerun after rerunning script SCRIPTNAME"
LogMsg "#"
LogMsg "# [ ] Abort is not critical, should be handeled at the next workday"
LogMsg "# [X] Abort is critical, the support team should be called also at night"
LogMsg "#  comment in case of abort:"
LogMsg "#"
LogMsg "# --------------------------------------------------------------------------------"
LogMsg "# parameter (description)"
LogMsg "#"
LogMsg "# 1"
LogMsg "#   Connect alias: DB-user with sys-privileges (example: SYS)"
LogMsg "#   Input   : $1"
LogMsg "#"
LogMsg "# 2"
LogMsg "#   Owner of the zb DB-objects (example: NWE)"
LogMsg "#   Input   : $2"
LogMsg "#"
LogMsg "# 3"
LogMsg "#   Version of ORACLE database (example: 8i or 9i)"
LogMsg "#   Input   : $3"
LogMsg "#"
LogMsg "# --------------------------------------------------------------------------------"
LogMsg "# return value: NUMBER"
LogMsg "#   0: successful"
LogMsg "#   7: Wrong number of input parameters"
LogMsg "#   8: tnsping error >> Database is not running"
LogMsg "#   9: Error from SQL*PLUS session"
LogMsg "#"
LogMsg "# --------------------------------------------------------------------------------"
LogMsg "# history"
LogMsg "# --------------------------------------------------------------------------------"
LogMsg "# date     version author     short name  description"
LogMsg "# -------- ------- ---------- ----------- ----------------------------------------"
LogMsg "# DD.MM.YY 1_0_001 <<name>>   e.g. demand Initial creation"
LogMsg "# --------------------------------------------------------------------------------"
LogMsg "# 15.03.10 1_0_000 Debus                  Initial version"
LogMsg "# 23.03.10 1_0_001 M.Freyt                removed parameter for scratch tablespace"
LogMsg "# 21.06.12 1_0_002 M.Freyt                changed the stdlist comment" 
LogMsg "# --------------------------------------------------------------------------------"


if [ $# -ne 3 ]
then
  LogMsg "----------------------------------------------------------------"
  LogMsg "Call without or with wrong number of parameter"
  exit 7
else
  LogMsg "----------------------------------------------------------------"
  export    L_SYSUSER=`echo $1|tr "[a-z]" "[A-Z]"` # Change parameter $1 to uppercase
  export    L_XPOWNER=`echo $2|tr "[a-z]" "[A-Z]"` # Change parameter $2 to uppercase
  export     L_SYSDBA=`echo $3|tr "[A-Z]" "[a-z]"` # Change parameter $3 to lowercase
fi


# Define daemon name and some internal variables
L_PRGNAME=$0
if [ $L_SYSDBA = "8i" ]; then
  L_SYSDBA=""
else
  L_SYSDBA="as sysdba"
fi


# Read connect parameter
DBuser $L_SYSUSER


# Set homedir
cd $ENV_HOME_DIR


# Drop last spool and log files
rm -f $ENV_LOG_DIR/zb_REORG_*.log
rm -f $ENV_TMP_DIR/zb_REORG_*.sql


# Make sure the database is running
tnsping $ENV_DB_NAME
L_RET=$?
if [ $L_RET != "0" ] ; then
  LogMsg "Database $ENV_DB_NAME is not running"
  exit 8
fi


LogMsg "----------------------------------------------------------------"
LogMsg "Start $L_PRGNAME"
LogMsg "----------------------------------------------------------------"
sqlplus -s <<EOP
  ${ENV_CONNECT_STRING}
  @$ENV_SQL_DIR/zb_reorg.sql $L_XPOWNER
EOP


# Check return code from SQL*PLUS
L_RET=$?
LogMsg "----------------------------------------------------------------"
LogMsg "Check return code"
LogMsg "----------------------------------------------------------------"
if [ $L_RET -eq 0 ] ; then
  LogMsg "Program ended normal"
else
  LogMsg "Program ended with error = $L_RET"
  exit 9
fi


LogMsg "----------------------------------------------------------------"
LogMsg "End"
LogMsg "----------------------------------------------------------------"
exit $L_RET
