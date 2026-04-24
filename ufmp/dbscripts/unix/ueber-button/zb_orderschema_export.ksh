#!/usr/bin/ksh

#------------------------------------------------------------------------------
# Start create orderschema for exporgt
#
# Dateiname: zb_orderschema_export.ksh
#
# Usage    : zb_orderschema_export.ksh <Orderschema> <Valid From> <Valid To> <Is Deleted>
#
# ------------------------------------------------------------------------------
#
# Date         Author               Description                          Version
# -----------  -------------------  -----------------------------------  -------
# 03.07.2008   Hartmut Kalk         Erstellt                             1.0.000
L_VERSION="1.0.000"
#
#-------------------------------------------------------------------------------
#

# set -x

#
# Laden der allgemeinen Umgebung
#
L_DIRNAME=`dirname $0`

if   [ $L_DIRNAME = '.' ]
then
     L_DIRNAME=`pwd`
fi

# Call configuration script
. $L_DIRNAME/../.env

#
# Definition zu startendes SQL-Skript
#
L_SQL_SCRIPT=$ENV_SQL_DIR/zb_orderschema_export.sql

#
# Hilfsdateien
#
L_DB_FILE=$ENV_TMP_DIR/$ENV_SCRIPT_NAME.db.$$

#
# Uebergabe-Parameter
#
L_P_ORDERSCHEMA=""                                          # Orderschema
L_P_VALID_FROM=""                                           # Valid From
L_P_VALID_TO=""                                             # Valid To
L_P_IS_DELETED=""                                           # Is Deleted

L_P_ANZAHL                                                  # Parameter-Anzahl

#
# sonstige Variablen
#
L_RC_OK=0                                                   # exit Okay
L_RC_ERROR=255                                              # exit Fehler

L_DB_USER="ZB_"${ENV_DB_NAME}                               # DB-User für SQL-Login



# ------------------------------------------------------------------------------
# Funktion     : usage
# Parameter    : keine
# Ausgabe      : keine
# Beschreibung : Ausgabe der Verwendungshinweise
# ------------------------------------------------------------------------------
Usage ()
{
  cat <<EOF

-----------------------------------------------------------------------
 zb_orderschema_export.ksh  <Orderschema>
                            <Valid From>       Format YYYYMMDD
                            <Valid To>         Format YYYYMMDD
                            <Is Deleted>       TRUE or FALSE   optional
-----------------------------------------------------------------------

EOF
}



# ------------------------------------------------------------------------------
# Funktion     : CheckParameter
# Parameter    : keine
# Ausgabe      : keine
# Beschreibung : Die Funktion prueft die Uebergabe-Parameter
# ------------------------------------------------------------------------------
CheckParameter ()
{
# set -x

  # Anzahl Parameter
  if   [ $L_P_ANZAHL -le 3 ]
  then
       Usage
       exit $L_RC_ERROR
  fi
  
  # Orderschema muss angegeben sein
  if   [ "$L_P_ORDERSCHEMA" = "" ]
  then
       LogMsg "ORDERSCHEMA is duty !"
       exit $L_RC_ERROR
  fi
  
  # Valid_From muss angegeben sein
  if   [ "$L_P_VALID_FROM" = "" ]
  then
       LogMsg "VALID FROM is duty !"
       exit $L_RC_ERROR
  fi
  
  # Valid_To muss angegeben sein
  if   [ "$L_P_VALID_TO" = "" ]
  then
       LogMsg "VALID TO is duty !"
       exit $L_RC_ERROR
  fi
    
  # Datums-Abweichung
  if   [ "$L_P_IS_DELETED" = "" ]
  then
       L_P_IS_DELETED="FALSE"
  fi
  
  if   [ "$L_P_IS_DELETED" != "TRUE" ]
  then
       L_P_IS_DELETED="FALSE"
  fi
  
}


# ------------------------------------------------------------------------------
# Funktion     : StartSQL
# Parameter    : keine
# Ausgabe      : keine
# Beschreibung : Die Funktion startet eine SQL
# ------------------------------------------------------------------------------
StartSQL ()
{
# set -x

  #
  # Start der SQL
  #
sqlplus <<EOD >> $L_DB_FILE
        ${ENV_CONNECT_STRING}
        @$L_SQL_SCRIPT $L_P_ORDERSCHEMA $L_P_VALID_FROM $L_P_VALID_TO $L_P_IS_DELETED
EOD

#
# Return-Code von SQL*PLUS kontrollieren
#
  RET=$?

  if [ $RET -ne 0 ]
  then
        LogMsg "ERROR SQLPLUS. RC = $RET"
        cat $L_DB_FILE  >>  $ENV_LOG_FILE
        rm -f $L_DB_FILE
        exit $L_RC_ERROR
  fi
  
#
# Fehler Verarbeitung ??
#
  L_COUNT=`grep "ERROR" $L_DB_FILE | wc -l`
  
  if   [ $L_COUNT -ne 0 ]
  then
       LogMsg "ERROR in job !!!  Please inform PC2 !!!"
       cat   $L_DB_FILE  >> $ENV_LOG_FILE
       rm -f $L_DB_FILE
       exit $L_RC_ERROR
  fi
  
  rm -f $L_DB_FILE
}


# ******************************************************************************
#
#                      A B L A U F S T E U E R U N G
#
# ******************************************************************************

  LogMsg "Start Orderschema - Version : "$L_VERSION

#
# Einlesen der Parameter
#
  LogMsg "Get input parameter"
  
  L_P_ORDERSCHEMA=$1
  L_P_VALID_FROM=$2
  L_P_VALID_TO=$3
  L_P_IS_DELETED=$4
  
  L_P_ANZAHL=$#

#
# Pruefung der Parameter
#
  LogMsg "Check input parameter"
  
  CheckParameter

  LogMsg "Parameter ORDERSCHEMA : "$L_P_ORDERSCHEMA
  LogMsg "Parameter VALID FROM  : "$L_P_VALID_FROM
  LogMsg "Parameter VALID TO    : "$L_P_VALID_TO
  LogMsg "Parameter IS DELETED  : "$L_P_IS_DELETED

#
# lesen DB-User
#
  DBuser $L_DB_USER

#
# Start 
#
  LogMsg "Start create orderschema"
  StartSQL

#
# Ende
#
  LogMsg "Job successful stopped"

  exit $L_RC_OK
