#!/usr/bin/ksh

#------------------------------------------------------------------------------
# Start create preorder for export
#
# Dateiname: zb_preorder_export.ksh
#
# Usage    : zb_preordera_export.ksh <PreOrder>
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
L_SQL_SCRIPT=$ENV_SQL_DIR/zb_preorder_export.sql

#
# Hilfsdateien
#
L_DB_FILE=$ENV_TMP_DIR/$ENV_SCRIPT_NAME.db.$$

#
# Uebergabe-Parameter
#
L_P_PREORDER=""                                             # Orderschema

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

--------------------------------------------------------------
 zb_preorder_export.ksh  <PreOrder>
--------------------------------------------------------------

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
  if   [ $L_P_ANZAHL -eq 0 ]
  then
       Usage
       exit $L_RC_ERROR
  fi
  
  # PreOrder muss angegeben sein
  if   [ "$L_P_PREORDER" = "" ]
  then
       LogMsg "PREORDER is duty !"
       exit $L_RC_ERROR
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
        @$L_SQL_SCRIPT $L_P_PREORDER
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

  LogMsg "Start PreOrder - Version : "$L_VERSION

#
# Einlesen der Parameter
#
  LogMsg "Get input parameter"
  
  L_P_PREORDER=$1
  
  L_P_ANZAHL=$#

#
# Pruefung der Parameter
#
  LogMsg "Check input parameter"
  
  CheckParameter

  LogMsg "Parameter PREORDER : "$L_P_PREORDER

#
# lesen DB-User
#
  DBuser $L_DB_USER

#
# Start 
#
  LogMsg "Start create preorder"
  StartSQL

#
# Ende
#
  LogMsg "Job successful stopped"

  exit $L_RC_OK
