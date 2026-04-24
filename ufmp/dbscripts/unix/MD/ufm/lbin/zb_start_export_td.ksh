#!/usr/bin/ksh

#------------------------------------------------------------------------------
# Start des Imports der Statistikkorrekturen
#
# Dateiname: zb_start_export_td.ksh
#
# Usage    : zb_start_export_td.ksh <Daten-Kennung> <Sub-Kennung> <Abweichung Tagesdatum 0/n> 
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
L_SQL_SCRIPT=$ENV_SQL_DIR/zb_start_export_td.sql

#
# Hilfsdateien
#
L_DB_FILE=$ENV_TMP_DIR/$ENV_SCRIPT_NAME.db.$$

#
# Uebergabe-Parameter
#
L_P_DATEN_KENN=""                                           # Daten-Kennung
L_P_SUB_KENN=""                                             # Sub-Kennung
L_P_DATUM=""                                                # Datumsabweichung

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

-----------------------------------------------------------------
 zb_start_export_td.ksh  <Data Code> 
                         <Data Sub Code >
                         <Date Difference>  0  = today
                                            1  = yesterday
                                            ...
-----------------------------------------------------------------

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
  if   [ $L_P_ANZAHL -le 2 ]
  then
       Usage
       exit $L_RC_ERROR
  fi
  
  # Daten-Kennung muss angegeben sein
  if   [ "$L_P_DATEN_KENN" = "" ]
  then
       LogMsg "A data code is duty !"
       exit $L_RC_ERROR
  fi
  
  # Sub-Kennung muss angegeben sein
  if   [ "$L_P_SUB_KENN" = "" ]
  then
       LogMsg "A sub data code is duty !"
       exit $L_RC_ERROR
  fi
    
  # Datums-Abweichung
  if   [ "$L_P_DATUM" = "" ]
  then
       L_P_DATUM=0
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
        @$L_SQL_SCRIPT $L_P_DATEN_KENN $L_P_SUB_KENN $L_P_DATUM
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

  LogMsg "Start Export - Version : "$L_VERSION

#
# Einlesen der Parameter
#
  LogMsg "Get input parameter"

  L_P_DATEN_KENN=$1
  L_P_SUB_KENN=$2
  L_P_DATUM=$3
  
  L_P_ANZAHL=$#

#
# Pruefung der Parameter
#
  LogMsg "Check input parameter"
  
  CheckParameter

  LogMsg "Parameter DATA_CODE     : "$L_P_DATEN_KENN
  LogMsg "Parameter SUB_DATA_CODE : "$L_P_SUB_KENN
  LogMsg "Parameter DATE_DIFF     : "$L_P_DATUM

#
# lesen DB-User
#
  DBuser $L_DB_USER

#
# Start 
#
  LogMsg "Start export"
  StartSQL

#
# Ende
#
  LogMsg "Job successful stopped"

  exit $L_RC_OK
