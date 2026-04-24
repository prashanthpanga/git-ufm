SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

/* ==============================================================================
 *   Name:         ZB_JOB_SCHEDULE.SQL
 *   Autor:        M. Heck (Comet-Software-Beratung)
 *   Version   :   1.0.000
 *   Aufgabe:      1EGT 98166, UFM reporting
 *
 *   Parameter   : Keine
 *
 *   Ausgabewert : keine
 *
 *   Änderungsindex:
 *   Index  Datum       Name    Beschreibung
 *   #1     04.04.2012  MHe     Erstellt
 *                      MFR	Delivered with Rel. 13.1.200
 * ==============================================================================
 */

DECLARE
  l_message       varchar2(2000);
  --
  e_RC            EXCEPTION;
  --
BEGIN
  --
  -- 
  l_message    := NULL;
  --
  zb700k01.schedule_jobs;
  --
  COMMIT;
  --
EXCEPTION 
  WHEN e_RC THEN
    --
    DBMS_OUTPUT.PUT_LINE('ERROR :  ' || l_message );
    RAISE_APPLICATION_ERROR( -20001,'Message: ' || l_message );
    --
  WHEN OTHERS THEN
    --
    l_message := SQLERRM;
    DBMS_OUTPUT.PUT_LINE('ERROR : ' || l_message);
    RAISE_APPLICATION_ERROR( -20001,'Message: ' || l_message );
    --
END;
/