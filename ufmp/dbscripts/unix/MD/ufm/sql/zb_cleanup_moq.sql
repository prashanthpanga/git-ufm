SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

/* ==============================================================================
 *   Name:         ZB_CLEANUP_MOQ.SQL
 *   Autor:        M. Heck (Comet-Software-Beratung)
 *   Version   :   1.0.000
 *   Aufgabe:      1EGT 104814, automatic termination of quantities unequal to MOQ
 *
 *   Parameter   : Keine
 *
 *   Ausgabewert : keine
 *
 *   Änderungsindex:
 *   Index  Datum       Name    Beschreibung
 *   #1     29.03.2012  MHe     Erstellt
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
  l_message    := zb150k01.cleanupMOQ;
  --
  IF   l_message  IS NOT  NULL
  THEN
    RAISE e_RC;
  END  IF;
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