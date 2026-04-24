SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

/* ==============================================================================
 *   Name:         ZB_FINAL_ORDER_EXPORT.SQL
 *   Autor:        H. Kalk (Comet-Software-Beratung)
 *   Version   :   1.0.000
 *   Aufgabe:      Create final order for export
 *
 *   Parameter   : keine
 *
 *   Ausgabewert : keine
 *
 *   Änderungsindex:
 *   Index  Datum       Name    Beschreibung
 *   #1     03.07.2008  HKa     Erstellt
 * ==============================================================================
 */

DECLARE
  --
  l_message       VARCHAR2(2000);
  --
  --
  e_RC            EXCEPTION;
  --
BEGIN
   --
   l_message := NULL;
   --
   l_message := zb150k01.export_153_bbxd;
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
EXIT
