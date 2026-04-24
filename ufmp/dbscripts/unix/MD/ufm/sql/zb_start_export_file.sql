SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

/* ==============================================================================
 *   Name:         ZB_START_EXPORT_TD.SQL
 *   Autor:        Narendra
 *   Version   :   1.0.000
 *   Aufgabe:      Start Export an MDLS
 *
 *   Parameter   : Daten-Kennung
 *                 Sub-Kennung
 *                 Datum ( 0, -x Tage)
 *
 *   Ausgabewert : keine
 *
 *   Änderungsindex:
 *   Index  Datum       Name    Beschreibung
 *   #1     05.01.2015  PSN     Erstellt
 * ==============================================================================
 */

DECLARE
  --
  l_eksg    NUMBER;
  --
  l_days         NUMBER;
  --  
  l_message       VARCHAR2(2000);
  --
  l_stichtag      DATE;
  --
  --
  e_RC            EXCEPTION;
  --
BEGIN
   --
   --l_eksg := &1;
   l_days      := &1;
   -- 
   l_stichtag   := TRUNC( SYSDATE - l_days );
   --
   l_message    := NULL;
   
   FOR i in (select eksg from zb_eksg_xd)
   LOOP
   --
	   l_message    := zb150k01.export_105_file( i.eksg , l_days );
   --
   IF   l_message  IS NOT  NULL
   THEN
			DBMS_OUTPUT.PUT_LINE('ERROR :  ' || l_message );
   END  IF;
   --
   COMMIT;
   
   END LOOP;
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
