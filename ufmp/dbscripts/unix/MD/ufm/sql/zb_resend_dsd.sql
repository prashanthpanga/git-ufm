SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

/* ==============================================================================
 *   Name:         ZB_RESEND_DSD.SQL
 *   Autor:        H. Kalk (Comet-Software-Beratung)
 *   Version   :   1.0.000
 *   Aufgabe:      Create final order for export
 *
 *   Parameter   : Stichtag in der Form DD.MM.YYYY (String)
 * 				   VL in der Form 99 z.B.: 93
 * 				   Store Hier_lfd z.B.: 7001		
 *
 *   Ausgabewert : keine
 *
 *   Änderungsindex:
 *   Index  Datum       Name    Beschreibung
 *   #1     26.01.2009  HKa     Erstellt
 * ==============================================================================
 */
DECLARE
  --
  l_message       VARCHAR2(2000);
  --
  l_stichtag      DATE;
  l_vl			  NUMBER;
  l_store_hier_lfd NUMBER;	
  --
  e_RC            EXCEPTION;
  --
BEGIN
   l_stichtag := trunc( to_date('&1', 'DD.MM.YYYY') );
   l_vl       := to_number('&2');
   l_store_hier_lfd := to_number('&3');	
   --
   l_message := NULL;
   --
   l_message := zb150k01.export_153_dsd(NULL,NULL,l_stichtag,l_vl,l_store_hier_lfd,NULL,1);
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
