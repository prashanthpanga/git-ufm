SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

/* ==============================================================================
 *   Name:         ZB_START_IMPORT_TD.SQL
 *   Autor:        H. Kalk (Comet-Software-Beratung)
 *   Version   :   9.1.410
 *   Aufgabe:      Start Import von MMS-TD
 *
 *   Parameter   : Daten-Kennung
 *                 Sub-Kennung
 *                 Datum (0, -x Tage)
 *
 *   Ausgabewert : keine
 *
 *   Änderungsindex:
 *   Index  Datum       Name    Beschreibung
 *   #1     03.07.2008  HKa     Erstellt
 *   #2     25.03.2010  MFR     added the import instance parameter (IM01441000)
 * ==============================================================================
 */

DECLARE
  --
  l_daten_kenn    NUMBER;
  --
  l_sub_kenn      NUMBER;
  --
  l_datum         NUMBER;
  --  
  l_message       VARCHAR2(2000);
  --
  l_stichtag      DATE;
  --
  l_import_instance VARCHAR2(512);
  --
  e_RC            EXCEPTION;
  --
BEGIN
   --
   l_daten_kenn := &1;
   l_sub_kenn   := &2;
   l_datum      := &3;
   l_import_instance := '&4';
   -- 
   l_stichtag   := TRUNC( SYSDATE - l_datum );
   --
   l_message    := NULL;
   --
   l_message    := zb100k01.import_from_td( l_daten_kenn
                                          , l_sub_kenn
                                          , l_import_instance
                                          , l_stichtag
                                          );
   --
   IF   l_message  IS NOT  NULL
   THEN
        RAISE e_RC;
   END  IF;

   l_message    := ZB500K01.import_store_orders_td2ufm(l_import_instance,l_stichtag);
   --
   IF   l_message  IS NOT  NULL
   THEN
        RAISE e_RC;
   END  IF;
   --
   
   l_message    := ZB500K01.start_ufm_imp(l_import_instance,l_stichtag);
   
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
