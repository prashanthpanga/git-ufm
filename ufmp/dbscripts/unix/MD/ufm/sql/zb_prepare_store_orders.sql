SET ECHO    OFF
SET HEADING OFF
SET VERIFY  OFF
SET PAGESIZE 0
WHENEVER OSERROR  EXIT OSCODE  ROLLBACK
WHENEVER SQLERROR EXIT SQL.SQLCODE ROLLBACK
SET SERVEROUT ON SIZE 1000000
ALTER SESSION SET NLS_DATE_FORMAT = 'DD.MM.YYYY HH24:MI:SS';

/* ==============================================================================
 *   Name:         ZB_PREPARE_STORE_ORDERS.SQL
 *   Autor:        C.Telle (Comet-Software-Beratung)
 *   Version   :   1.0.000
 *   Aufgabe:      Prepare store orders
 *
 *   Parameter   : keine
 *
 *   Ausgabewert : keine
 *
 *   Änderungsindex:
 *   Index  Datum       Name    Beschreibung
 *   #1     03.07.2008  CTe     Erstellt
 *   #2     15.04.2010  US      Ruft nun init_best2 mit Parameter l_offset auf
 *   #3     28.04.2010  MFR     additionally initializes the c02_parameters 
 *                              for the store import. e.g. BKZ1_1, BKZ_1_2 etc.
 * ==============================================================================
 */

DECLARE
  --
  l_message       VARCHAR2(2000);
  --
  l_offset        NUMBER;
  e_RC            EXCEPTION;
  l_start_date    DATE;
  --
BEGIN
   --
   l_offset  := &1;

   -- calculate the date which is the date SYSDATE + offset at the beginning.
   -- as the nightrun may end on the next day, then for the next procedure 
   -- SYSDATE + offset would be wrong. 
   -- So the offset maybe later reduced. 
   l_start_date := TRUNC(SYSDATE+l_offset);

   -- now call the nightrun
   l_message := NULL;
   --
   l_message := zb400k01.init_best2(l_offset);
   --
   IF   l_message  IS NOT  NULL
   THEN
        RAISE e_RC;
   END  IF;
   --
   COMMIT;
   --
   --
   -- The nightrun doing a preparation job, shall also prepare the 
   -- C02_PARAMETERS for the store import.
   -- 
   -- calculate now the current offset (as we may have already the 
   -- next day due to a long running nightrun)
   -- If the day is the same it will be e.g. for an initial offset = 1  
   -- 1 + (l_start_date - SYSDATE+1) <=> 1 + (0) = 1
   -- If the day is the next day it will be e.g. for an initial offset = 1
   -- 1 + (l_start_date - SYSDATE+1) <=> 1 + (-1) = 0 
   l_offset := l_offset + (l_start_date - TRUNC(SYSDATE+l_offset)); 
   -- 
   l_message := NULL;
   --
   l_message := zb500k01.init_c02_parameters_bkz(l_offset);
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
